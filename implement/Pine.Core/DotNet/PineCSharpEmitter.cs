using Microsoft.CodeAnalysis.CSharp;
using Pine.Core.Addressing;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Numerics;
using System.Runtime.InteropServices;
using System.Text;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;
using LocalType = Pine.Core.DotNet.PineCSharpLocalType;

namespace Pine.Core.DotNet;

internal sealed partial class PineCSharpEmitter
{
    private readonly IReadOnlyList<Function> _functions;

    private readonly IReadOnlyList<Function> _roots;

    private readonly PineCSharpCompilationOptions _options;

    private readonly ConcurrentPineValueHashCache _canonicalHashCache;

    private readonly PineCSharpLiteralNaming _literalNaming;

    private readonly Dictionary<Function, string> _methodNames = [];

    private readonly string _dispatchMethodName;

    private readonly string _literalModuleAlias;

    private readonly Dictionary<PineValue, string> _literalNames = [];

    private readonly List<LiteralDeclaration> _literals = [];

    private readonly Dictionary<string, PineValue> _literalValues = [];

    private Dictionary<string, PineValue> _constantValues = [];

    private readonly Dictionary<PineValue, (string Name, KeyValuePair<PineValue, int>[] Items)> _switchTables = [];

    private readonly Dictionary<PineValue, (string Name, KeyValuePair<PineValue, PineValue>[] Items)> _valueMaps = [];

    private readonly Dictionary<Function, HashSet<PineBlockId>> _tailCalls = [];

    private readonly Dictionary<Function, PineControlFlowLoopAnalysis> _loops = [];

    private readonly Dictionary<Function, PineCSharpFunctionPlan> _plans = [];

    private readonly List<List<Function>> _groups;

    private readonly Dictionary<Function, int> _groupIndex = [];

    private int _lookupIndex;

    private int _assignmentIndex;

    private PineBlockId? _continueTarget;

    private bool _mutualLoop;

    private List<(PineBlockId Block, int Offset, int Length)>? _blockLabels;

    private HashSet<PineBlockId>? _targetedLabels;

    private PineCSharpValueBindings? _valueBindings;

    private IReadOnlyDictionary<PineVirtualValueId, ValueBinding>? _valueAliases;

    private readonly Dictionary<string, LocalType> _boundLiteralTypes = [];

    private readonly Dictionary<string, LocalType> _scratchTypes = [];

    private bool[]? _directArguments;

    public PineCSharpEmitter(
        IReadOnlyList<Function> functions,
        IReadOnlyList<Function> roots,
        PineCSharpCompilationOptions options,
        PineCSharpMethodNaming? methodNaming = null,
        ConcurrentPineValueHashCache? canonicalHashCache = null)
    {
        _functions = functions;
        _roots = roots;
        _options = options;
        _canonicalHashCache = canonicalHashCache ?? new();
        _literalNaming = new(_canonicalHashCache);
        methodNaming ??= PineCSharpMethodNaming.Default(_canonicalHashCache);
        var names = new HashSet<string>(StringComparer.Ordinal);

        string Register(string name)
        {
            PineCSharpCompiler.ValidateIdentifier(name, "method");

            if (name == options.ClassName ||
                name is "PineValue" or "PineValueInProcess" or "SliceOffset" or "BigInteger" or
                "BlobMemory" or "ListMemory" or "Kernel" or "Specialized" ||
                name.StartsWith("Loop_", StringComparison.Ordinal))
            {
                throw new ArgumentException("Method name conflicts with generated declarations: " + name);
            }

            if (!names.Add(name))
                throw new ArgumentException("Duplicate generated method name: " + name);

            return name;
        }

        _dispatchMethodName = Register(methodNaming.GetDispatchMethodName(roots[0].Identity.Expression));

        foreach (var function in functions)
        {
            var tailCalls = new HashSet<PineBlockId>();

            foreach (var (block, callee) in function.Calls)
            {
                if (IsTailCall(function, block, callee))
                    tailCalls.Add(block);
            }

            _tailCalls.Add(function, tailCalls);
            _loops.Add(function, function.Graph.AnalyzeLoops());

            _plans.Add(
                function,
                new(function, _tailCalls[function], _loops[function], options.EnableCancellation));
        }

        var reachable = new HashSet<Function>();
        var pending = new Stack<Function>(roots);

        while (pending.TryPop(out var function))
        {
            if (reachable.Add(function))
            {
                foreach (var callee in _plans[function].Calls.Values)
                    pending.Push(callee);
            }
        }

        var retained = new List<Function>(reachable.Count);

        foreach (var function in functions)
        {
            if (reachable.Contains(function))
                retained.Add(function);
        }

        _functions = retained;

        var tailSuccessors = new Dictionary<Function, List<Function>>();
        var tailBlocks = new List<int>();

        foreach (var function in _functions)
        {
            _methodNames.Add(
                function,
                Register(
                    methodNaming.GetMethodName(
                        function.Identity.Expression,
                        function.Identity.EnvironmentConstraint)));

            tailBlocks.Clear();
            var calls = _plans[function].Calls;

            foreach (var block in _tailCalls[function])
            {
                if (calls.ContainsKey(block))
                    tailBlocks.Add(block.Value);
            }

            if (tailBlocks.Count == 0)
                continue;

            tailBlocks.Sort();
            var callees = new List<Function>(tailBlocks.Count);

            foreach (var block in tailBlocks)
                callees.Add(calls[new(block)]);

            tailSuccessors.Add(function, callees);
        }

        _groups = Components(_functions, tailSuccessors);

        for (var index = 0; index < _groups.Count; index++)
        {
            foreach (var function in _groups[index])
                _groupIndex.Add(function, index);
        }

        var namespaceRoot = options.ContainerNamespace?.Split('.')[0];
        var alias = options.LiteralsClassName;

        if (!char.IsAsciiLetterUpper(alias[0]))
            alias = "PineLiterals";

        while (names.Contains(alias) || alias == options.ClassName ||
            (options.ContainerNamespace is null && alias == options.LiteralsClassName) || alias == namespaceRoot)
        {
            alias += "Module";
        }

        _literalModuleAlias = alias;
    }

    public PineCSharpCompilation Emit()
    {
        var methods =
            new StringBuilder().AppendLine("public static class " + _options.ClassName).AppendLine("{");

        EmitEntry(methods);

        var mutualLocalTypes = new Dictionary<int, IReadOnlyDictionary<string, LocalType>>();

        foreach (var function in _functions)
        {
            var groupIndex = _groupIndex[function];
            var group = _groups[groupIndex];
            EmitContract(methods, function);

            if (group.Count == 1)
                EmitBody(methods, group, MethodName(function), function);

            else
            {
                methods.AppendLine(
                    "public static " + ReturnType(function.Prepared.Returns) + " " +
                    MethodName(function) +
                    "(" +
                    string.Join(", ", Parameters(function).Concat(TokenParameter())) +
                    ")");

                methods.AppendLine("{");

                if (!mutualLocalTypes.TryGetValue(groupIndex, out var types))
                    mutualLocalTypes.Add(groupIndex, types = PlanLocals(group));

                var argumentCount = group.Max(member => member.Prepared.Parameters.ParamsPaths.Count);

                var arguments =
                    new List<string>(argumentCount + 2)
                    {
                        function.Identity.Index.ToString(CultureInfo.InvariantCulture)
                    };

                for (var index = 0; index < argumentCount; index++)
                {
                    var input =
                        index < function.Prepared.Parameters.ParamsPaths.Count
                        ?
                        "argument_" + index
                        :
                        "PineValueInProcess.EmptyList";

                    arguments.Add(ConvertValue(types.GetValueOrDefault("state_" + index), input, LocalType.Pine));
                }

                arguments.AddRange(TokenArgument());

                methods.AppendLine(
                    "return " + MethodReference("Loop_" + _groupIndex[function]) +
                    "(" + string.Join(", ", arguments) + ");");

                methods.AppendLine("}");
            }
        }

        for (var index = 0; index < _groups.Count; index++)
        {
            if (_groups[index].Count > 1)
                EmitBody(methods, _groups[index], "Loop_" + index, null, mutualLocalTypes[index]);
        }

        methods.AppendLine("}");

        var source =
            CSharpFormat.FormatCSharpFile(methods.Insert(0, Header()).ToString())
            .Extract(error => throw new InvalidOperationException("C# formatting did not converge: " + error));

        var literalsSource = EmitLiterals();

        var declarations = new PineCSharpMethod[_functions.Count];
        var hasLoops = false;
        var hasRecursion = false;
        var groupSuccessors = new List<int>?[_groups.Count];
        var incoming = new int[_groups.Count];
        var lastSource = new int[_groups.Count];
        Array.Fill(lastSource, -1);

        for (var group = 0; group < _groups.Count; group++)
        {
            var members = _groups[group];
            hasLoops |= members.Count > 1;
            List<int>? successors = null;

            foreach (var function in members)
            {
                var plan = _plans[function];
                var tailCalls = _tailCalls[function];
                hasLoops |= plan.HasReachableSelfTailCall || plan.UsesBlobTrimLoop || plan.HasCycles;

                foreach (var (block, callee) in plan.Calls)
                {
                    var target = _groupIndex[callee];

                    if (target == group)
                    {
                        hasRecursion |= !tailCalls.Contains(block);
                    }
                    else if (lastSource[target] != group)
                    {
                        lastSource[target] = group;
                        incoming[target]++;
                        (successors ??= []).Add(target);
                    }
                }
            }

            groupSuccessors[group] = successors;
        }

        // After collapsing tail-call groups and excluding self edges, any cycle is mutual recursion.
        var ready = new Queue<int>();

        for (var group = 0; group < _groups.Count; group++)
        {
            if (incoming[group] == 0)
                ready.Enqueue(group);
        }

        var processed = 0;

        while (ready.TryDequeue(out var group))
        {
            processed++;

            if (groupSuccessors[group] is { } successors)
            {
                foreach (var target in successors)
                {
                    if (--incoming[target] == 0)
                        ready.Enqueue(target);
                }
            }
        }

        var hasMutualRecursion = processed != _groups.Count;

        for (var index = 0; index < declarations.Length; index++)
        {
            var function = _functions[index];

            declarations[index] =
                new(function.Identity, MethodName(function), function.Prepared.Parameters, function.Prepared.Returns);
        }

        return
            new(
                source,
                literalsSource,
                _options,
                declarations,
                new(hasLoops, hasRecursion || hasMutualRecursion, hasMutualRecursion),
                _dispatchMethodName);
    }

    private void EmitEntry(StringBuilder text)
    {
        _localTypes = new Dictionary<string, LocalType>();
        var allSpecialized = true;

        foreach (var root in _roots)
        {
            if (root.Identity.EnvironmentConstraint is null)
            {
                allSpecialized = false;
                break;
            }
        }

        text.AppendLine(
            "public static PineValueInProcess" +
            (allSpecialized ? "?" : "") +
            " " +
            _dispatchMethodName +
            "(" +
            string.Join(", ", new[] { "PineValueInProcess environment" }.Concat(TokenParameter())) + ")");

        text.AppendLine("{");
        Cancellation(text);

        foreach (var root in _roots)
        {
            if (root.Identity.EnvironmentConstraint is { } constraint)
            {
                var tests =
                    constraint.ParsedItems.Select(
                        item =>
                        "PineValueInProcess.ValueAtPathEquals(environment, [" +
                        string.Join(", ", item.Key) + "], " + Literal(item.Value) + ")");

                text.AppendLine("if (" + string.Join(" && ", tests.DefaultIfEmpty("true")) + ")");
                text.AppendLine("{");
            }

            var target = ForwardTarget(root);

            if (_plans[target].IsNoOp)
            {
                if (root.Identity.EnvironmentConstraint is not null)
                    Cancellation(text);

                text.AppendLine(
                    "return " +
                    Reconstruct(
                        root.Prepared.Returns,
                        _ =>
                        throw new InvalidOperationException("No-op worker has a return component.")) + ";");

                if (root.Identity.EnvironmentConstraint is not null)
                    text.AppendLine("}");

                continue;
            }

            var paths = root.Prepared.Parameters.ParamsPaths;
            var args = new string[paths.Count];

            for (var index = 0; index < args.Length; index++)
                args[index] = Project("environment", paths[index]);

            var call = Call(target, args);

            if (root.Prepared.Returns.Equals(ReturnValueLayout.Canonical))
                text.AppendLine("return " + call + ";");

            else
            {
                text.AppendLine(
                    ReturnType(root.Prepared.Returns) + " result_" + root.Identity.Index + " = " + call + ";");

                EmitReconstructedReturn(
                    text,
                    root.Prepared.Returns,
                    index => Component("result_" + root.Identity.Index, root.Prepared.Returns, index));
            }

            if (root.Identity.EnvironmentConstraint is not null)
                text.AppendLine("}");
        }

        if (allSpecialized)
            text.AppendLine("return null;");

        text.AppendLine("}");
    }

    private void EmitBody(
        StringBuilder text,
        List<Function> group,
        string name,
        Function? entry,
        IReadOnlyDictionary<string, LocalType>? localTypes = null)
    {
        var returns = group[0].Prepared.Returns;
        _localTypes = localTypes ?? PlanLocals(group);
        _boundLiteralTypes.Clear();
        _scratchTypes.Clear();

        var parameters =
            entry is not null
            ?
            Parameters(entry).ToList()
            :
            [
            .. Enumerable.Range(0, group.Max(function => function.Prepared.Parameters.ParamsPaths.Count)).Select(
                index => TypeOf("state_" + index) + " state_" + index)
            ];

        if (entry is null)
            parameters.Insert(0, "int entry");

        parameters.AddRange(TokenParameter());

        text.AppendLine(
            (entry is null ? "private" : "public") + " static " + ReturnType(returns) + " " +
            name + "(" + string.Join(", ", parameters) + ")");

        text.AppendLine("{");

        if (_options.GuardExecutionStack)
            text.AppendLine("global::System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();");

        if (entry is not null && _plans[entry].NeedsSliceOffset &&
            PineCSharpCursorPlan.TryCreate(entry, _options.MaximumInlineMatchDifferingPositions) is { } cursor)
        {
            EmitCursor(text, entry, cursor);
            text.AppendLine("}");
            return;
        }

        var storage = new PineCSharpValueBindings[group.Count];
        var needsSliceOffset = false;

        for (var index = 0; index < group.Count; index++)
        {
            var plan = _plans[group[index]];
            storage[index] = new(group[index], plan, _localTypes);
            needsSliceOffset |= plan.NeedsSliceOffset;
        }

        if (entry is not null && !_plans[entry].HasSelfTailCall)
        {
            _directArguments = new bool[entry.Prepared.Parameters.ParamsPaths.Count];

            for (var index = 0; index < _directArguments.Length; index++)
            {
                _directArguments[index] =
                    !storage[0].WrittenLocals.Contains(index) && Storage(RawLocal(entry, index)) == LocalType.Pine;
            }
        }

        PrepareProjectionCaches(text, group);

        if (needsSliceOffset)
        {
            text.AppendLine("SliceOffset sliceOffset = default;");
        }

        if (entry is not null)
        {
            for (var index = 0; index < entry.Prepared.Parameters.ParamsPaths.Count; index++)
            {
                if (_directArguments?[index] == true)
                    continue;

                text.AppendLine(
                    TypeOf(Local(entry, index)) + " " + Local(entry, index) + " = " +
                    ConvertValue(Local(entry, index), "argument_" + index, LocalType.Pine) + ";");
            }
        }

        for (var functionIndex = 0; functionIndex < group.Count; functionIndex++)
        {
            var function = group[functionIndex];
            var parameterCount = function.Prepared.Parameters.ParamsPaths.Count;

            var localCount = _plans[function].LocalCount;

            for (var index = parameterCount; index < localCount; index++)
            {
                text.AppendLine(
                    TypeOf(Local(function, index)) + " " + Local(function, index) + " = " +
                    Empty(Local(function, index)) + ";");
            }

            foreach (var value in storage[functionIndex].MethodScope.OrderBy(value => value.Value))
            {
                var variable = RawValue(function, value);

                text.AppendLine(
                    TypeOf(variable) + " " + variable + " = " + Empty(variable) + ";");
            }

            foreach (var (type, count) in storage[functionIndex].ScratchCounts)
            {
                for (var index = 0; index < count; index++)
                {
                    var variable = Scratch(function, type, index);
                    _scratchTypes.Add(variable, type);
                    text.AppendLine(TypeName(type) + " " + variable + " = " + Empty(variable) + ";");
                }
            }
        }

        if (entry is not null)
        {
            if (_plans[entry].LayoutBlocks[0].Id != entry.Graph.Entry)
                text.AppendLine("goto " + Label(entry, entry.Graph.Entry) + ";");
        }
        else
        {
            _mutualLoop = true;
            text.AppendLine("dispatch_:");
            text.AppendLine("while (true)");
            text.AppendLine("{");
            text.AppendLine("switch (entry)");
            text.AppendLine("{");
        }

        for (var functionIndex = 0; functionIndex < group.Count; functionIndex++)
        {
            var function = group[functionIndex];
            var plan = _plans[function];
            _valueBindings = storage[functionIndex];

            var repeatsEntry =
                group.Count == 1 && plan.HasSelfTailCall
                ?
                (PineBlockId?)function.Graph.Entry
                :
                null;

            var layout = PineCSharpLoopLayout.Plan(plan, _loops[function], repeatsEntry);
            var loops = layout.LastBlocks;
            Stack<(PineBlockId Header, PineBlockId End)>? active = null;
            _blockLabels = [];
            _targetedLabels = [];

            if (entry is null)
            {
                text.AppendLine("case " + function.Identity.Index + ":");
                text.AppendLine("{");
            }

            if (layout.Blocks[0].Id != function.Graph.Entry)
            {
                _targetedLabels.Add(function.Graph.Entry);

                if (entry is null)
                    EmitGoto(text, function, function.Graph.Entry);
            }

            for (var index = 0; index < layout.Blocks.Count; index++)
            {
                var block = layout.Blocks[index];
                _constantValues.Clear();
                var labelStart = text.Length;
                text.AppendLine(Label(function, block.Id) + ":");
                var statementsStart = text.Length;
                var labelLength = statementsStart - labelStart;

                if (loops?.TryGetValue(block.Id, out var end) == true)
                {
                    (active ??= new()).Push((block.Id, end));
                    text.AppendLine("while (true)");
                    text.AppendLine("{");
                }

                _continueTarget = active?.Peek().Header;

                var next =
                    index + 1 < layout.Blocks.Count && active?.Peek().End != block.Id
                    ?
                    (PineBlockId?)layout.Blocks[index + 1].Id
                    :
                    null;

                EmitBlock(text, function, block, next);

                // A targeted block that only falls through still needs a statement for its label.
                if (text.Length == statementsStart)
                {
                    text.AppendLine(";");
                    labelLength = text.Length - labelStart;
                }

                _blockLabels.Add((block.Id, labelStart, labelLength));

                while (active is not null && active.TryPeek(out var loop) && loop.End == block.Id)
                {
                    text.AppendLine("}");
                    active.Pop();

                    if (active.Count == 0)
                        active = null;
                }
            }

            for (var index = _blockLabels.Count - 1; index >= 0; index--)
            {
                var (block, offset, length) = _blockLabels[index];

                if (!_targetedLabels.Contains(block))
                    text.Remove(offset, length);
            }

            _continueTarget = null;
            _blockLabels = null;
            _targetedLabels = null;

            if (entry is null)
                text.AppendLine("}");
        }

        if (entry is null)
        {
            text.AppendLine("default: throw new global::System.ArgumentOutOfRangeException(nameof(entry));");
            text.AppendLine("}");
            text.AppendLine("}");
            _mutualLoop = false;
        }

        _valueBindings = null;
        _directArguments = null;
        text.AppendLine("}");
    }

    private void EmitBlock(StringBuilder text, Function function, PineBasicBlock block, PineBlockId? nextInRegion)
    {
        var previousAliases = _valueAliases;
        _valueAliases = _valueBindings?.Aliases(block.Id);
        EmitBoundBlock(text, function, block, nextInRegion);
        _valueAliases = previousAliases;
    }

    private void EmitBoundBlock(StringBuilder text, Function function, PineBasicBlock block, PineBlockId? nextInRegion)
    {
        if (block.Id == function.Graph.Entry)
            Cancellation(text);

        var stack = new List<string>(block.Parameters.Length);

        foreach (var value in block.Parameters)
            stack.Add(Value(function, value));

        var branchCondition = BranchCondition(function, block);

        var exactSlice =
            _options.MaximumInlineMatchDifferingPositions is 0
            ?
            null
            :
            PineCSharpFunctionPlan.FindExactSliceSwitch(block);

        for (var operationIndex = 0; operationIndex < block.Operations.Length; operationIndex++)
        {
            if (EmitConcatChain(text, function, block, ref operationIndex, stack))
                continue;

            var operation = block.Operations[operationIndex];

            if (operation != branchCondition?.Operation && operation != exactSlice &&
                !(operation.Instruction.Kind == StackInstructionKind.Push_Literal &&
                _valueAliases?.ContainsKey(operation.Results[0]) == true))
            {
                EmitOperation(text, function, block.Id, operationIndex, operation, stack);
            }

            UpdateStack(function, operation, stack);
        }

        EmitTerminator(text, function, block, stack, branchCondition?.Code, exactSlice, nextInRegion);
    }

    private bool EmitConcatChain(
        StringBuilder text, Function function, PineBasicBlock block, ref int index, List<string> stack)
    {
        var first = block.Operations[index];

        if (first.Instruction.Kind != StackInstructionKind.Concat_Binary)
            return false;

        var end = index;
        var result = first.Results[0];

        while (end + 1 < block.Operations.Length)
        {
            var next = block.Operations[end + 1];

            if (next.Instruction.Kind != StackInstructionKind.Concat_Binary || next.Inputs[1] != result ||
                !HasSingleOperationUse(block, result))
            {
                break;
            }

            result = next.Results[0];
            ++end;
        }

        if (end == index)
            return false;

        var parts = new string[end - index + 2];
        parts[^2] = Pine(Value(function, first.Inputs[0]));
        parts[^1] = Pine(Value(function, first.Inputs[1]));

        for (var operationIndex = index + 1; operationIndex <= end; operationIndex++)
            parts[end - operationIndex] = Pine(Value(function, block.Operations[operationIndex].Inputs[0]));

        WriteValue(
            text,
            Value(function, result),
            "PineValueInProcess.ConcatManyRight([" + string.Join(", ", parts) + "])",
            declare: DefinesBlockLocal(result));

        for (var operationIndex = index; operationIndex <= end; operationIndex++)
            UpdateStack(function, block.Operations[operationIndex], stack);

        index = end;
        return true;
    }

    private static bool HasSingleOperationUse(PineBasicBlock block, PineVirtualValueId value)
    {
        var found = false;

        foreach (var operation in block.Operations)
        {
            foreach (var input in operation.Inputs)
            {
                if (input != value)
                    continue;

                if (found)
                    return false;

                found = true;
            }
        }

        return found;
    }

    private void UpdateStack(Function function, PineControlFlowOperation operation, List<string> stack)
    {
        stack.RemoveRange(stack.Count - operation.Inputs.Length, operation.Inputs.Length);

        foreach (var value in operation.Results)
            stack.Add(Value(function, value));
    }

    private void EmitTerminator(
        StringBuilder text,
        Function function,
        PineBasicBlock block,
        List<string> stack,
        string? branchCondition,
        PineControlFlowOperation? exactSlice,
        PineBlockId? nextInRegion)
    {
        string V(PineVirtualValueId value) => Value(function, value);

        switch (block.Terminator)
        {
            case PineControlFlowTerminator.Return returned:
                EmitReturn(text, CollectionsMarshal.AsSpan(stack)[^returned.ValueCount..]);
                break;

            case PineControlFlowTerminator.Jump jump:
                Edge(text, function, block.Id, jump.Target, jump.Arguments.AsSpan(), nextInRegion: nextInRegion);
                break;

            case PineControlFlowTerminator.ConditionalJump branch:
                var condition = branchCondition ?? Equal(stack[^1], branch.Literal);

                if (_plans[function].Branches.TryGetValue(block.Id, out var region))
                {
                    text.AppendLine("if (" + condition + ")");
                    EmitArm(region.Taken, branch.Branch, branch.BranchArguments.AsSpan());
                    text.AppendLine("else");
                    EmitArm(region.FallThrough, branch.FallThrough, branch.FallThroughArguments.AsSpan());

                    if (region.Join != nextInRegion)
                        EmitGoto(text, function, region.Join);

                    break;

                    void EmitArm(
                        PineBasicBlock[] blocks,
                        PineBlockId target,
                        ReadOnlySpan<PineVirtualValueId> arguments)
                    {
                        var parentFacts = _constantValues;
                        _constantValues = new(parentFacts);
                        text.AppendLine("{");
                        Edge(text, function, block.Id, target, arguments, nextInRegion: target);
                        EmitLinearRegion(text, function, blocks, region.Join);
                        text.AppendLine("}");
                        _constantValues = parentFacts;
                    }
                }

                if (branch.Branch == nextInRegion && branch.FallThrough != nextInRegion)
                {
                    text.AppendLine("if (!(" + condition + "))");
                    text.AppendLine("{");
                    Edge(text, function, block.Id, branch.FallThrough, branch.FallThroughArguments.AsSpan());
                    text.AppendLine("}");
                    Edge(text, function, block.Id, branch.Branch, branch.BranchArguments.AsSpan(), nextInRegion);
                    break;
                }

                text.AppendLine("if (" + condition + ")");
                text.AppendLine("{");
                Edge(text, function, block.Id, branch.Branch, branch.BranchArguments.AsSpan());
                text.AppendLine("}");
                Edge(text, function, block.Id, branch.FallThrough, branch.FallThroughArguments.AsSpan(), nextInRegion);
                break;

            case PineControlFlowTerminator.Switch choice when exactSlice is not null:
                EmitExactSliceSwitch(text, function, block.Id, choice, exactSlice);
                Edge(text, function, block.Id, choice.FallThrough, choice.Arguments.AsSpan(), nextInRegion);
                break;

            case PineControlFlowTerminator.Switch { ConstantMembershipTarget: { } target } membership:
                var members = PineValue.List([.. membership.Cases.Select(item => item.Literal)]);

                text.AppendLine("if (" + ConstantMembershipExpression(stack[^1], members) + ")");
                text.AppendLine("{");
                Edge(text, function, block.Id, target, membership.Arguments.AsSpan());
                text.AppendLine("}");
                Edge(text, function, block.Id, membership.FallThrough, membership.Arguments.AsSpan(), nextInRegion);
                break;

            case PineControlFlowTerminator.Switch choice:
                void EmitSwitchMatch(
                    string source,
                    (PineValue Literal, PineBlockId Target)[] cases,
                    string? offset = null,
                    IReadOnlyList<MatchGroup>? inline = null) =>
                    EmitMatchCases<PineBlockId>(
                        text,
                        source,
                        cases.AsSpan(),
                        target => Edge(text, function, block.Id, target, choice.Arguments.AsSpan()),
                        offset,
                        inline);

                (PineValue Literal, PineBlockId Target)[] MatchCases()
                {
                    if (choice.Cases.IsEmpty)
                        return [];

                    var cases = new (PineValue, PineBlockId)[choice.Cases.Length];

                    for (var index = 0; index < cases.Length; index++)
                    {
                        var item = choice.Cases[index];
                        cases[index] = (item.Literal, item.Target);
                    }

                    return cases;
                }

                if (choice.Kind == PineSwitchKind.Equal)
                {
                    if (_options.MaximumInlineMatchDifferingPositions > 0)
                    {
                        var cases = MatchCases();

                        if (PlanInlineGroups(cases) is { } inline)
                        {
                            EmitSwitchMatch(stack[^1], cases, inline: inline);

                            Edge(text, function, block.Id, choice.FallThrough, choice.Arguments.AsSpan(), nextInRegion);
                            break;
                        }
                    }

                    if (choice.Cases.Length <= 2)
                    {
                        foreach (var item in choice.Cases)
                        {
                            text.AppendLine("if (" + Equal(stack[^1], item.Literal) + ") {");
                            Edge(text, function, block.Id, item.Target, choice.Arguments.AsSpan());
                            text.AppendLine("}");
                        }

                        Edge(text, function, block.Id, choice.FallThrough, choice.Arguments.AsSpan(), nextInRegion);
                        break;
                    }

                    var table = SwitchTable(choice.Cases);
                    var selected = "case_" + function.Identity.Index + "_" + block.Id.Value;

                    text.AppendLine(
                        "if (" + table + ".TryGetValue(" + Pine(stack[^1]) + ".Evaluate(), out var " + selected + "))");

                    text.AppendLine("{");

                    var firstTarget = choice.Cases[0].Target;
                    var sameTarget = true;

                    foreach (var item in choice.Cases)
                    {
                        if (item.Target != firstTarget)
                        {
                            sameTarget = false;
                            break;
                        }
                    }

                    if (sameTarget)
                    {
                        Edge(text, function, block.Id, firstTarget, choice.Arguments.AsSpan());
                        text.AppendLine("}");
                        Edge(text, function, block.Id, choice.FallThrough, choice.Arguments.AsSpan(), nextInRegion);
                        break;
                    }

                    text.AppendLine("switch (" + selected + ")");
                    text.AppendLine("{");

                    for (var index = 0; index < choice.Cases.Length; index++)
                    {
                        text.AppendLine("case " + index + ":");

                        Edge(
                            text,
                            function,
                            block.Id,
                            choice.Cases[index].Target,
                            choice.Arguments.AsSpan(),
                            switchSection: true);
                    }

                    text.AppendLine(
                        "default: throw new global::System.InvalidOperationException(\"Invalid switch case in function " +
                        function.Identity.Index + ", block " + block.Id.Value + ".\");");

                    text.AppendLine("}");
                    text.AppendLine("}");
                }
                else
                {
                    var suffix = "switch_" + function.Identity.Index + "_" + block.Id.Value;
                    var offset = "offset_" + suffix;

                    text.AppendLine(
                        "if (sliceOffset.Get(" + Numeric(stack[^1]) + ", " +
                        Integer(choice.SkipCountMultiplier) + ") is { } " + offset + ")");

                    text.AppendLine("{");

                    EmitSwitchMatch(stack[^2], MatchCases(), offset);

                    text.AppendLine("}");

                    foreach (var item in choice.Cases)
                    {
                        if (item.Literal.Equals(PineValue.EmptyList))
                        {
                            text.AppendLine("else");
                            text.AppendLine("{");
                            Edge(text, function, block.Id, item.Target, choice.Arguments.AsSpan());
                            text.AppendLine("}");
                            break;
                        }
                    }
                }

                Edge(text, function, block.Id, choice.FallThrough, choice.Arguments.AsSpan(), nextInRegion);
                break;

            case PineControlFlowTerminator.ValueMap map:
                var mapped = "mapped_" + _lookupIndex++;

                text.AppendLine(
                    "if (" + ValueMap(map.Map) + ".TryGetValue(" + Pine(V(map.Input)) +
                    ".Evaluate(), out var " + mapped + "))");

                text.AppendLine("{");
                WriteValue(text, V(map.Result), mapped, declare: DefinesBlockLocal(map.Result));

                Edge(
                    text,
                    function,
                    block.Id,
                    map.FallThrough,
                    map.Arguments.AsSpan(),
                    results:
                    [
                        TransferSource.Local(V(map.Result))
                    ]);

                text.AppendLine("}");
                Edge(text, function, block.Id, map.Fallback, map.Arguments.AsSpan(), nextInRegion);
                break;

            case PineControlFlowTerminator.Invoke invoke:
                var callee = function.Calls[block.Id];
                var inputs = ValueNames(function, invoke.Inputs.AsSpan());

                if (_tailCalls[function].Contains(block.Id))
                {
                    TailCall(text, function, block.Id, callee, invoke.Instruction, inputs);
                    break;
                }

                var result = "call_" + function.Identity.Index + "_" + block.Id.Value;

                text.AppendLine(
                    ReturnType(callee.Prepared.Returns) + " " + result + " = " +
                    Invoke(callee, invoke.Instruction, inputs) + ";");

                var count = StackInstruction.GetArity(invoke.Instruction).OutputCount;

                var results = new TransferSource[count];

                if (invoke.Instruction.Kind == StackInstructionKind.Eval_Const)
                {
                    results[0] =
                        new(
                            Reconstruct(
                                callee.Prepared.Returns,
                                index => Component(result, callee.Prepared.Returns, index)),
                            result);
                }
                else
                {
                    for (var index = 0; index < count; index++)
                        results[index] = new(Component(result, callee.Prepared.Returns, index), result);
                }

                Edge(
                    text,
                    function,
                    block.Id,
                    invoke.Continuation,
                    invoke.Arguments.AsSpan()[..^count],
                    nextInRegion: nextInRegion,
                    results: results);

                break;

            case PineControlFlowTerminator.TailInvoke tail:
                TailCall(
                    text,
                    function,
                    block.Id,
                    function.Calls[block.Id],
                    tail.InvokeInstruction,
                    CollectionsMarshal.AsSpan(stack)[^StackInstruction.GetArity(tail.InvokeInstruction).InputCount..]);

                break;

            default:
                throw new NotImplementedException("EmitTerminator does not handle: " + block.Terminator.GetType().Name);
        }
    }

    private void TailCall(
        StringBuilder text,
        Function caller,
        PineBlockId block,
        Function callee,
        StackInstruction instruction,
        ReadOnlySpan<string> inputs)
    {
        var projects = instruction.Kind == StackInstructionKind.Eval_Const;
        var paths = callee.Prepared.Parameters.ParamsPaths;
        var count = projects ? paths.Count : inputs.Length;
        var environment = projects && count != 0 ? Pine(inputs[0]) : null;

        if (_groupIndex[caller] == _groupIndex[callee])
        {
            List<Assignment>? assignments = null;

            for (var index = 0; index < count; index++)
            {
                var source =
                    projects
                    ?
                    new TransferSource(Project(environment!, paths[index]), inputs[0])
                    :
                    TransferSource.Local(inputs[index]);

                AddAssignment(ref assignments, count, Local(callee, index), source, updateFacts: true);
            }

            EmitAssignments(text, assignments, updateFacts: true);

            if (_mutualLoop)
            {
                if (callee != caller)
                    text.AppendLine("entry = " + callee.Identity.Index + ";");

                if (_continueTarget is null)
                    text.AppendLine("continue;");

                else
                    text.AppendLine("goto dispatch_;");
            }
            else if (callee == caller && callee.Graph.Entry == _continueTarget)
                text.AppendLine("continue;");

            else
                EmitGoto(text, callee, callee.Graph.Entry);
        }
        else
        {
            var arguments = count == 0 ? [] : new string[count];

            for (var index = 0; index < count; index++)
                arguments[index] = Pine(projects ? Project(environment!, paths[index]) : inputs[index]);

            var call = Call(callee, arguments);

            if (instruction.Kind == StackInstructionKind.Eval_Const &&
                !callee.Prepared.Returns.Equals(ReturnValueLayout.Canonical))
            {
                var result = "tailResult_" + caller.Identity.Index + "_" + block.Value;
                text.AppendLine("var " + result + " = " + call + ";");

                text.AppendLine(
                    "return " +
                    Reconstruct(
                        callee.Prepared.Returns,
                        index => Component(result, callee.Prepared.Returns, index)) + ";");
            }
            else
                text.AppendLine("return " + call + ";");
        }
    }

    private string Invoke(Function callee, StackInstruction instruction, string[] inputs) =>
        Call(
            callee,
            instruction.Kind == StackInstructionKind.Eval_Const
            ?
            callee.Prepared.Parameters.ParamsPaths.Select(path => Project(Pine(inputs[0]), path))
            :
            inputs.Select(Pine));

    private string Call(Function function, IEnumerable<string> arguments) =>
        MethodReference(MethodName(function)) + "(" + string.Join(", ", arguments.Concat(TokenArgument())) + ")";

    private string MethodReference(string name) =>
        // Generated local and parameter names start with lowercase letters.
        char.IsAsciiLetterUpper(name[0]) ? name : "global::" + _options.MethodsTypeName + "." + name;

    private void Edge(
        StringBuilder text,
        Function function,
        PineBlockId source,
        PineBlockId target,
        ReadOnlySpan<PineVirtualValueId> arguments,
        PineBlockId? nextInRegion = null,
        bool switchSection = false,
        ReadOnlySpan<TransferSource> results = default)
    {
        var count = arguments.Length + results.Length;

        if (_plans[function].DirectReturns.TryGetValue(target, out var returnCount))
        {
            StartReturn(text, returnCount);

            var first = count - returnCount;

            for (var index = first; index < count; index++)
            {
                if (index > first)
                    text.Append(", ");

                AppendReturnValue(text, ResolveTransferSource(function, arguments, results, index).Code);
            }

            EndReturn(text, returnCount);
            return;
        }

        if (target != function.Graph.Entry && _plans[function].RequiresCancellation(source, target))
        {
            Cancellation(text);
        }

        var parameters = function.Graph.Blocks[target.Value].Parameters;

        if (parameters.Length != count)
            throw new InvalidOperationException("Mismatched spread assignment.");

        var aliases = _valueBindings!.Aliases(target);
        List<Assignment>? assignments = null;

        for (var index = 0; index < count; index++)
        {
            var value = parameters[index];

            var destination =
                aliases?.TryGetValue(value, out var binding) == true
                ?
                Local(function, binding.Local)
                :
                RawValue(function, value);

            AddAssignment(
                ref assignments,
                count,
                destination,
                ResolveTransferSource(function, arguments, results, index),
                updateFacts: false);
        }

        EmitAssignments(text, assignments, updateFacts: false);

        if (target == nextInRegion)
            return;

        if (target == _continueTarget)
            text.AppendLine("continue;");

        else if (_plans[function].InlineExits.TryGetValue(target, out var region))
        {
            var previous = _constantValues;
            _constantValues = [];

            if (switchSection)
                text.AppendLine("{");

            EmitLinearRegion(text, function, region, continuation: null);

            if (switchSection)
                text.AppendLine("}");

            _constantValues = previous;
        }
        else
            EmitGoto(text, function, target);
    }

    private TransferSource ResolveTransferSource(
        Function function,
        ReadOnlySpan<PineVirtualValueId> arguments,
        ReadOnlySpan<TransferSource> results,
        int index) =>
        index < arguments.Length
        ?
        TransferSource.Local(Value(function, arguments[index]))
        :
        results[index - arguments.Length];

    private void EmitReturn(StringBuilder text, ReadOnlySpan<string> values)
    {
        StartReturn(text, values.Length);

        for (var index = 0; index < values.Length; index++)
        {
            if (index > 0)
                text.Append(", ");

            AppendReturnValue(text, values[index]);
        }

        EndReturn(text, values.Length);
    }

    private static void StartReturn(StringBuilder text, int count)
    {
        text.Append("return ");

        if (count == 0)
            text.Append("new global::System.ValueTuple()");

        else if (count > 1)
            text.Append('(');
    }

    private void AppendReturnValue(StringBuilder text, string variable) =>
        text.Append(
            Storage(variable) != LocalType.Pine && ConstantValue(variable) is { } literal
            ?
            Literal(literal)
            :
            Pine(variable));

    private static void EndReturn(StringBuilder text, int count) =>
        text.AppendLine(count > 1 ? ");" : ";");

    private void EmitGoto(StringBuilder text, Function function, PineBlockId target)
    {
        _targetedLabels?.Add(target);
        text.AppendLine("goto " + Label(function, target) + ";");
    }

    private void EmitLinearRegion(
        StringBuilder text, Function function, PineBasicBlock[] blocks, PineBlockId? continuation)
    {
        for (var index = 0; index < blocks.Length; index++)
        {
            _constantValues.Clear();
            EmitBlock(text, function, blocks[index], index + 1 < blocks.Length ? blocks[index + 1].Id : continuation);
        }
    }

    // A transfer operand reads at most one destination candidate; other reads are immutable
    // arguments, literal fields, or disjoint scratch storage.
    private readonly record struct TransferSource(string Code, string? ReadLocal)
    {
        public static TransferSource Local(string name) => new(name, name);
    }

    private readonly record struct Assignment(
        string Target, string Expression, string? ReadLocal, PineValue? Constant = null, LocalType? CaptureType = null);

    private void AddAssignment(
        ref List<Assignment>? assignments, int count, string target, TransferSource source, bool updateFacts)
    {
        if (target == source.Code)
        {
            if (assignments is null)
                return;

            var previous = 0;

            while (previous < assignments.Count && assignments[previous].Target != target)
                ++previous;

            if (previous == assignments.Count)
                return;
        }

        (assignments ??= new(count)).Add(
            new(
                target,
                ConvertValue(target, source.Code, Storage(source.Code)),
                source.ReadLocal,
                updateFacts ? ConstantValue(source.Code) : null));
    }

    private void EmitAssignments(StringBuilder text, List<Assignment>? assignments, bool updateFacts)
    {
        if (assignments is null)
            return;

        if (updateFacts)
        {
            foreach (var assignment in assignments)
            {
                _constantValues.Remove(assignment.Target);

                if (assignment.Constant is { } constant)
                    _constantValues[assignment.Target] = constant;
            }
        }

        if (NeedsParallelAssignmentCapture(assignments))
        {
            var first = _assignmentIndex;
            _assignmentIndex += assignments.Count;

            for (var index = 0; index < assignments.Count; index++)
            {
                var assignment = assignments[index];

                text.Append(TypeName(assignment.CaptureType ?? Storage(assignment.Target)))
                    .Append(" assignment_").Append(first + index)
                    .Append(" = ").Append(assignment.Expression).AppendLine(";");
            }

            for (var index = 0; index < assignments.Count; index++)
                text.Append(assignments[index].Target).Append(" = assignment_").Append(first + index).AppendLine(";");
        }
        else
        {
            foreach (var assignment in assignments)
                text.Append(assignment.Target).Append(" = ").Append(assignment.Expression).AppendLine(";");
        }
    }

    private static bool NeedsParallelAssignmentCapture(List<Assignment> assignments)
    {
        if (assignments.Count > 8)
        {
            var written = new HashSet<string>(StringComparer.Ordinal);

            foreach (var assignment in assignments)
            {
                if (assignment.ReadLocal is { } read && written.Contains(read))
                    return true;

                written.Add(assignment.Target);
            }

            return false;
        }

        for (var index = 1; index < assignments.Count; index++)
        {
            var read = assignments[index].ReadLocal;

            if (read is null)
                continue;

            for (var preceding = 0; preceding < index; preceding++)
            {
                if (read == assignments[preceding].Target)
                    return true;
            }
        }

        return false;
    }

    private void WriteValue(
        StringBuilder text, string destination, string source, LocalType type = LocalType.Pine, bool declare = false) =>
        WriteValue(text, destination, new TypedValue(source, type), declare);

    private void WriteValue(StringBuilder text, string destination, TypedValue source, bool declare = false)
    {
        var constant = source.PresenceCondition is null ? ConstantValue(source.Code) : null;
        _constantValues.Remove(destination);

        if (constant is not null)
            _constantValues[destination] = constant;

        if (declare)
            text.Append(TypeOf(destination)).Append(' ');

        text.AppendLine(destination + " = " + ConvertValue(Storage(destination), source) + ";");
    }

    private PineValue? ConstantValue(string expression) =>
        _literalValues.GetValueOrDefault(expression) ?? _constantValues.GetValueOrDefault(expression);

    private string Equal(string input, PineValue literal, bool negated = false)
    {
        var type = Storage(input);
        var op = negated ? " != " : " == ";
        var empty = literal.Equals(PineValue.EmptyList);
        var matchTrue = literal.Equals(PineKernelValues.TrueValue);
        var matchFalse = literal.Equals(PineKernelValues.FalseValue);
        var mismatch = negated ? "true" : "false";

        string Structural(string value) =>
            (negated ? "!" : "") + "PineValueInProcess.AreEqual(" + value + ", " + Literal(literal) + ")";

        string CompareNumber(string number, bool optional) =>
            empty && optional
            ?
            number + op + "null"
            :
            Encodings.IntegerEncoding.ParseSignedIntegerStrict(literal).IsOkOrNullable() is { } value
            ?
            number + op + Integer(value)
            :
            mismatch;

        return type switch
        {
            LocalType.Integer or LocalType.OptionalInteger => CompareNumber(input, type == LocalType.OptionalInteger),

            LocalType.IntegerWithOriginal =>
            "(" + input + ".Original is null ? " + CompareNumber(input + ".Number", optional: true) +
            " : " + Structural(input + ".Original") + ")",

            LocalType.Boolean => matchTrue || matchFalse ? (matchTrue != negated ? input : "!" + input) : mismatch,

            LocalType.OptionalBoolean =>
            matchTrue || matchFalse
            ?
            input + op + (matchTrue ? "true" : "false")
            :
            empty ? input + op + "null" : mismatch,

            _ =>
            Structural(input)
        };
    }

    private static void EmitContract(StringBuilder text, Function function)
    {
        var description =
            "Function " + function.Identity.Index + "; " +
            (function.Identity.EnvironmentConstraint is null
            ?
            "unconstrained environment."
            :
            "specialized environment.");

        var paths = function.Prepared.Parameters.ParamsPaths;
        var arguments = new string[paths.Count];

        for (var index = 0; index < arguments.Length; index++)
            arguments[index] = index + " = [" + string.Join(", ", paths[index]) + "]";

        var summary = "/// <summary>" + description + " Arguments: " + string.Join("; ", arguments) + ".</summary>";

        if (summary.Length + 4 <= FormatCSharpFile.MaximumLineLength)
        {
            text.AppendLine(summary);
            return;
        }

        text.AppendLine("/// <summary>");
        text.AppendLine("/// " + description);
        text.AppendLine("/// Arguments:");

        for (var i = 0; i < arguments.Length; i++)
            text.AppendLine("/// " + arguments[i] + (i == arguments.Length - 1 ? "." : ";"));

        text.AppendLine("/// </summary>");
    }

    private Function ForwardTarget(Function root)
    {
        var visited = new HashSet<Function>();

        while (visited.Add(root))
        {
            var plan = _plans[root];

            if (plan.Blocks.Count != 1 ||
                plan.Blocks[0].Terminator is not PineControlFlowTerminator.Invoke invoke ||
                !_tailCalls[root].Contains(plan.Blocks[0].Id) ||
                invoke.Instruction.Kind == StackInstructionKind.Eval_Const ||
                !plan.Calls.TryGetValue(plan.Blocks[0].Id, out var callee))
            {
                break;
            }

            var count = invoke.Inputs.Length;

            if (root.Prepared.Parameters.ParamsPaths.Count != count ||
                callee.Prepared.Parameters.ParamsPaths.Count != count ||
                !ForwardsInputs(plan.Blocks[0], invoke))
            {
                break;
            }

            root = callee;
        }

        return root;

        static bool ForwardsInputs(PineBasicBlock block, PineControlFlowTerminator.Invoke invoke)
        {
            var localIndex = 0;
            var resultIndex = 0;

            foreach (var operation in block.Operations)
            {
                if (operation.Instruction.Kind != StackInstructionKind.Local_Get)
                    return false;

                foreach (var index in operation.Instruction.LocalIndices)
                {
                    if (index != localIndex++)
                        return false;
                }

                foreach (var result in operation.Results)
                {
                    if (resultIndex == invoke.Inputs.Length || result != invoke.Inputs[resultIndex++])
                        return false;
                }
            }

            return localIndex == invoke.Inputs.Length && resultIndex == invoke.Inputs.Length;
        }
    }

    private void EmitOperation(
        StringBuilder text,
        Function function,
        PineBlockId blockId,
        int operationIndex,
        PineControlFlowOperation operation,
        List<string> stack)
    {
        var instruction = operation.Instruction;
        var inputs = ValueNames(function, operation.Inputs.AsSpan());
        var results = ValueNames(function, operation.Results.AsSpan());
        bool Declare(int index) => DefinesBlockLocal(operation.Results[index]);
        string Suffix() => OperationSuffix(function, blockId, operationIndex);

        switch (instruction.Kind)
        {
            case StackInstructionKind.Local_Set:
                List<Assignment>? assignments = null;
                var count = instruction.LocalIndices.Length;

                for (var index = 0; index < count; index++)
                {
                    AddAssignment(
                        ref assignments,
                        count,
                        Local(function, instruction.LocalIndices[index]),
                        TransferSource.Local(stack[stack.Count - index - 1]),
                        updateFacts: true);
                }

                EmitAssignments(text, assignments, updateFacts: true);

                return;

            case StackInstructionKind.Local_Set_Literal:
                WriteLiteral(
                    text,
                    Local(function, instruction.SingleLocalIndex),
                    instruction.Literal!.Evaluate());

                return;

            case StackInstructionKind.Push_Literal:
                WriteLiteral(text, results[0], instruction.Literal!.Evaluate(), declare: Declare(0));
                return;

            case StackInstructionKind.Length:
                WriteValue(
                    text,
                    results[0],
                    "(BigInteger)" + Pine(inputs[0]) + ".GetLength()",
                    LocalType.Integer,
                    Declare(0));

                return;

            case StackInstructionKind.Local_Get:
                for (var index = 0; index < results.Length; index++)
                {
                    var source = Local(function, instruction.LocalIndices[index]);

                    if (source != results[index])
                        WriteValue(text, results[index], source, Storage(source), Declare(index));
                }

                return;

            case StackInstructionKind.Local_Get_Skip_Head_Const:
                for (var index = 0; index < results.Length; index++)
                {
                    if (_valueAliases?.TryGetValue(operation.Results[index], out var binding) != true ||
                        binding.Projection is null)
                    {
                        WriteValue(
                            text,
                            results[index],
                            LocalProjection(function, instruction.LocalIndices[index], instruction.SkipCount!.Value),
                            declare: Declare(index));
                    }
                }

                return;

            case StackInstructionKind.Local_Int_Add_Const:
                foreach (var index in instruction.LocalIndices)
                {
                    var local = Local(function, index);

                    WriteValue(
                        text,
                        local,
                        Numeric(local) + " + " + BigIntegerConstant(instruction.IntegerLiteral!.Value),
                        LocalType.OptionalInteger);
                }

                return;

            case StackInstructionKind.Pop:
            case StackInstructionKind.Report_Malformed_Branch:
                return;

            case StackInstructionKind.Slice_Skip_Var_Equal_Const:
                var offset = "offset_" + Suffix();

                if (Declare(0))
                    text.AppendLine(TypeOf(results[0]) + " " + results[0] + ";");

                text.AppendLine(
                    "if (sliceOffset.Get(" + Numeric(inputs[1]) + ", BigInteger.One) is { } " + offset + ")");

                text.AppendLine("{");
                WriteValue(text, results[0], "false", LocalType.Boolean);

                EmitMatchCases<string>(
                    text,
                    inputs[0],
                    [(instruction.Literal!.Evaluate(), results[0])],
                    target => WriteValue(text, target, "true", LocalType.Boolean),
                    offset);

                text.AppendLine("}");
                text.AppendLine("else");
                text.AppendLine("{");

                WriteValue(
                    text,
                    results[0],
                    instruction.Literal!.Evaluate().Equals(PineValue.EmptyList) ? "true" : "false",
                    LocalType.Boolean);

                text.AppendLine("}");
                _constantValues.Remove(results[0]);
                return;

            case StackInstructionKind.Blob_Trim_Leading_Zeros:
                var suffix = Suffix();

                if (Declare(0))
                    text.AppendLine(TypeOf(results[0]) + " " + results[0] + ";");

                text.AppendLine(
                    "if (" + Pine(inputs[0]) + ".Evaluate() is PineValue.BlobValue blob_" + suffix +
                    " && " + instruction.TakeCount + " <= blob_" + suffix + ".Bytes.Length)");

                text.AppendLine("{");
                text.AppendLine("var start_" + suffix + " = 0;");

                text.AppendLine(
                    "while (start_" + suffix + " < blob_" + suffix + ".Bytes.Length - " +
                    instruction.TakeCount + " && blob_" + suffix + ".Bytes.Span[start_" + suffix + "] == 0)");

                text.AppendLine("{");
                text.AppendLine("++start_" + suffix + ";");
                Cancellation(text);
                text.AppendLine("}");

                WriteValue(
                    text,
                    results[0],
                    "PineValueInProcess.Create(PineValue.Blob(blob_" + suffix +
                    ".Bytes[start_" + suffix + "..]))");

                text.AppendLine("}");
                text.AppendLine("else {");
                WriteValue(text, results[0], "PineValueInProcess.EmptyList");
                text.AppendLine("}");
                return;

            default:
                if (results.Length != 1)
                    throw new InvalidOperationException("Ordinary operation must produce one value.");

                var operationSuffix = Suffix();

                if (ScalarExpression(instruction, inputs, operationSuffix) is { } scalar)
                    WriteValue(text, results[0], scalar, Declare(0));

                else
                {
                    WriteValue(
                        text,
                        results[0],
                        OperationExpression(instruction, inputs, operationSuffix),
                        declare: Declare(0));
                }

                return;
        }
    }

    private string BigIntegerConstant(BigInteger integer) =>
        integer.IsZero
        ?
        "BigInteger.Zero"
        :
        integer.IsOne
        ?
        "BigInteger.One"
        :
        integer == BigInteger.MinusOne
        ?
        "BigInteger.MinusOne"
        :
        TryIntegralLiteral(integer) is { } literal
        ?
        "(BigInteger)" + (integer.Sign < 0 ? "(" + literal + ")" : literal)
        :
        Integer(integer);

    private static string? TryIntegralLiteral(BigInteger value) =>
        value >= int.MinValue && value <= int.MaxValue
        ?
        value.ToString(CultureInfo.InvariantCulture)
        :
        value >= long.MinValue && value <= long.MaxValue
        ?
        value.ToString(CultureInfo.InvariantCulture) + "L"
        :
        value >= 0 && value <= ulong.MaxValue
        ?
        value.ToString(CultureInfo.InvariantCulture) + "UL"
        :
        null;

    private TypedValue? ScalarExpression(
        StackInstruction instruction,
        string[] inputs,
        string result)
    {
        (string Code, LocalType Type) Input(int index) => (inputs[index], Storage(inputs[index]));

        (string Code, LocalType Type) Constant() =>
            (BigIntegerConstant(instruction.IntegerLiteral!.Value), LocalType.Integer);

        TypedValue Boolean(string expression) => new(expression, LocalType.Boolean);

        TypedValue Math(string op, (string Code, LocalType Type) right, string? multiplier = null) =>
            IntegerOperation(op, Input(0), right, result, multiplier: multiplier);

        if (IntegerComparison(instruction, inputs, result) is { } comparison)
            return comparison;

        return instruction.Kind switch
        {
            StackInstructionKind.Int_Add_Binary => Math("+", Input(1)),
            StackInstructionKind.Int_Add_Const => Math("+", Constant()),
            StackInstructionKind.Int_Mul_Binary => Math("*", Input(1)),

            StackInstructionKind.Int_Mul_Const when instruction.IntegerLiteral == BigInteger.MinusOne =>
            new(
                "-" + Numeric(inputs[0]),
                Storage(inputs[0]) == LocalType.Integer ? LocalType.Integer : LocalType.OptionalInteger),

            StackInstructionKind.Int_Mul_Const => Math("*", Constant()),

            StackInstructionKind.Int_Mul_Const_Add_Binary when instruction.IntegerLiteral == BigInteger.MinusOne =>
            Math("-", Input(1)),

            StackInstructionKind.Int_Mul_Const_Add_Binary =>
            Math("+", Input(1), BigIntegerConstant(instruction.IntegerLiteral!.Value)),

            StackInstructionKind.Length_Equal_Const =>
            Boolean(LengthEqual(inputs[0], instruction.IntegerLiteral!.Value)),

            StackInstructionKind.Equal_Binary =>
            Boolean(BinaryEquality(inputs[0], inputs[1], false)),

            StackInstructionKind.Not_Equal_Binary =>
            Boolean(BinaryEquality(inputs[0], inputs[1], true)),

            StackInstructionKind.Equal_Binary_Const =>
            Boolean(Equal(inputs[0], instruction.Literal!.Evaluate())),

            StackInstructionKind.Equal_Any_Const =>
            Boolean(ConstantMembershipExpression(inputs[0], instruction.Literal!.Evaluate())),

            StackInstructionKind.Slice_Skip_Var_Equal_Any_Const =>
            Boolean(
                Pine(inputs[0]) + ".SliceSkipVarEqualAnyConst(" + Numeric(inputs[1]) + ", " +
                BigIntegerConstant(instruction.IntegerLiteral!.Value) + ", (PineValue.ListValue)" +
                MaterializedLiteral(instruction.Literal!.Evaluate()) + ")"),

            StackInstructionKind.Not_Equal_Binary_Const =>
            Boolean(Equal(inputs[0], instruction.Literal!.Evaluate(), negated: true)),

            StackInstructionKind.Is_List_Value => Boolean(Pine(inputs[0]) + ".IsList()"),
            StackInstructionKind.Is_Blob_Value => Boolean(Pine(inputs[0]) + ".IsBlob()"),

            StackInstructionKind.Int_In_Range_Const or StackInstructionKind.Int_Unsigned_In_Range_Const when instruction.IntegerRange is { } range =>
            IntegerRangeComparison(
                Input(0),
                range,
                result,
                unsigned: instruction.Kind == StackInstructionKind.Int_Unsigned_In_Range_Const),

            StackInstructionKind.Logical_And_Binary =>
            Boolean("(" + Truth(inputs[0]) + ") && (" + Truth(inputs[1]) + ")"),

            StackInstructionKind.Negate when Storage(inputs[0]) is LocalType.Boolean or LocalType.OptionalBoolean =>
            new("!" + inputs[0], Storage(inputs[0])),

            _ =>
            null
        };
    }

    private string OperationExpression(StackInstruction instruction, string[] inputs, string suffix)
    {
        var a = inputs.Length > 0 ? Pine(inputs[0]) : "";
        var b = inputs.Length > 1 ? Pine(inputs[1]) : "";
        var integerB = inputs.Length > 1 ? Numeric(inputs[1]) : "";
        string L() => Literal(instruction.Literal!.Evaluate());
        string Kernel(string name) => "PineValueInProcess.Create(Kernel." + name + "(" + a + ".Evaluate()))";

        string Binary(string name) =>
            "PineValueInProcess.Create(Specialized." + name +
            "(" + a + ".Evaluate(), " + b + ".Evaluate()))";

        string BitConst(string name) =>
            "PineValueInProcess.Create(Specialized." + name +
            "(" + a + ".Evaluate(), " + L() + ".Evaluate()))";

        string Shift(string name, bool constant) =>
            constant
            ?
            "PineValueInProcess.Create(Specialized." + name + "(" + instruction.ShiftCount + ", " + a + ".Evaluate()))"
            :
            integerB + " is { } shift_" + suffix + " ? PineValueInProcess.Create(Specialized." + name +
            "(shift_" + suffix + ", " + a + ".Evaluate())) : PineValueInProcess.EmptyList";

        string CountOperation(string name) =>
            integerB + " is { } count_" + suffix +
            " ? PineValueInProcess." +
            name +
            "((int)count_" +
            suffix +
            ", " +
            a +
            ") : PineValueInProcess.EmptyList";

        string Const(string op, bool comparison = false, bool unsigned = false) =>
            IntegerUnary(a, instruction.IntegerLiteral!.Value, op, comparison, suffix, unsigned);

        return instruction.Kind switch
        {
            StackInstructionKind.Concat_Generic => "PineValueInProcess.Concat(" + a + ")",
            StackInstructionKind.Concat_Binary => "PineValueInProcess.ConcatBinary(" + a + ", " + b + ")",
            StackInstructionKind.Build_List => ListFromOperands(inputs),

            StackInstructionKind.Build_List_With_Prefix =>
            ListFromOperands(inputs, instruction.Literal!.ListItemsOrNull()!),

            StackInstructionKind.Prepend_List_Items =>
            inputs.Length == 2
            ?
            "PineValueInProcess.PrependItem(" + a + ", " + b + ")"
            :
            Pine(inputs[^1]) + ".IsList() ? PineValueInProcess.ConcatBinary(" +
            ListFromOperands(inputs.AsSpan()[..^1]) + ", " + Pine(inputs[^1]) + ") : PineValueInProcess.EmptyList",

            StackInstructionKind.Append_List_Items =>
            a + ".IsList() ? PineValueInProcess.ConcatBinary(" +
            a + ", " + ListFromOperands(inputs.AsSpan()[1..]) + ") : PineValueInProcess.EmptyList",

            StackInstructionKind.Skip_Generic => Kernel("skip"),
            StackInstructionKind.Take_Generic => Kernel("take"),
            StackInstructionKind.Skip_Binary => CountOperation("Skip"),
            StackInstructionKind.Take_Binary => CountOperation("Take"),
            StackInstructionKind.Skip_Const => "PineValueInProcess.Skip(" + instruction.SkipCount + ", " + a + ")",
            StackInstructionKind.Take_Const => "PineValueInProcess.Take(" + instruction.TakeCount + ", " + a + ")",

            StackInstructionKind.Take_Last_Const =>
            "PineValueInProcess.TakeLast(" + instruction.TakeCount + ", " + a + ")",

            StackInstructionKind.Skip_Head_Const => a + ".GetElementAt(" + instruction.SkipCount + ")",

            StackInstructionKind.Skip_Head_Binary =>
            integerB + " is { } index_" + suffix +
            " ? " + a + ".GetElementAt((int)index_" + suffix + ") : PineValueInProcess.EmptyList",

            StackInstructionKind.Head_Generic => a + ".GetElementAt(0)",
            StackInstructionKind.Reverse => "PineValueInProcess.Reverse(" + a + ")",

            StackInstructionKind.Slice_Skip_Var_Take_Const =>
            integerB + " is { } skip_" + suffix +
            " ? PineValueInProcess.Slice(skip_" + suffix + " < 0 ? 0 : (int)skip_" + suffix + ", " +
            instruction.TakeCount + ", " + a + ") : PineValueInProcess.EmptyList",

            StackInstructionKind.Slice_Skip_Var_Take_Var =>
            integerB + " is { } skip_" + suffix + " && " +
            Numeric(inputs[2]) + " is { } take_" + suffix + " ? PineValueInProcess.Slice((int)skip_" + suffix +
            ", (int)take_" + suffix + ", " + a + ") : PineValueInProcess.EmptyList",

            StackInstructionKind.Equal_Generic => Kernel("equal"),
            StackInstructionKind.Negate => Kernel("negate"),
            StackInstructionKind.Int_Is_Sorted_Asc_Generic => Kernel("int_is_sorted_asc"),
            StackInstructionKind.Int_Add_Generic => Kernel("int_add"),
            StackInstructionKind.Int_Mul_Generic => Kernel("int_mul"),
            StackInstructionKind.Int_Unsigned_Add_Const => Const("+", unsigned: true),
            StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const => Const("<=", true, true),
            StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const => Const(">=", true, true),
            StackInstructionKind.Bit_And_Generic => Kernel("bit_and"),
            StackInstructionKind.Bit_Or_Generic => Kernel("bit_or"),
            StackInstructionKind.Bit_Xor_Generic => Kernel("bit_xor"),
            StackInstructionKind.Bit_Not => Kernel("bit_not"),
            StackInstructionKind.Bit_And_Binary => Binary("bit_and"),
            StackInstructionKind.Bit_Or_Binary => Binary("bit_or"),
            StackInstructionKind.Bit_Xor_Binary => Binary("bit_xor"),
            StackInstructionKind.Bit_And_Const => BitConst("bit_and"),
            StackInstructionKind.Bit_Or_Const => BitConst("bit_or"),
            StackInstructionKind.Bit_Shift_Left_Generic => Kernel("bit_shift_left"),
            StackInstructionKind.Bit_Shift_Right_Generic => Kernel("bit_shift_right"),
            StackInstructionKind.Bit_Shift_Left_Binary => Shift("bit_shift_left", false),
            StackInstructionKind.Bit_Shift_Right_Binary => Shift("bit_shift_right", false),
            StackInstructionKind.Bit_Shift_Left_Const => Shift("bit_shift_left", true),
            StackInstructionKind.Bit_Shift_Right_Const => Shift("bit_shift_right", true),

            StackInstructionKind.Select_Value_Const =>
            MapExpression(
                a,
                instruction.ValueMap!,
                Literal(instruction.Literal!.Evaluate())),

            _ =>
            throw new NotImplementedException("OperationExpression does not handle: " + instruction.Kind)
        };
    }

    internal static bool Supports(StackInstructionKind kind) =>
        kind switch
        {
            StackInstructionKind.Push_Literal or
            StackInstructionKind.Local_Set or StackInstructionKind.Local_Get or
            StackInstructionKind.Local_Get_Skip_Head_Const or StackInstructionKind.Local_Set_Literal or
            StackInstructionKind.Local_Int_Add_Const or StackInstructionKind.Pop or StackInstructionKind.Report_Malformed_Branch or
            StackInstructionKind.Length or StackInstructionKind.Length_Equal_Const or
            StackInstructionKind.Concat_Generic or StackInstructionKind.Concat_Binary or
            StackInstructionKind.Prepend_List_Items or StackInstructionKind.Append_List_Items or
            StackInstructionKind.Slice_Skip_Var_Take_Var or StackInstructionKind.Slice_Skip_Var_Take_Const or
            StackInstructionKind.Skip_Generic or StackInstructionKind.Skip_Binary or StackInstructionKind.Skip_Const or
            StackInstructionKind.Take_Generic or StackInstructionKind.Take_Binary or StackInstructionKind.Take_Const or
            StackInstructionKind.Take_Last_Const or StackInstructionKind.Skip_Head_Binary or
            StackInstructionKind.Skip_Head_Const or StackInstructionKind.Head_Generic or StackInstructionKind.Reverse or
            StackInstructionKind.Build_List or StackInstructionKind.Build_List_With_Prefix or
            StackInstructionKind.Equal_Binary or StackInstructionKind.Not_Equal_Binary or
            StackInstructionKind.Equal_Binary_Const or StackInstructionKind.Not_Equal_Binary_Const or
            StackInstructionKind.Equal_Any_Const or
            StackInstructionKind.Equal_Generic or StackInstructionKind.Is_List_Value or StackInstructionKind.Is_Blob_Value or
            StackInstructionKind.Negate or StackInstructionKind.Int_Is_Sorted_Asc_Generic or
            StackInstructionKind.Int_Less_Than_Binary or StackInstructionKind.Int_Less_Than_Or_Equal_Binary or
            StackInstructionKind.Int_Less_Than_Const or StackInstructionKind.Int_Less_Than_Or_Equal_Const or
            StackInstructionKind.Int_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_In_Range_Const or StackInstructionKind.Int_Unsigned_In_Range_Const or
            StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const or
            StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_Add_Binary or StackInstructionKind.Int_Add_Const or
            StackInstructionKind.Int_Unsigned_Add_Const or StackInstructionKind.Int_Add_Generic or
            StackInstructionKind.Int_Mul_Const_Add_Binary or StackInstructionKind.Int_Mul_Binary or
            StackInstructionKind.Int_Mul_Const or StackInstructionKind.Int_Mul_Generic or
            StackInstructionKind.Bit_And_Generic or StackInstructionKind.Bit_And_Binary or StackInstructionKind.Bit_And_Const or
            StackInstructionKind.Bit_Or_Generic or StackInstructionKind.Bit_Or_Binary or StackInstructionKind.Bit_Or_Const or
            StackInstructionKind.Bit_Xor_Generic or StackInstructionKind.Bit_Xor_Binary or StackInstructionKind.Bit_Not or
            StackInstructionKind.Bit_Shift_Left_Binary or StackInstructionKind.Bit_Shift_Left_Const or
            StackInstructionKind.Bit_Shift_Left_Generic or StackInstructionKind.Bit_Shift_Right_Binary or
            StackInstructionKind.Bit_Shift_Right_Const or StackInstructionKind.Bit_Shift_Right_Generic or
            StackInstructionKind.Logical_And_Binary or StackInstructionKind.Blob_Trim_Leading_Zeros or
            StackInstructionKind.Slice_Skip_Var_Equal_Const or StackInstructionKind.Slice_Skip_Var_Equal_Any_Const or
            StackInstructionKind.Select_Value_Const =>
            true,

            _ =>
            false
        };

    private string IntegerUnary(
        string a, BigInteger value, string op, bool comparison, string suffix, bool unsigned = false) =>
        (unsigned ? "Kernel.UnsignedIntegerFromValueRelaxed(" + a + ".Evaluate())" : a + ".AsInteger()") +
        " is { } integer_" + suffix + " ? PineValueInProcess." + (comparison ? "CreateBool" : "CreateInteger") +
        "(integer_" + suffix + " " + op + " " + Integer(value) + ") : PineValueInProcess.EmptyList";

    private string Integer(BigInteger value) =>
        TryIntegralLiteral(value) ??
        Literal(Encodings.IntegerEncoding.EncodeSignedInteger(value)) + ".AsInteger()!.Value";

    private void EmitReconstructedReturn(StringBuilder text, ReturnValueLayout layout, Func<int, string> component)
    {
        if (layout.Recipe is not ReturnValueLayout.Node.Variant variant)
        {
            text.AppendLine("return " + Reconstruct(layout, component) + ";");
            return;
        }

        for (var index = 0; index < variant.Cases.Length; index++)
        {
            text.AppendLine(
                "if (PineValueInProcess.AreEqual(" + component(variant.Index) + ", " +
                Literal(layout.Slots[variant.Index].Keys[index]) + ")) {");

            text.AppendLine("return " + Reconstruct(layout, component, variant.Cases[index]) + ";");
            text.AppendLine("}");
        }

        text.AppendLine(
            "throw new global::System.InvalidOperationException(\"Invalid return discriminant in slot " +
            variant.Index + ".\");");
    }

    private string Reconstruct(
        ReturnValueLayout layout,
        Func<int, string> component,
        ReturnValueLayout.Node? recipe = null)
    {
        string Build(ReturnValueLayout.Node node) =>
            node switch
            {
                ReturnValueLayout.Node.Fixed fixedValue => Literal(fixedValue.Value),

                ReturnValueLayout.Node.Component item =>
                layout.Slots[item.Index].IsMapped
                ?
                MapExpression(
                    component(item.Index),
                    item.Values.Select(
                        (value, index) =>
                        KeyValuePair.Create(layout.Slots[item.Index].Keys[index], value)),
                    "throw new global::System.InvalidOperationException(\"Invalid return discriminant in slot " +
                    item.Index +
                    ".\")")
                :
                component(item.Index),

                ReturnValueLayout.Node.List list => BuildList(list),

                ReturnValueLayout.Node.Variant variant => Choice(variant),

                _ =>
                throw new NotImplementedException("Reconstruct does not handle: " + node.GetType().Name)
            };

        string BuildList(ReturnValueLayout.Node.List list)
        {
            if (FixedTree(list) is { } literal)
                return Literal(literal);

            var items = new string[list.Items.Length];

            for (var index = 0; index < items.Length; index++)
                items[index] = Build(list.Items[index]);

            return List(items);
        }

        string Choice(ReturnValueLayout.Node.Variant variant)
        {
            var result =
                "throw new global::System.InvalidOperationException(\"Invalid return discriminant in slot " +
                variant.Index + ".\")";

            for (var index = variant.Cases.Length - 1; index >= 0; index--)
            {
                result =
                    "(PineValueInProcess.AreEqual(" + component(variant.Index) + ", " +
                    Literal(layout.Slots[variant.Index].Keys[index]) + ") ? " + Build(variant.Cases[index]) +
                    " : " + result + ")";
            }

            return result;
        }

        return Build(recipe ?? layout.Recipe);
    }

    private static PineValue? FixedTree(ReturnValueLayout.Node node)
    {
        switch (node)
        {
            case ReturnValueLayout.Node.Fixed fixedValue:
                return fixedValue.Value;

            case ReturnValueLayout.Node.List list:
                if (list.Items.IsEmpty)
                    return PineValue.EmptyList;

                if (FixedTree(list.Items[0]) is not { } first)
                    return null;

                var items = new PineValue[list.Items.Length];
                items[0] = first;

                for (var index = 1; index < items.Length; index++)
                {
                    if (FixedTree(list.Items[index]) is not { } item)
                        return null;

                    items[index] = item;
                }

                return PineValue.List(items);

            case ReturnValueLayout.Node.Component:
            case ReturnValueLayout.Node.Variant:
                return null;

            default:
                throw new NotImplementedException("FixedTree does not handle: " + node.GetType().Name);
        }
    }

    private string MapExpression(string input, IEnumerable<KeyValuePair<PineValue, PineValue>> map, string fallback)
    {
        var items = Ordered(map).ToArray();

        if (items.Length <= 2)
        {
            var result = fallback;

            for (var index = items.Length - 1; index >= 0; index--)
            {
                var item = items[index];

                result =
                    "(PineValueInProcess.AreEqual(" + input + ", " + Literal(item.Key) + ") ? " +
                    Literal(item.Value) + " : " + result + ")";
            }

            return result;
        }

        var selected = "mapped_" + _lookupIndex++;

        return
            "(" + ValueMapFromOrdered(items) + ".TryGetValue(" + input + ".Evaluate(), out var " + selected +
            ") ? " + selected + " : " + fallback + ")";
    }

    private string ConstantMembershipExpression(string input, PineValue members) =>
        Pine(input) + ".EqualAnyConst((PineValue.ListValue)" + MaterializedLiteral(members) + ")";

    private IEnumerable<KeyValuePair<PineValue, PineValue>> Ordered(
        IEnumerable<KeyValuePair<PineValue, PineValue>> map) =>
        map.OrderBy(
            item => Convert.ToHexStringLower(_canonicalHashCache.GetHash(item.Key).Span),
            StringComparer.Ordinal);

    private string SwitchTable(IEnumerable<PineSwitchCase> cases)
    {
        var items =
            cases.Select((item, index) => KeyValuePair.Create(item.Literal, index))
            .DistinctBy(item => item.Key).ToArray();

        var entries = new PineValue[items.Length];

        for (var index = 0; index < entries.Length; index++)
        {
            var item = items[index];
            entries[index] = PineValue.List([item.Key, Encodings.IntegerEncoding.EncodeSignedInteger(item.Value)]);
        }

        var identity = PineValue.List(entries);

        if (!_switchTables.TryGetValue(identity, out var table))
        {
            foreach (var item in items)
                Literal(item.Key);

            table = (_literalNaming.TableName("Switch", identity), items);
            _switchTables.Add(identity, table);
        }

        return _literalModuleAlias + "." + table.Name;
    }

    private string ValueMap(IEnumerable<KeyValuePair<PineValue, PineValue>> map) =>
        ValueMapFromOrdered(Ordered(map));

    private string ValueMapFromOrdered(IEnumerable<KeyValuePair<PineValue, PineValue>> ordered)
    {
        var items = ordered.DistinctBy(item => item.Key).ToArray();

        var entries = new PineValue[items.Length];

        for (var index = 0; index < entries.Length; index++)
            entries[index] = PineValue.List([items[index].Key, items[index].Value]);

        var identity = PineValue.List(entries);

        if (!_valueMaps.TryGetValue(identity, out var table))
        {
            foreach (var item in items)
            {
                Literal(item.Key);
                Literal(item.Value);
            }

            table = (_literalNaming.TableName("Map", identity), items);
            _valueMaps.Add(identity, table);
        }

        return _literalModuleAlias + "." + table.Name;
    }

    private string MaterializedLiteral(PineValue value) => MaterializedLiteral(value, inLiteralModule: false);

    private string MaterializedLiteral(PineValue value, bool inLiteralModule)
    {
        Literal(value);

        return
            value.Equals(PineValue.EmptyList)
            ?
            "PineValue.EmptyList"
            :
            value.Equals(PineKernelValues.TrueValue)
            ?
            "global::Pine.Core.PineLanguage.PineKernelValues.TrueValue"
            :
            value.Equals(PineKernelValues.FalseValue)
            ?
            "global::Pine.Core.PineLanguage.PineKernelValues.FalseValue"
            :
            (inLiteralModule ? "" : _literalModuleAlias + ".") + "Materialized_" + _literalNames[value];
    }

    private string Literal(PineValue value, bool inLiteralModule = false)
    {
        var singleton =
            value.Equals(PineValue.EmptyList)
            ?
            "PineValueInProcess.EmptyList"
            :
            value.Equals(PineKernelValues.TrueValue)
            ?
            "PineValueInProcess.KernelTrueValue"
            :
            value.Equals(PineKernelValues.FalseValue) ? "PineValueInProcess.KernelFalseValue" : null;

        if (singleton is not null)
        {
            _literalValues[singleton] = value;
            return singleton;
        }

        if (!_literalNames.TryGetValue(value, out var name))
        {
            if (value is PineValue.ListValue list)
            {
                foreach (var item in list.Items.Span)
                    Literal(item);
            }

            var declaration = _literalNaming.DescribeValue(value);
            name = declaration.Name;
            _literalNames.Add(value, name);
            _literals.Add(new(value, name, declaration.Integer, declaration.Text));
        }

        if (inLiteralModule)
            return name;

        var expression = _literalModuleAlias + "." + name;
        _literalValues[expression] = value;
        return expression;
    }

    private readonly record struct LiteralDeclaration(PineValue Value, string Name, BigInteger? Integer, string? Text)
    {
        private int SortKind => Integer.HasValue ? 0 : Text is not null ? 1 : Value is PineValue.BlobValue ? 2 : 3;

        public static int Compare(LiteralDeclaration left, LiteralDeclaration right)
        {
            var kind = left.SortKind.CompareTo(right.SortKind);

            if (kind != 0)
                return kind;

            if (left.Integer is { } leftInteger && right.Integer is { } rightInteger)
                return leftInteger.CompareTo(rightInteger);

            // For canonical UTF-32 big-endian strings, byte order gives scalar count, then code point order.
            if (left.Value is PineValue.BlobValue leftBlob && right.Value is PineValue.BlobValue rightBlob)
                return CSharpDeclarationOrder.BlobValueDeclarationOrder.Instance.Compare(leftBlob, rightBlob);

            if (left.Value is PineValue.ListValue leftList && right.Value is PineValue.ListValue rightList)
            {
                var depth = leftList.MaxDepth.CompareTo(rightList.MaxDepth);

                if (depth != 0)
                    return depth;

                var itemCount = leftList.Items.Length.CompareTo(rightList.Items.Length);

                // Names are already unique and content-derived, so no recursive tie-break is needed.
                return itemCount != 0 ? itemCount : StringComparer.Ordinal.Compare(left.Name, right.Name);
            }

            throw new NotImplementedException("Compare does not handle literal kind: " + left.Value.GetType().Name);
        }
    }

    private string EmitLiterals()
    {
        var text = new StringBuilder(ModuleHeader());

        if (_literals.Count > 0 || _switchTables.Count > 0 || _valueMaps.Count > 0)
            text.Append(PineValueAlias);

        if (_literals.Count > 0 || _valueMaps.Count > 0)
            text.Append(PineValueInProcessAlias);

        text.AppendLine("public static class " + _options.LiteralsClassName).AppendLine("{");

        // A list's initializer reads its children's fields, which must already have been initialized.
        _literals.Sort(LiteralDeclaration.Compare);

        foreach (var (value, name, _, stringValue) in _literals)
        {
            text.Append("public static readonly PineValue Materialized_").Append(name).Append(" = ");

            switch (value)
            {
                case PineValue.BlobValue when stringValue is not null:
                    text.Append("global::Pine.Core.Encodings.StringEncoding.ValueFromString(")
                        .Append(SymbolDisplay.FormatLiteral(stringValue, quote: true)).AppendLine(");");

                    break;

                case PineValue.BlobValue blob:
                    text.Append("PineValue.Blob(new byte[] { ");
                    var bytes = blob.Bytes.Span;

                    for (var index = 0; index < bytes.Length; index++)
                    {
                        if (index > 0)
                            text.Append(", ");

                        text.Append(bytes[index]);
                    }

                    text.AppendLine(" });");
                    break;

                case PineValue.ListValue list:
                    text.Append("PineValue.List([");
                    var items = list.Items.Span;

                    for (var index = 0; index < items.Length; index++)
                    {
                        if (index > 0)
                            text.Append(", ");

                        text.Append(MaterializedLiteral(items[index], inLiteralModule: true));
                    }

                    text.AppendLine("]);");
                    break;

                default:
                    throw new NotImplementedException("EmitLiterals does not handle: " + value.GetType().Name);
            }

            text.Append("public static PineValueInProcess ")
                .Append(name).Append(" => Literal_").Append(name).AppendLine(".Value;");

            text.Append("private static class Literal_").AppendLine(name);
            text.AppendLine("{");

            text.Append(
                "internal static readonly PineValueInProcess Value = PineValueInProcess.CreateFullyRepresented(Materialized_")
                .Append(name);

            if (value is PineValue.ListValue parent)
            {
                text.Append(", [");
                var items = parent.Items.Span;

                for (var index = 0; index < items.Length; index++)
                {
                    if (index > 0)
                        text.Append(", ");

                    text.Append(Literal(items[index], inLiteralModule: true));
                }

                text.Append(']');
            }

            text.AppendLine(");");
            text.AppendLine("}");
        }

        foreach (var table in _switchTables.Values.OrderBy(table => table.Name, StringComparer.Ordinal))
        {
            text.AppendLine(
                "public static readonly global::System.Collections.Frozen.FrozenDictionary<PineValue, int> " +
                table.Name + " = global::System.Collections.Frozen.FrozenDictionary.ToFrozenDictionary(" +
                "new global::System.Collections.Generic.Dictionary<PineValue, int>");

            text.AppendLine("{");

            foreach (var item in table.Items)
                text.AppendLine("[" + MaterializedLiteral(item.Key, inLiteralModule: true) + "] = " + item.Value + ",");

            text.AppendLine("});");
        }

        foreach (var table in _valueMaps.Values.OrderBy(table => table.Name, StringComparer.Ordinal))
        {
            text.AppendLine(
                "public static readonly global::System.Collections.Frozen.FrozenDictionary<PineValue, PineValueInProcess> " +
                table.Name + " = global::System.Collections.Frozen.FrozenDictionary.ToFrozenDictionary(" +
                "new global::System.Collections.Generic.Dictionary<PineValue, PineValueInProcess>");

            text.AppendLine("{");

            foreach (var item in table.Items)
            {
                text.AppendLine(
                    "[" + MaterializedLiteral(item.Key, inLiteralModule: true) + "] = " +
                    Literal(item.Value, inLiteralModule: true) + ",");
            }

            text.AppendLine("});");
        }

        return
            CSharpFormat.FormatCSharpFile(text.AppendLine("}").ToString())
            .Extract(error => throw new InvalidOperationException("C# formatting did not converge: " + error));
    }

    private const string PineValueAlias = "using PineValue = global::Pine.Core.PineLanguage.PineValue;\n";

    private const string PineValueInProcessAlias =
        "using PineValueInProcess = global::Pine.Core.Internal.PineValueInProcess;\n";

    private const string NullableHeader = "#nullable enable\n";

    private string NamespaceHeader() =>
        _options.ContainerNamespace is null ? "" : "\nnamespace " + _options.ContainerNamespace + ";\n\n";

    private string ModuleHeader() => NullableHeader + NamespaceHeader();

    private const string NumericsImport = "using global::System.Numerics;\n";

    private string Header() =>
        NullableHeader +
        (_options.ContainerNamespace is null ? NumericsImport : "") +
        (_literals.Count > 0 || _switchTables.Count > 0 || _valueMaps.Count > 0
        ?
        "using " + _literalModuleAlias + " = global::" + _options.LiteralsTypeName + ";\n"
        :
        "") +
        NamespaceHeader() +
        (_options.ContainerNamespace is null ? "" : NumericsImport) +
        PineValueAlias +
        PineValueInProcessAlias +
        "using SliceOffset = global::Pine.Core.DotNet.PineCSharpSliceOffset;\n" +
        "using Kernel = global::Pine.Core.PineLanguage.BuiltinFunction;\n" +
        "using Specialized = global::Pine.Core.Internal.BuiltinFunctionSpecialized;\n" +
        "using BlobMemory = global::System.ReadOnlyMemory<byte>;\n" +
        "using ListMemory = global::System.ReadOnlyMemory<global::Pine.Core.PineLanguage.PineValue>;\n" +
        string.Concat(
            _functions.Select(function => function.Prepared.Returns.SlotCount).Where(count => count > 1)
            .Distinct().Order().Select(
                count => "using Return_" + count + " = (\n" +
                    string.Join(
                        ",\n",
                        Enumerable.Range(0, count).Select(
                            index =>
                            "    global::Pine.Core.Internal.PineValueInProcess item" + index)) + ");\n"));

    private void Cancellation(StringBuilder text)
    {
        if (_options.EnableCancellation)
            text.AppendLine("cancellationToken.ThrowIfCancellationRequested();");
    }

    private IEnumerable<string> TokenParameter() =>
        _options.EnableCancellation ? ["global::System.Threading.CancellationToken cancellationToken"] : [];

    private IEnumerable<string> TokenArgument() => _options.EnableCancellation ? ["cancellationToken"] : [];

    private static string Project(string source, IEnumerable<int> path) =>
        path.Aggregate(source, (current, index) => current + ".GetElementAt(" + index + ")");

    private string Local(Function function, int index) =>
        _directArguments is { } arguments && index < arguments.Length && arguments[index]
        ?
        "argument_" + index
        :
        RawLocal(function, index);

    private static string RawLocal(Function function, int index) =>
        index < function.Prepared.Parameters.ParamsPaths.Count
        ?
        "state_" + index
        :
        "local_" + function.Identity.Index + "_" + index;

    private string[] ValueNames(Function function, ReadOnlySpan<PineVirtualValueId> values)
    {
        if (values.IsEmpty)
            return [];

        var names = new string[values.Length];

        for (var index = 0; index < names.Length; index++)
            names[index] = Value(function, values[index]);

        return names;
    }

    private string Value(Function function, PineVirtualValueId value)
    {
        if (_valueAliases?.TryGetValue(value, out var binding) != true)
            return StorageName(function, value);

        if (binding.Projection is { } projection)
            return StorageName(function, projection);

        if (binding.Literal is not { } literal)
            return Local(function, binding.Local);

        var type = Storage(RawValue(function, value));

        if (type == LocalType.Pine)
            return Literal(literal);

        var expression =
            type switch
            {
                LocalType.Boolean => literal.Equals(PineKernelValues.TrueValue) ? "true" : "false",

                LocalType.Integer =>
                BigIntegerConstant(Encodings.IntegerEncoding.ParseSignedIntegerStrict(literal).IsOkOrNullable()!.Value),

                _ =>
                throw new InvalidOperationException("Unsupported native literal binding: " + type)
            };

        _boundLiteralTypes[expression] = type;
        _literalValues[expression] = literal;
        return expression;
    }

    private static string RawValue(Function function, PineVirtualValueId value) =>
        "value_" + function.Identity.Index + "_" + value.Value;

    // Blocks share a C# scope, and different operations can define the same virtual value.
    private static string OperationSuffix(Function function, PineBlockId block, int index) =>
        function.Identity.Index + "_" + block.Value + "_" + index;

    private bool DefinesBlockLocal(PineVirtualValueId value) =>
        _valueBindings!.IsBlockScoped(value) && !_valueBindings.TryScratch(value, out _) &&
        (_valueAliases?.TryGetValue(value, out var binding) != true || !binding.IsStore);

    private string StorageName(Function function, PineVirtualValueId value) =>
        _valueBindings?.TryScratch(value, out var temporary) == true
        ?
        Scratch(function, temporary.Type, temporary.Index)
        :
        RawValue(function, value);

    private static string Label(Function function, PineBlockId block) =>
        "function_" + function.Identity.Index + "_block_" + block.Value;

    private string MethodName(Function function) => _methodNames[function];

    private static IEnumerable<string> Parameters(Function function) =>
        Enumerable.Range(0, function.Prepared.Parameters.ParamsPaths.Count)
        .Select(index => "PineValueInProcess argument_" + index);

    private static string ReturnType(ReturnValueLayout layout) =>
        layout.SlotCount switch
        {
            0 => "global::System.ValueTuple",
            1 => "PineValueInProcess",

            _ =>
            "Return_" + layout.SlotCount
        };

    private static string Component(string result, ReturnValueLayout layout, int index) =>
        layout.SlotCount == 1 ? result : result + ".item" + index;

    private static string Tuple(IEnumerable<string> values)
    {
        var array = values.ToArray();

        return array.Length switch
        {
            0 =>
            "new global::System.ValueTuple()",

            1 =>
            array[0],

            _ =>
            "(" + string.Join(", ", array) + ")"
        };
    }

    private string ListFromOperands(
        ReadOnlySpan<string> operands,
        IReadOnlyList<Internal.PineValueInProcess>? prefix = null)
    {
        var prefixCount = prefix?.Count ?? 0;

        if (prefixCount == 0 && operands.IsEmpty)
            return Literal(PineValue.EmptyList);

        var items = new string[prefixCount + operands.Length];

        for (var index = 0; index < prefixCount; index++)
            items[index] = Literal(prefix![index].Evaluate());

        for (var index = 0; index < operands.Length; index++)
            items[prefixCount + index] = Pine(operands[index]);

        return List(items);
    }

    private string List(string[] items)
    {
        if (items.Length == 0)
            return Literal(PineValue.EmptyList);

        if (ConstantValue(items[0]) is { } first)
        {
            var constants = new PineValue[items.Length];
            constants[0] = first;
            var index = 1;

            for (; index < items.Length && ConstantValue(items[index]) is { } constant; index++)
                constants[index] = constant;

            if (index == items.Length)
                return Literal(PineValue.List(constants));
        }

        return "PineValueInProcess.CreateList(new PineValueInProcess[] { " + string.Join(", ", items) + " })";
    }

    private static bool IsTailCall(Function function, PineBlockId blockId, Function callee)
    {
        if (!function.Prepared.Returns.Equals(callee.Prepared.Returns))
            return false;

        if (function.Graph.Blocks[blockId.Value].Terminator is PineControlFlowTerminator.TailInvoke)
            return true;

        return
            function.Graph.Blocks[blockId.Value].Terminator is PineControlFlowTerminator.Invoke invoke &&
            (invoke.Instruction.Kind != StackInstructionKind.Eval_Const ||
            callee.Prepared.Returns.Equals(ReturnValueLayout.Canonical)) &&
            function.Graph.ForwardsInvocationResult(invoke, function.Prepared.Returns.SlotCount);
    }

    private static List<List<T>> Components<T>(IReadOnlyList<T> nodes, Dictionary<T, List<T>> successors) where T : notnull
    {
        var indices = new Dictionary<T, int>(nodes.Count);
        var low = new Dictionary<T, int>(nodes.Count);
        var active = new HashSet<T>();
        var stack = new Stack<T>();
        var result = new List<List<T>>();

        void Visit(T node)
        {
            indices[node] = low[node] = indices.Count;
            stack.Push(node);
            active.Add(node);

            if (successors.TryGetValue(node, out var adjacent))
            {
                foreach (var next in adjacent)
                {
                    if (!indices.TryGetValue(next, out var nextIndex))
                    {
                        Visit(next);
                        low[node] = Math.Min(low[node], low[next]);
                    }
                    else if (active.Contains(next))
                        low[node] = Math.Min(low[node], nextIndex);
                }
            }

            if (low[node] != indices[node])
                return;

            var component = new List<T>();
            T item;

            do
            {
                item = stack.Pop();
                active.Remove(item);
                component.Add(item);
            }
            while (!EqualityComparer<T>.Default.Equals(node, item));

            component.Reverse();
            result.Add(component);
        }

        foreach (var node in nodes)
        {
            if (!indices.ContainsKey(node))
                Visit(node);
        }

        return result;
    }
}
