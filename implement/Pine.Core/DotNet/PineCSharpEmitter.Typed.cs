using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using System.Text;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;
using CursorValue = Pine.Core.DotNet.PineCSharpCursorPlan.Value;
using CursorDecision = Pine.Core.DotNet.PineCSharpCursorPlan.Decision;
using Kind = Pine.Core.DotNet.PineCSharpLocalPlan.Kind;
using LocalType = Pine.Core.DotNet.PineCSharpLocalType;

namespace Pine.Core.DotNet;

internal sealed partial class PineCSharpEmitter
{
    private Dictionary<(int Local, int Skip), string>? _projectionCaches;

    private void PrepareProjectionCaches(StringBuilder text, IReadOnlyList<Function> group)
    {
        _projectionCaches = null;

        if (group.Count != 1 || _tailCalls[group[0]].Count != 0)
            return;

        var function = group[0];
        var parameterCount = function.Prepared.Parameters.ParamsPaths.Count;
        HashSet<int>? written = null;
        Dictionary<(int Local, int Skip), bool>? repeated = null;
        List<(int Local, int Skip)>? inSourceOrder = null;

        foreach (var block in _plans[function].Blocks)
        {
            foreach (var operation in block.Operations)
            {
                var instruction = operation.Instruction;

                if (instruction.Kind is
                    StackInstructionKind.Local_Set or
                    StackInstructionKind.Local_Set_Literal or StackInstructionKind.Local_Int_Add_Const)
                {
                    foreach (var local in instruction.LocalIndices)
                    {
                        if (local < parameterCount)
                            (written ??= []).Add(local);
                    }
                }
                else if (instruction.Kind == StackInstructionKind.Local_Get_Skip_Head_Const)
                {
                    foreach (var local in instruction.LocalIndices)
                    {
                        if (local >= parameterCount)
                            continue;

                        var projection = (local, instruction.SkipCount!.Value);
                        repeated ??= [];

                        if (repeated.TryAdd(projection, false))
                            (inSourceOrder ??= []).Add(projection);

                        else
                            repeated[projection] = true;
                    }
                }
            }
        }

        if (repeated is null || inSourceOrder is null)
            return;

        foreach (var projection in inSourceOrder)
        {
            if (!repeated[projection] || written?.Contains(projection.Local) == true)
                continue;

            var caches = _projectionCaches ??= [];
            var name = "projection_" + caches.Count;
            caches.Add(projection, name);
            text.AppendLine("PineValueInProcess? " + name + " = null;");
        }
    }

    private string LocalProjection(Function function, int index, int skip)
    {
        var projection = Pine(Local(function, index)) + ".GetElementAt(" + skip + ")";

        return
            _projectionCaches?.TryGetValue((index, skip), out var cache) == true
            ?
            "(" + cache + " ??= " + projection + ")"
            :
            projection;
    }

    private string LengthEqual(string source, BigInteger length) =>
        length >= 0 && length <= int.MaxValue
        ?
        Pine(source) + ".LengthEqual(" + length.ToString(System.Globalization.CultureInfo.InvariantCulture) + ")"
        :
        "false";

    private (PineControlFlowOperation Operation, string Code)? BranchCondition(Function function, PineBasicBlock block)
    {
        if (block.Operations.LastOrDefault() is not { Results.Length: 1 } operation ||
            block.Terminator is not PineControlFlowTerminator.ConditionalJump branch ||
            branch.BranchArguments.Contains(operation.Results[0]) ||
            branch.FallThroughArguments.Contains(operation.Results[0]))
        {
            return null;
        }

        var matchFalse = branch.Literal.Equals(PineKernelValues.FalseValue);

        if (!matchFalse && !branch.Literal.Equals(PineKernelValues.TrueValue))
            return null;

        var inputs = ValueNames(function, operation.Inputs.AsSpan());

        if (operation.Instruction.Kind == StackInstructionKind.Length_Equal_Const)
        {
            return
                (operation,
                (matchFalse ? "!" : "") +
                LengthEqual(inputs[0], operation.Instruction.IntegerLiteral!.Value));
        }

        var comparison =
            IntegerComparison(
                operation.Instruction,
                inputs,
                OperationSuffix(function, block.Id, block.Operations.Length - 1),
                matchFalse);

        return comparison is { } predicate ? (operation, predicate.Render()) : null;
    }

    private string BinaryEquality(string left, string right, bool negated)
    {
        if (ConstantValue(right) is { } rightLiteral)
            return Equal(left, rightLiteral, negated);

        if (ConstantValue(left) is { } leftLiteral)
            return Equal(right, leftLiteral, negated);

        if ((Storage(left), Storage(right)) is
            (LocalType.Integer or LocalType.OptionalInteger, LocalType.Integer or LocalType.OptionalInteger) or
            (LocalType.Boolean or LocalType.OptionalBoolean, LocalType.Boolean or LocalType.OptionalBoolean))
        {
            return left + (negated ? " != " : " == ") + right;
        }

        var fallback = "PineValueInProcess.AreEqual(" + Pine(left) + ", " + Pine(right) + ")";
        return negated ? "!(" + fallback + ")" : fallback;
    }

    private readonly record struct MatchGroup(
        int End, (bool Blob, int Length) Shape, PineCSharpConstantMatch.Plan? InlinePlan);

    private MatchGroup GroupAt<TTarget>(
        ReadOnlySpan<(PineValue Literal, TTarget Target)> cases, int position)
    {
        var shape = PineCSharpConstantMatch.Shape(cases[position].Literal);
        var end = position + 1;

        while (end < cases.Length && PineCSharpConstantMatch.Shape(cases[end].Literal) == shape)
            end++;

        return
            new(
                end,
                shape,
                PineCSharpConstantMatch.TryPlan(
                    cases[position..end],
                    shape,
                    _options.MaximumInlineMatchDifferingPositions));
    }

    private List<MatchGroup>? PlanInlineGroups(ReadOnlySpan<(PineValue Literal, PineBlockId Target)> cases)
    {
        if (cases.IsEmpty)
            return null;

        var groups = new List<MatchGroup>();

        for (var position = 0; position < cases.Length;)
        {
            var group = GroupAt(cases, position);

            if (group.InlinePlan is null)
                return null;

            groups.Add(group);
            position = group.End;
        }

        return groups;
    }

    private void EmitCursor(StringBuilder text, Function function, PineCSharpCursorPlan cursor)
    {
        var offsetParameter = cursor.OffsetParameter;
        var count = function.Prepared.Parameters.ParamsPaths.Count;
        var source = Project("argument_" + cursor.SourceParameter, cursor.SourcePath);
        Cancellation(text);
        text.AppendLine("PineValueInProcess source = " + source + ";");
        text.AppendLine("BigInteger? initialOffset = argument_" + offsetParameter + ".AsInteger();");
        text.AppendLine("if (initialOffset is not { } offset) {");
        EmitMiss();
        text.AppendLine("}");
        text.AppendLine("BigInteger initialByteOffset = offset * " + Integer(cursor.Multiplier) + ";");
        text.AppendLine("int firstByteOffset = initialByteOffset < 0 ? 0 : (int)initialByteOffset;");
        text.AppendLine("if (source.EvaluateIfBlob() is not { } sourceBlob) {");
        EmitMiss();
        text.AppendLine("}");
        text.AppendLine("if (sourceBlob.Bytes.Length - firstByteOffset < " + cursor.MinimumLength + ") {");
        EmitMiss();
        text.AppendLine("}");
        text.AppendLine("BlobMemory sourceBytes = sourceBlob.Bytes;");
        text.AppendLine("bool offsetChanged = false;");
        var stateParameters = new HashSet<int>();
        var plan = new PineCSharpLocalPlan();

        for (var index = 0; index < count; index++)
            plan.Seed("cursor_" + index, index == offsetParameter ? Kind.Pine | Kind.Integer : Kind.Pine);

        CollectParameters(cursor.Body);
        _localTypes = plan.Finish();

        for (var index = 0; index < count; index++)
        {
            if (index != offsetParameter && stateParameters.Contains(index))
            {
                var variable = "cursor_" + index;

                text.AppendLine(
                    TypeOf(variable) + " " + variable + " = " +
                    ConvertValue(variable, "argument_" + index, LocalType.Pine) + ";");
            }
        }

        text.AppendLine("while (true) {");
        Cancellation(text);
        text.AppendLine("BigInteger byteOffsetValue = offset * " + Integer(cursor.Multiplier) + ";");
        text.AppendLine("int byteOffset = byteOffsetValue < 0 ? 0 : (int)byteOffsetValue;");
        text.AppendLine("if (sourceBytes.Length - byteOffset < " + cursor.MinimumLength + ") {");
        EmitReturn(cursor.Miss.Values);
        text.AppendLine("}");
        var suffix = 0;
        EmitDecision(cursor.Body);
        text.AppendLine("}");

        void CollectValue(CursorValue value)
        {
            switch (value)
            {
                case CursorValue.Parameter parameter:
                    stateParameters.Add(parameter.Index);
                    break;

                case CursorValue.Projection projection:
                    CollectValue(projection.Source);
                    break;

                case CursorValue.Add add:
                    CollectValue(add.Operand);
                    break;

                case CursorValue.Constant:
                    break;

                default:
                    throw new NotImplementedException("CollectValue does not handle: " + value.GetType().Name);
            }
        }

        void CollectParameters(CursorDecision decision)
        {
            switch (decision)
            {
                case CursorDecision.Return returned:
                    foreach (var value in returned.Values)
                        CollectValue(value);

                    break;

                case CursorDecision.Continue next:
                    for (var index = 0; index < next.Arguments.Length; index++)
                    {
                        if (next.Arguments[index] != new CursorValue.Parameter(index))
                        {
                            stateParameters.Add(index);
                            CollectValue(next.Arguments[index]);

                            var target = "cursor_" + index;

                            switch (next.Arguments[index])
                            {
                                case CursorValue.Parameter parameter:
                                    plan.Copy(target, "cursor_" + parameter.Index);
                                    break;

                                case CursorValue.Add:
                                    plan.Seed(target, Kind.Integer | Kind.Empty);
                                    break;

                                case CursorValue.Constant constant:
                                    plan.Seed(target, PineCSharpLocalPlan.LiteralKind(constant.Literal));
                                    break;

                                case CursorValue.Projection:
                                    plan.Seed(target, Kind.Pine);
                                    break;

                                default:
                                    throw new NotImplementedException(
                                        "CollectParameters does not handle: " + next.Arguments[index].GetType().Name);
                            }
                        }
                    }

                    break;

                case CursorDecision.Match match:
                    foreach (var next in match.Cases.Select(item => item.Next).Distinct())
                        CollectParameters(next);

                    CollectParameters(match.Otherwise);
                    break;

                default:
                    throw new NotImplementedException("CollectParameters does not handle: " + decision.GetType().Name);
            }
        }

        void EmitMiss() =>
            text.AppendLine(
                "return " +
                Tuple(
                    cursor.Miss.Values.Select(
                        value => value switch
                        {
                            CursorValue.Parameter parameter => "argument_" + parameter.Index,
                            CursorValue.Constant constant => Literal(constant.Literal),

                            CursorValue.Projection or CursorValue.Add =>
                            throw new InvalidOperationException("Cursor miss is not an original value."),

                            _ =>
                            throw new NotImplementedException("EmitMiss does not handle: " + value.GetType().Name)
                        })) + ";");

        string Number(CursorValue value) =>
            value switch
            {
                CursorValue.Parameter parameter when parameter.Index == offsetParameter => "offset",

                CursorValue.Add add =>
                "(" + Number(add.Operand) +
                (add.Amount.Sign < 0 ? " - " : " + ") + Integer(BigInteger.Abs(add.Amount)) + ")",

                CursorValue.Parameter or CursorValue.Constant or CursorValue.Projection =>
                throw new InvalidOperationException("Cursor offset is not a numeric induction expression."),

                _ =>
                throw new NotImplementedException("Number does not handle: " + value.GetType().Name)
            };

        (string Code, LocalType Type) Scalar(CursorValue value) =>
            value switch
            {
                CursorValue.Parameter parameter when parameter.Index == offsetParameter =>
                ("offset", LocalType.Integer),

                CursorValue.Parameter parameter => ("cursor_" + parameter.Index, Storage("cursor_" + parameter.Index)),

                CursorValue.Constant constant when Encodings.IntegerEncoding.ParseSignedIntegerStrict(constant.Literal).IsOkOrNullable() is { } integer =>
                (BigIntegerConstant(integer), LocalType.Integer),

                CursorValue.Constant constant => (Literal(constant.Literal), LocalType.Pine),

                CursorValue.Add add =>
                (AddScalar(add), LocalType.OptionalInteger),

                CursorValue.Projection projection =>
                (PineResult(projection.Source) + ".GetElementAt(" + projection.Index + ")", LocalType.Pine),

                _ =>
                throw new NotImplementedException("Scalar does not handle: " + value.GetType().Name)
            };

        string AddScalar(CursorValue.Add add)
        {
            var operand = Scalar(add.Operand);
            return "(" + AsNumber(operand.Code, operand.Type) + " + " + BigIntegerConstant(add.Amount) + ")";
        }

        string PineResult(CursorValue value)
        {
            if (value is CursorValue.Parameter parameter && parameter.Index == offsetParameter)
                return "(offsetChanged ? PineValueInProcess.CreateInteger(offset) : argument_" + offsetParameter + ")";

            if (value is CursorValue.Constant constant)
                return Literal(constant.Literal);

            var scalar = Scalar(value);
            return AsPine(new(scalar.Code, scalar.Type));
        }

        string CursorAssignment(string target, CursorValue value)
        {
            if (Storage(target) == LocalType.Pine)
                return PineResult(value);

            if (value is CursorValue.Parameter parameter && parameter.Index == offsetParameter)
                return "(offsetChanged ? null : argument_" + offsetParameter + ", offset)";

            var scalar = Scalar(value);
            return ConvertValue(target, scalar.Code, scalar.Type);
        }

        string? ReadCursorLocal(CursorValue value) =>
            value switch
            {
                CursorValue.Parameter parameter =>
                parameter.Index == offsetParameter ? "offset" : "cursor_" + parameter.Index,

                CursorValue.Projection projection => ReadCursorLocal(projection.Source),
                CursorValue.Add add => ReadCursorLocal(add.Operand),
                CursorValue.Constant => null,

                _ =>
                throw new NotImplementedException("ReadCursorLocal does not handle: " + value.GetType().Name)
            };

        void EmitReturn(IEnumerable<CursorValue> values) =>
            text.AppendLine("return " + Tuple(values.Select(PineResult)) + ";");

        void EmitDecision(CursorDecision decision)
        {
            switch (decision)
            {
                case CursorDecision.Return returned:
                    EmitReturn(returned.Values);
                    break;

                case CursorDecision.Continue next:
                    List<Assignment>? assignments = null;

                    for (var index = 0; index < count; index++)
                    {
                        var argument = next.Arguments[index];

                        if (argument is CursorValue.Parameter parameter && parameter.Index == index)
                            continue;

                        var target = index == offsetParameter ? "offset" : "cursor_" + index;

                        (assignments ??= new(count)).Add(
                            new(
                                target,
                                index == offsetParameter ? Number(argument) : CursorAssignment(target, argument),
                                ReadCursorLocal(argument),
                                CaptureType: index == offsetParameter ? LocalType.Integer : null));
                    }

                    EmitAssignments(text, assignments, updateFacts: false);

                    if (next.Arguments[offsetParameter] != new CursorValue.Parameter(offsetParameter))
                        text.AppendLine("offsetChanged = true;");

                    text.AppendLine("continue;");
                    break;

                case CursorDecision.Match match:
                    var position = 0;

                    while (position < match.Cases.Length)
                    {
                        var length = PineCSharpConstantMatch.Shape(match.Cases[position].Literal).Length;
                        var end = position + 1;

                        while (end < match.Cases.Length &&
                            PineCSharpConstantMatch.Shape(match.Cases[end].Literal).Length == length)
                        {
                            ++end;
                        }

                        var directMiss =
                            position == 0 && end == match.Cases.Length &&
                            match.Otherwise is CursorDecision.Return;

                        if (directMiss)
                        {
                            if (length != cursor.MinimumLength)
                            {
                                text.AppendLine("if (sourceBytes.Length - byteOffset < " + length + ") {");
                                EmitDecision(match.Otherwise);
                                text.AppendLine("}");
                            }
                        }
                        else
                            text.AppendLine("if (sourceBytes.Length - byteOffset >= " + length + ") {");

                        var group = match.Cases.AsSpan()[position..end];

                        var plan =
                            PineCSharpConstantMatch.TryPlan<PineCSharpCursorPlan.Decision>(
                                group,
                                (true, length),
                                _options.MaximumInlineMatchDifferingPositions)
                            ?? throw new InvalidOperationException("Cursor match exceeds the inline budget.");

                        PineCSharpConstantMatch.Emit<PineCSharpCursorPlan.Decision>(
                            text,
                            group,
                            plan,
                            "sourceBytes",
                            "byteOffset",
                            "cursor_" + suffix++,
                            MaterializedLiteral,
                            EmitDecision,
                            directMiss ? () => EmitDecision(match.Otherwise) : null);

                        if (!directMiss)
                            text.AppendLine("}");

                        if (directMiss)
                            return;

                        position = end;
                    }

                    EmitDecision(match.Otherwise);
                    break;

                default:
                    throw new NotImplementedException("EmitDecision does not handle: " + decision.GetType().Name);
            }
        }
    }

    private void EmitExactSliceSwitch(
        StringBuilder text,
        Function function,
        PineBlockId block,
        PineControlFlowTerminator.Switch choice,
        PineControlFlowOperation slice)
    {
        var source = Pine(Value(function, slice.Inputs[0]));
        var skip = Numeric(Value(function, slice.Inputs[1]));

        text.AppendLine(
            "switch (PineValueInProcess.GetShortSliceSwitchKey(" + source + ", " + skip + ", " +
            slice.Instruction.TakeCount + "))");

        text.AppendLine("{");

        foreach (var group in choice.Cases.GroupBy(item => item.Target))
        {
            foreach (var item in group)
            {
                if (item.Literal is PineValue.BlobValue blob)
                {
                    var word = Internal.PineValueInProcess.PackShortBlob(blob.Bytes.Span);

                    text.AppendLine(
                        "case (true, " + blob.Bytes.Length + ", " +
                        word.ToString(System.Globalization.CultureInfo.InvariantCulture) + "u):");
                }
                else
                    text.AppendLine("case (false, 0, 0u):");
            }

            Edge(text, function, block, group.Key, choice.Arguments.AsSpan(), switchSection: true);
        }

        text.AppendLine("}");
    }

    private void EmitMatchCases<TTarget>(
        StringBuilder text,
        string source,
        ReadOnlySpan<(PineValue Literal, TTarget Target)> cases,
        Action<TTarget> matched,
        string? offset = null,
        IReadOnlyList<MatchGroup>? inlineGroups = null)
        where TTarget : notnull
    {
        var position = 0;
        var groupIndex = 0;

        while (position < cases.Length)
        {
            var (end, shape, plan) = inlineGroups is null ? GroupAt(cases, position) : inlineGroups[groupIndex++];
            var group = cases[position..end];

            if (plan is not { } inline)
            {
                foreach (var item in group)
                {
                    text.AppendLine(
                        "if (" +
                        (offset is null
                        ?
                        Equal(source, item.Literal)
                        :
                        Pine(source) + ".SliceSkipVarEqualConst(" + offset + ", " + MaterializedLiteral(item.Literal) +
                        ")") +
                        ") {");

                    matched(item.Target);
                    text.AppendLine("}");
                }

                position = end;
                continue;
            }

            var suffix = "match_" + _lookupIndex++;
            var localSource = "source_" + suffix;
            var memory = "memory_" + suffix;
            var items = localSource + (shape.Blob ? ".Bytes" : ".Items");

            text.AppendLine(
                "if (" + Pine(source) + (shape.Blob ? ".EvaluateIfBlob()" : ".EvaluateIfList()") +
                " is { } " + localSource + " && " + items + ".Length " +
                (offset is null ? "== " : "- " + offset + " >= ") + shape.Length + ") {");

            text.AppendLine((shape.Blob ? "BlobMemory " : "ListMemory ") + memory + " = " + items + ";");

            PineCSharpConstantMatch.Emit(
                text,
                group,
                inline,
                memory,
                offset ?? "0",
                suffix,
                MaterializedLiteral,
                matched);

            text.AppendLine("}");
            position = end;
        }
    }
}
