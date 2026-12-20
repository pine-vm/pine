using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;
using System.Text;

using Function = Pine.Core.DotNet.PineCSharpCompiler.Function;
using Kind = Pine.Core.DotNet.PineCSharpLocalPlan.Kind;
using LocalType = Pine.Core.DotNet.PineCSharpLocalType;

namespace Pine.Core.DotNet;

internal sealed partial class PineCSharpEmitter
{
    private IReadOnlyDictionary<string, LocalType> _localTypes = new Dictionary<string, LocalType>();

    private IReadOnlyDictionary<string, LocalType> PlanLocals(IReadOnlyList<Function> group)
    {
        var plan = new PineCSharpLocalPlan();
        var stack = new List<PineVirtualValueId>();

        foreach (var function in group)
        {
            string V(PineVirtualValueId id) => Value(function, id);
            string L(int index) => Local(function, index);

            for (var index = 0; index < function.Prepared.Parameters.ParamsPaths.Count; index++)
                plan.Seed(L(index), Kind.Pine);

            foreach (var block in _plans[function].Blocks)
            {
                stack.Clear();
                stack.EnsureCapacity(block.Parameters.Length);

                foreach (var parameter in block.Parameters)
                    stack.Add(parameter);

                foreach (var operation in block.Operations)
                {
                    var instruction = operation.Instruction;

                    switch (instruction.Kind)
                    {
                        case StackInstructionKind.Local_Get:
                            for (var index = 0; index < operation.Results.Length; index++)
                                plan.Copy(V(operation.Results[index]), L(instruction.LocalIndices[index]));

                            break;

                        case StackInstructionKind.Local_Set:
                            for (var index = 0; index < instruction.LocalIndices.Length; index++)
                                plan.Copy(L(instruction.LocalIndices[index]), V(stack[stack.Count - index - 1]));

                            break;

                        case StackInstructionKind.Local_Set_Literal:
                            plan.Seed(
                                L(instruction.SingleLocalIndex),
                                PineCSharpLocalPlan.LiteralKind(instruction.Literal!.Evaluate()));

                            break;

                        case StackInstructionKind.Local_Int_Add_Const:
                            foreach (var index in instruction.LocalIndices)
                                plan.Seed(L(index), Kind.Integer | Kind.Empty);

                            break;

                        case StackInstructionKind.Local_Get_Skip_Head_Const:
                            foreach (var index in instruction.LocalIndices)
                                plan.ObservePine(L(index));

                            goto default;

                        default:
                            foreach (var result in operation.Results)
                                plan.Seed(V(result), ResultKind(instruction));

                            break;
                    }

                    for (var index = 0; index < operation.Inputs.Length; index++)
                    {
                        if (NeedsPineInput(instruction.Kind, index))
                            plan.ObservePine(V(operation.Inputs[index]));
                    }

                    stack.RemoveRange(stack.Count - operation.Inputs.Length, operation.Inputs.Length);

                    foreach (var result in operation.Results)
                        stack.Add(result);
                }

                if (_tailCalls[function].Contains(block.Id))
                {
                    var callee = function.Calls[block.Id];

                    StackInstruction instruction;
                    ReadOnlySpan<PineVirtualValueId> inputs;

                    switch (block.Terminator)
                    {
                        case PineControlFlowTerminator.Invoke invoke:
                            instruction = invoke.Instruction;
                            inputs = invoke.Inputs.AsSpan();
                            break;

                        case PineControlFlowTerminator.TailInvoke tail:
                            instruction = tail.InvokeInstruction;
                            var popCount = StackInstruction.GetArity(instruction).InputCount;
                            inputs = CollectionsMarshal.AsSpan(stack)[^popCount..];
                            break;

                        default:
                            throw new InvalidOperationException("Expected a tail call.");
                    }

                    if (_groupIndex[function] == _groupIndex[callee] &&
                        instruction.Kind != StackInstructionKind.Eval_Const)
                    {
                        for (var index = 0; index < inputs.Length; index++)
                            plan.Copy(Local(callee, index), V(inputs[index]));
                    }
                    else
                    {
                        foreach (var input in inputs)
                            plan.ObservePine(V(input));
                    }

                    continue;
                }

                if (block.Terminator is PineControlFlowTerminator.Invoke call)
                {
                    foreach (var input in call.Inputs)
                        plan.ObservePine(V(input));

                    var resultCount = StackInstruction.GetArity(call.Instruction).OutputCount;

                    for (var index = call.Arguments.Length - resultCount; index < call.Arguments.Length; index++)
                        plan.Seed(V(call.Arguments[index]), Kind.Pine);
                }

                if (block.Terminator is PineControlFlowTerminator.ValueMap map)
                {
                    plan.ObservePine(V(map.Input));
                    plan.Seed(V(map.Result), Kind.Pine);
                }

                foreach (var (target, arguments) in PineControlFlowGraph.Successors(block.Terminator))
                {
                    var parameters = function.Graph.Blocks[target.Value].Parameters;
                    var count = Math.Min(parameters.Length, arguments.Length);

                    for (var index = 0; index < count; index++)
                        plan.Copy(V(parameters[index]), V(arguments[index]));
                }
            }
        }

        return plan.Finish();
    }

    private static Kind ResultKind(StackInstruction instruction) =>
        instruction.Kind switch
        {
            StackInstructionKind.Push_Literal => PineCSharpLocalPlan.LiteralKind(instruction.Literal!.Evaluate()),
            StackInstructionKind.Length => Kind.Integer,

            StackInstructionKind.Int_Add_Binary or StackInstructionKind.Int_Add_Const or
            StackInstructionKind.Int_Mul_Binary or StackInstructionKind.Int_Mul_Const or
            StackInstructionKind.Int_Mul_Const_Add_Binary =>
            Kind.Integer | Kind.Empty,

            StackInstructionKind.Int_Less_Than_Binary or StackInstructionKind.Int_Less_Than_Or_Equal_Binary or
            StackInstructionKind.Int_Less_Than_Const or StackInstructionKind.Int_Less_Than_Or_Equal_Const or
            StackInstructionKind.Int_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_In_Range_Const or StackInstructionKind.Int_Unsigned_In_Range_Const =>
            Kind.Boolean | Kind.Empty,

            StackInstructionKind.Length_Equal_Const or StackInstructionKind.Equal_Binary or
            StackInstructionKind.Not_Equal_Binary or StackInstructionKind.Equal_Binary_Const or StackInstructionKind.Equal_Any_Const or
            StackInstructionKind.Not_Equal_Binary_Const or StackInstructionKind.Is_List_Value or
            StackInstructionKind.Is_Blob_Value or StackInstructionKind.Logical_And_Binary or
            StackInstructionKind.Slice_Skip_Var_Equal_Const or StackInstructionKind.Slice_Skip_Var_Equal_Any_Const =>
            Kind.Boolean,

            _ =>
            Kind.Pine
        };

    private static bool NeedsPineInput(StackInstructionKind kind, int index) =>
        kind switch
        {
            StackInstructionKind.Local_Set or StackInstructionKind.Pop or
            StackInstructionKind.Int_Add_Binary or StackInstructionKind.Int_Add_Const or
            StackInstructionKind.Int_Mul_Binary or StackInstructionKind.Int_Mul_Const or
            StackInstructionKind.Int_Mul_Const_Add_Binary or StackInstructionKind.Int_Less_Than_Binary or
            StackInstructionKind.Int_Less_Than_Or_Equal_Binary or StackInstructionKind.Int_Less_Than_Const or
            StackInstructionKind.Int_Less_Than_Or_Equal_Const or StackInstructionKind.Int_Greater_Than_Or_Equal_Const or
            StackInstructionKind.Int_In_Range_Const or
            StackInstructionKind.Equal_Binary or StackInstructionKind.Not_Equal_Binary or
            StackInstructionKind.Equal_Binary_Const or StackInstructionKind.Not_Equal_Binary_Const or
            StackInstructionKind.Logical_And_Binary or StackInstructionKind.Negate =>
            false,

            StackInstructionKind.Skip_Binary or StackInstructionKind.Take_Binary or StackInstructionKind.Skip_Head_Binary or
            StackInstructionKind.Slice_Skip_Var_Take_Const or StackInstructionKind.Slice_Skip_Var_Take_Var or
            StackInstructionKind.Slice_Skip_Var_Equal_Const or StackInstructionKind.Slice_Skip_Var_Equal_Any_Const or
            StackInstructionKind.Bit_Shift_Left_Binary or
            StackInstructionKind.Bit_Shift_Right_Binary =>
            index == 0,

            _ =>
            true
        };

    private LocalType Storage(string variable) =>
        _localTypes.TryGetValue(variable, out var type) || _scratchTypes.TryGetValue(variable, out type)
        ?
        type
        :
        _boundLiteralTypes.GetValueOrDefault(variable);

    private string TypeOf(string variable) => TypeName(Storage(variable));

    private static string TypeName(LocalType type) =>
        type switch
        {
            LocalType.Pine => "PineValueInProcess",
            LocalType.Integer => "BigInteger",
            LocalType.OptionalInteger => "BigInteger?",
            LocalType.Boolean => "bool",
            LocalType.OptionalBoolean => "bool?",
            LocalType.IntegerWithOriginal => "(PineValueInProcess? Original, BigInteger? Number)",

            _ =>
            throw new ArgumentOutOfRangeException(nameof(type))
        };

    private string Empty(string variable) =>
        Storage(variable) == LocalType.Pine ? "PineValueInProcess.EmptyList" : "default";

    // Keep an optional computation's guard separate until we know the required representation.
    private readonly record struct TypedValue(string Code, LocalType Type, string? PresenceCondition = null)
    {
        public string Render() =>
            PresenceCondition is { } condition
            ?
            ConditionalValue(condition, "(" + TypeName(Type) + ")(" + Code + ")", "null")
            :
            Code;
    }

    private static string ConditionalValue(string condition, string present, string absent) =>
        "(" + condition + " ? " + present + " : " + absent + ")";

    private string Pine(string variable) => AsPine(new(variable, Storage(variable)));

    private static string AsPine(TypedValue value)
    {
        string Construct(string factory, string argument) => "PineValueInProcess." + factory + "(" + argument + ")";

        string Optional(string factory, TypedValue scalar) =>
            scalar.PresenceCondition is { } condition
            ?
            ConditionalValue(condition, Construct(factory, scalar.Code), "PineValueInProcess.EmptyList")
            :
            Construct(factory + "OrEmpty", scalar.Code);

        var code = value.Code;

        return value.Type switch
        {
            LocalType.Pine => code,
            LocalType.Integer => Construct("CreateInteger", code),
            LocalType.OptionalInteger => Optional("CreateInteger", value),
            LocalType.Boolean => Construct("CreateBool", code),
            LocalType.OptionalBoolean => Optional("CreateBool", value),

            LocalType.IntegerWithOriginal =>
            "(" + code + ".Original ?? " + Optional("CreateInteger", new(code + ".Number", LocalType.OptionalInteger)) +
            ")",

            _ =>
            throw new ArgumentOutOfRangeException(nameof(value))
        };
    }

    private string Numeric(string variable) => AsNumber(variable, Storage(variable));

    private static string AsNumber(string code, LocalType type) =>
        type switch
        {
            LocalType.Pine => "(" + code + ").AsInteger()",
            LocalType.Integer or LocalType.OptionalInteger => code,
            LocalType.IntegerWithOriginal => "(" + code + ".Original?.AsInteger() ?? " + code + ".Number)",
            LocalType.Boolean or LocalType.OptionalBoolean => "(BigInteger?)null",

            _ =>
            throw new ArgumentOutOfRangeException(nameof(type))
        };

    private string ConvertValue(string destination, string code, LocalType type) =>
        ConvertValue(Storage(destination), code, type);

    private static string ConvertValue(LocalType destination, string code, LocalType type) =>
        ConvertValue(destination, new TypedValue(code, type));

    private static string ConvertValue(LocalType destination, TypedValue value)
    {
        if (destination is LocalType.Pine)
            return AsPine(value);

        var type = value.Type;
        var code = value.Render();

        if (destination == type)
            return code;

        return destination switch
        {
            LocalType.IntegerWithOriginal when type is LocalType.Integer or LocalType.OptionalInteger =>
            "(null, " + code + ")",

            LocalType.IntegerWithOriginal => "(" + AsPine(value) + ", null)",
            LocalType.OptionalInteger => AsNumber(code, type),
            LocalType.OptionalBoolean when type is LocalType.Boolean => code,
            LocalType.OptionalBoolean when code == "PineValueInProcess.EmptyList" => "null",

            LocalType.OptionalBoolean when type is LocalType.Pine =>
            "(" + code + ".IsBlob() ? (bool?)PineValueInProcess.AreEqual(" + code +
            ", PineValueInProcess.KernelTrueValue) : null)",

            _ =>
            throw new InvalidOperationException("Cannot copy " + type + " to " + destination + ": " + code)
        };
    }

    private void WriteLiteral(StringBuilder text, string destination, PineValue literal, bool declare = false)
    {
        var kind = PineCSharpLocalPlan.LiteralKind(literal);
        var type = Storage(destination);

        if (type != LocalType.Pine && kind is Kind.Integer)
        {
            var integer = IntegerEncoding.ParseSignedIntegerStrict(literal).IsOkOrNullable()!.Value;
            WriteValue(text, destination, BigIntegerConstant(integer), LocalType.Integer, declare);
        }
        else if (type != LocalType.Pine && kind is Kind.Boolean)
        {
            WriteValue(
                text,
                destination,
                literal.Equals(PineKernelValues.TrueValue) ? "true" : "false",
                LocalType.Boolean,
                declare);
        }
        else
            WriteValue(text, destination, Literal(literal), declare: declare);

        _constantValues[destination] = literal;
    }

    private string Truth(string variable) =>
        Storage(variable) switch
        {
            LocalType.Boolean => variable,
            LocalType.OptionalBoolean => variable + " == true",

            _ =>
            Equal(variable, PineKernelValues.TrueValue)
        };

    private TypedValue? IntegerComparison(
        StackInstruction instruction, string[] inputs, string result, bool? matchFalse = null)
    {
        var (op, complement) =
            instruction.Kind switch
            {
                StackInstructionKind.Int_Less_Than_Binary or StackInstructionKind.Int_Less_Than_Const => ("<", ">="),

                StackInstructionKind.Int_Less_Than_Or_Equal_Binary or StackInstructionKind.Int_Less_Than_Or_Equal_Const =>
                ("<=", ">"),

                StackInstructionKind.Int_Greater_Than_Or_Equal_Const => (">=", "<"),

                _ =>
                (null, null)
            };

        if (op is null)
            return null;

        var left = (inputs[0], Storage(inputs[0]));

        var right =
            instruction.IntegerLiteral is { } literal
            ?
            (BigIntegerConstant(literal), LocalType.Integer)
            :
            (inputs[1], Storage(inputs[1]));

        return
            IntegerOperation(
                matchFalse is true ? complement! : op,
                left,
                right,
                result,
                comparison: true,
                branch: matchFalse is not null);
    }

    private TypedValue IntegerRangeComparison(
        (string Code, LocalType Type) input,
        StackInstruction.InclusiveIntegerBounds range,
        string suffix,
        bool unsigned)
    {
        var (inputCode, type) = input;
        var knownInteger = !unsigned && type == LocalType.Integer;
        var name = knownInteger ? inputCode : "integer_" + suffix;

        var test =
            BigIntegerConstant(range.Lower) + " <= " + name + " && " + name + " <= " + BigIntegerConstant(range.Upper);

        return
            knownInteger
            ?
            new(test, LocalType.Boolean)
            :
            new(
                test,
                LocalType.OptionalBoolean,
                (unsigned
                ?
                "Kernel.UnsignedIntegerFromValueRelaxed(" + Pine(inputCode) + ".Evaluate())"
                :
                AsNumber(inputCode, type))
                + " is { } " + name);
    }

    private static TypedValue IntegerOperation(
        string operation,
        (string Code, LocalType Type) left,
        (string Code, LocalType Type) right,
        string suffix,
        bool comparison = false,
        string? multiplier = null,
        bool branch = false)
    {
        var a = AsNumber(left.Code, left.Type);
        var b = AsNumber(right.Code, right.Type);

        string Apply(string first, string second) =>
            first + " " + operation + " " + (multiplier is null ? second : "(" + multiplier + " * " + second + ")");

        if (left.Type == LocalType.Integer && right.Type == LocalType.Integer)
            return new(Apply(a, b), comparison ? LocalType.Boolean : LocalType.Integer);

        // Lift arithmetic and branch tests when the right operand is already a scalar.
        // A lifted relational test is false on null, including when matching kernel False
        // via the complementary operator. Otherwise decode the right only after the left succeeds.
        if ((!comparison || branch) && right.Type is LocalType.Integer or LocalType.OptionalInteger)
            return new(Apply(a, b), comparison ? LocalType.Boolean : LocalType.OptionalInteger);

        var lhs = "left_" + suffix;
        var rhs = "right_" + suffix;
        var checks = new List<string>();

        if (left.Type != LocalType.Integer)
            checks.Add(a + " is { } " + lhs);

        else
            lhs = a;

        if (right.Type != LocalType.Integer)
            checks.Add(b + " is { } " + rhs);

        else
            rhs = b;

        var guard = string.Join(" && ", checks);
        var present = Apply(lhs, rhs);

        return
            branch
            ?
            new(guard + " && " + present, LocalType.Boolean)
            :
            new(present, comparison ? LocalType.OptionalBoolean : LocalType.OptionalInteger, guard);
    }
}
