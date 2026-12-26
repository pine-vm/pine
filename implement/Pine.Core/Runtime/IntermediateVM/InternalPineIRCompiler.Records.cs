using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.InternalExpression;
using System;

using Expression = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

internal partial class InternalPineIRCompiler
{
    private static readonly PineValue.ListValue s_recordMarkers =
        PineValue.List([ElmValue.ElmRecordTypeTagNameAsValue, ElmValue.ElmRecordTypeTagNameAsValue_2026]);

    private static readonly Lazy<(Expression Access, Expression Update)> s_recordHelpers =
        new(
            () =>
            (ExpressionConversion.FromCanonical(RecordRuntime.RecordAccessExpression),
            ExpressionConversion.FromCanonical(RecordRuntime.RecordUpdateExpression)));

    internal static bool IsRecordFieldHelper(Expression callee) =>
        callee == s_recordHelpers.Value.Access || callee == s_recordHelpers.Value.Update;

    private static NodeCompilationResult? TryCompileRecordFieldCall(
        PineValue code,
        Expression environment,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        var update = code == RecordRuntime.PineFunctionForRecordUpdateAsValue;

        if (!update && code != RecordRuntime.PineFunctionForRecordAccessAsValue ||
            environment is not Expression.List { Items.Length: 2 } arguments)
        {
            return null;
        }

        var record = arguments.Items[0];
        var fieldArgument = arguments.Items[1];
        Expression? replacement = null;

        if (update)
        {
            if (fieldArgument is not Expression.List { Items.Length: 1 } updates ||
                updates.Items[0] is not Expression.List { Items.Length: 2 } pair)
            {
                return null;
            }

            fieldArgument = pair.Items[0];
            replacement = pair.Items[1];
        }

        if (fieldArgument is not Expression.Literal { Value: PineValue.BlobValue fieldName })
            return null;

        var (bound, recordSlot) =
            CompileExpressionTransitiveAsLocal(record, context with { IsTailPosition = false }, prior, parseCache);

        bound = bound.AppendInstruction(StackInstruction.Pop);

        var replacementSlot = -1;

        if (replacement is not null)
        {
            (bound, replacementSlot) =
                CompileExpressionTransitiveAsLocal(
                    replacement,
                    context with { IsTailPosition = false },
                    bound,
                    parseCache);

            bound = bound.AppendInstruction(StackInstruction.Pop);
        }

        var empty = PineControlFlowFragment.Empty;
        var miss = empty.AppendOperations([StackInstruction.Push_Literal(PineValue.EmptyList)]);
        var keys = PineValue.List([PineValue.List([fieldName])]);

        var lookup =
            empty.AppendOperations(
                [
                StackInstruction.Local_Get(recordSlot),
                StackInstruction.Push_Literal(IntegerEncoding.EncodeSignedInteger(1)),
                StackInstruction.Scan_Slice_Until_Const(keys, step: 2),
                StackInstruction.Int_Add_Const(1)
                ]);

        if (update)
        {
            var indexSlot = bound.NextLocal(context.StackFrameParameters.ParamsPaths.Count);
            bound = bound with { ReservedLocals = indexSlot + 1 };

            var set =
                empty.AppendOperations(
                    [
                    StackInstruction.Local_Get(recordSlot),
                    StackInstruction.Local_Get(indexSlot),
                    StackInstruction.Local_Get(replacementSlot),
                    StackInstruction.List_Set_Index
                    ]);

            lookup =
                lookup.AppendOperations(
                    [
                    StackInstruction.Local_Set([indexSlot], popCount: 1),
                    StackInstruction.Local_Get(indexSlot),
                    StackInstruction.Local_Get(recordSlot),
                    StackInstruction.Length,
                    StackInstruction.Int_Less_Than_Binary
                    ])
                .Append(new PineControlFlowNode.Conditional(PineKernelValues.TrueValue, miss, set));

            // A tagged list with an incomplete field pair still has the old helper's behavior.
            var malformed =
                empty.AppendOperations(
                    [
                    StackInstruction.Local_Get(recordSlot),
                    StackInstruction.Push_Literal(fieldName),
                    StackInstruction.Local_Get(replacementSlot),
                    StackInstruction.Build_List(2),
                    StackInstruction.Build_List(1),
                    StackInstruction.Build_List(2),
                    StackInstruction.Eval_Const(code)
                    ]);

            var lowBit = PineValue.Blob([1]);

            lookup =
                empty.AppendOperations(
                    [
                    StackInstruction.Local_Get(recordSlot),
                    StackInstruction.Length,
                    StackInstruction.Bit_And_Const(lowBit)
                    ])
                .Append(new PineControlFlowNode.Conditional(lowBit, malformed, lookup));
        }
        else
        {
            lookup =
                empty.AppendOperations([StackInstruction.Local_Get(recordSlot)])
                .Append(lookup)
                .AppendOperations([StackInstruction.Skip_Head_Binary]);
        }

        return
            bound.AppendInstructions(
                [
                StackInstruction.Local_Get_Skip_Head_Const(recordSlot, 0),
                StackInstruction.Equal_Any_Const(s_recordMarkers)
                ])
            .AppendNode(new PineControlFlowNode.Conditional(PineKernelValues.TrueValue, miss, lookup));
    }
}
