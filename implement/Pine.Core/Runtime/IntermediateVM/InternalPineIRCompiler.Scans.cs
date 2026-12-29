using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.PineLanguage;

using RecognizedCall = Pine.Core.Runtime.InternalExpression.RecognizedCall;
using Expression = Pine.Core.Runtime.InternalExpression.Expression;

namespace Pine.Core.Runtime.IntermediateVM;

internal partial class InternalPineIRCompiler
{
    private static NodeCompilationResult? TryCompileSequenceScanCall(
        PineValue encoded,
        Expression environment,
        CompilationContext context,
        NodeCompilationResult prior,
        PineVMParseCache parseCache)
    {
        if (RecognizedCall.TryRecognize(encoded, environment) is RecognizedCall.ScanSlice call)
        {
            return
                Compile(
                    call.Sequence,
                    call.Offset,
                    call.Step,
                    call.Keys,
                    call.Body == Expression.ScanSliceBody.While
                    ?
                    StackInstructionKind.Scan_Slice_While_Const
                    :
                    StackInstructionKind.Scan_Slice_Until_Const);
        }

        // Previously emitted scans normalize the start before testing the first window.
        if (SequenceScanExpressionTemplate.RecognizeLegacy(encoded) is { } whileMatching &&
            environment is
            Expression.List
            {
                ContainsMalformed: false,
                Items: [Expression.Literal self, var source, var offset, var stepValue, var keyList]
            } && self.Value == encoded)
        {
            return
                Compile(
                    source,
                    offset,
                    stepValue,
                    keyList,
                    whileMatching
                    ?
                    StackInstructionKind.Scan_Slice_While_Clamped_Const
                    :
                    StackInstructionKind.Scan_Slice_Until_Clamped_Const);
        }

        return null;

        NodeCompilationResult? Compile(
            Expression sequence, Expression start, Expression stride, Expression members, StackInstructionKind kind)
        {
            if (members is not Expression.Literal { Value: PineValue.ListValue keys } ||
                !SequenceScanExpressionTemplate.ValidKeys(keys) ||
                TryParse_IndependentSignedIntegerRelaxed(stride, parseCache) is not { } step ||
                step <= 0 || int.MaxValue < step)
            {
                return null;
            }

            var instruction =
                new StackInstruction(kind, Literal: Internal.PineValueInProcess.Create(keys), SkipCount: (int)step);

            return
                prior.ContinueWithExpression(sequence, context, parseCache)
                .ContinueWithExpression(start, context, parseCache)
                .AppendInstruction(instruction);
        }
    }
}
