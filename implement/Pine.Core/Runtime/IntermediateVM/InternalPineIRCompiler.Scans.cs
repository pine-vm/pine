using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.PineLanguage;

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
        if (SequenceScanExpressionTemplate.Recognize(encoded) is not { } whileMatching ||
            environment is
            not Expression.List { Items: [Expression.Literal self, var source, var offset, var stepValue, Expression.Literal keyList] } ||
            self.Value != encoded ||
            keyList.Value is not PineValue.ListValue keys ||
            !SequenceScanExpressionTemplate.ValidKeys(keys) ||
            TryParse_IndependentSignedIntegerRelaxed(stepValue, parseCache) is not { } step ||
            step <= 0 || int.MaxValue < step)
        {
            return null;
        }

        var instruction =
            whileMatching
            ?
            StackInstruction.Scan_Slice_While_Const(keys, (int)step)
            :
            StackInstruction.Scan_Slice_Until_Const(keys, (int)step);

        return
            prior.ContinueWithExpression(source, context, parseCache)
            .ContinueWithExpression(offset, context, parseCache)
            .AppendInstruction(instruction);
    }
}
