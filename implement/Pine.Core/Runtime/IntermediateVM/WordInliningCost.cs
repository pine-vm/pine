using Pine.Core.CodeAnalysis;
using Pine.Core.PineLanguage;
using System;

using Builtin = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Expr = Pine.Core.Runtime.InternalExpression.Expression;
using ExpressionAnalysis = Pine.Core.Runtime.InternalExpression.ExpressionAnalysis;

namespace Pine.Core.Runtime.IntermediateVM;

// Expression substitution can move argument branches into the middle of a word chain.
// CFG inlining does not: it transfers the already computed arguments to the callee.
internal static class WordInliningCost
{
    internal static bool PreferCall(Expr callee, Expr environment, PineVMParseCache parseCache)
    {
        if (callee.BuiltinCount < 3 || environment is not Expr.List { Items.Length: >= 2 and <= 32 } arguments)
            return false;

        var result = callee;

        // A statically invoked result conversion still evaluates its word input eagerly.
        if (result is Expr.Eval { Encoded: Expr.Literal } conversion)
            result = conversion.Environment;

        var width = 0;
        var operations = 0;
        uint seenArguments = 0;
        var cuts = 0;
        var remaining = 48;

        if (!Visit(result, depth: 0) || operations is 0 || cuts is 0)
            return false;

        // In units of a simple dispatch, charge two for an allocation. A split can
        // spill and reload a word as a blob and force a later operation onto blobs.
        // Compare that with entry/return, argument transfers, and frame storage.
        const int allocation = 2;
        const int spillAndReload = 2 + allocation;
        const int lostWordOperation = 1 + 2 * allocation;
        var callCost = 2 + arguments.Items.Length + 2 * allocation;
        var inlineCost = cuts * spillAndReload + Math.Min(cuts, operations) * lostWordOperation;
        return inlineCost > callCost;

        bool Visit(Expr expression, int depth)
        {
            if (--remaining < 0 || depth >= 12)
                return false;

            if (expression is Expr.Literal { Value: PineValue.BlobValue literal })
                return RequireWidth(literal.Bytes.Length);

            if (Expr.TryGetBuiltinApplication(expression) is not { } application)
                return false;

            var (operation, operands) = application;

            if (operation is Builtin.BitNot)
            {
                if (!Visit(operands.ToExpression(), depth + 1))
                    return false;

                ++operations;
                return true;
            }

            if (operands is not { IsList: true, Length: 2 })
                return false;

            if (operation is Builtin.BitOr &&
                ((IsZeroMask(operands[1], out var size) && IsNormalized(operands[0], size, out var input)) ||
                (IsZeroMask(operands[0], out size) && IsNormalized(operands[1], size, out input))))
            {
                if (!RequireWidth(size) ||
                    ExpressionAnalysis.TryParseExprAsPathInEnv(input) is not [var index] ||
                    (uint)index >= (uint)arguments.Items.Length)
                {
                    return false;
                }

                var bit = 1u << index;

                if (seenArguments != 0 && (seenArguments & bit) == 0 &&
                    MayIntroduceBranches(arguments.Items[index], parseCache))
                {
                    ++cuts;
                }

                seenArguments |= bit;
                return true;
            }

            if (operation is Builtin.BitShiftLeft or Builtin.BitShiftRight)
            {
                // Sequential lowering evaluates the shifted value before the count.
                if (!Visit(operands[1], depth + 1))
                    return false;

                if (operands[0] is Expr.Literal shift)
                {
                    if (BuiltinFunction.SignedIntegerFromValueRelaxed(shift.Value) is not { } count ||
                        count < 0 || count > int.MaxValue)
                    {
                        return false;
                    }
                }
                else if (!TryUnsignedIntegerInput(operands[0], out var count) ||
                    Expr.TryGetBuiltinInput(count, Builtin.BitAnd) is not { IsList: true, Length: 2 } mask ||
                    (!IsShiftCountMask(mask[0], width * 8) && !IsShiftCountMask(mask[1], width * 8)) ||
                    !Visit(count, depth + 1))
                {
                    return false;
                }

                ++operations;
                return true;
            }

            if (operation is not (Builtin.BitAnd or Builtin.BitOr or Builtin.BitXor) ||
                !Visit(operands[0], depth + 1) || !Visit(operands[1], depth + 1))
            {
                return false;
            }

            ++operations;
            return true;
        }

        bool RequireWidth(int bytes)
        {
            if (bytes is not (2 or 4 or 8) || (width != 0 && width != bytes))
                return false;

            width = bytes;
            return true;
        }
    }

    private static bool MayIntroduceBranches(Expr argument, PineVMParseCache parseCache) =>
        argument.ConditionCount > 0 ||
        (argument is Expr.Eval { Encoded: Expr.Literal encoded } &&
        parseCache.ParseInternalExpressionWithoutResultAllocation(encoded.Value).Expression is { ConditionCount: > 0 });

    private static bool IsZeroMask(Expr candidate, out int size)
    {
        size = candidate is Expr.Literal { Value: PineValue.BlobValue blob } ? blob.Bytes.Length : 0;
        return size is 2 or 4 or 8 && IsMask(candidate, size, 0);
    }

    private static bool IsNormalized(Expr expression, int size, out Expr input)
    {
        if (Expr.TryGetBuiltinInput(expression, Builtin.BitAnd) is { IsList: true, Length: 2 } operands)
        {
            if (IsMask(operands[1], size, byte.MaxValue))
            {
                input = operands[0];
                return true;
            }

            if (IsMask(operands[0], size, byte.MaxValue))
            {
                input = operands[1];
                return true;
            }
        }

        input = expression;
        return false;
    }

    private static bool IsMask(Expr expression, int size, byte expected) =>
        expression is Expr.Literal { Value: PineValue.BlobValue blob } &&
        FixedWidthWord.IsMask(blob, size, expected);

    private static bool IsShiftCountMask(Expr expression, int width) =>
        expression is Expr.Literal { Value: PineValue.BlobValue blob } &&
        FixedWidthWord.IsShiftCountMask(blob, width);

    private static bool TryUnsignedIntegerInput(Expr expression, out Expr word)
    {
        if (Expr.TryGetBuiltinInput(expression, Builtin.IntAdd) is { IsList: true, Length: 2 } add &&
            add[1] is Expr.Literal { Value: PineValue.BlobValue zero } &&
            zero.Bytes.Span is [4, 0] &&
            Expr.TryGetBuiltinInput(add[0], Builtin.Concat) is { IsList: true, Length: 2 } concat &&
            concat[0] is Expr.Literal { Value: PineValue.BlobValue sign } &&
            sign.Bytes.Span is [4])
        {
            word = concat[1];
            return true;
        }

        word = expression;
        return false;
    }
}
