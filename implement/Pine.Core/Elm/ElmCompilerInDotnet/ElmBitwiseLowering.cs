using Pine.Core.CodeGen.Pine;
using Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Pine.Core.Elm.Syntax;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;

using Expression = Pine.Core.PineLanguage.Expression;
using IR = Pine.Core.Elm.ElmCompilerInDotnet.IntermediateRepresentation;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

internal static class ElmBitwiseLowering
{
    internal enum Operation
    {
        And, Or, Xor, Complement, ShiftLeft, ShiftRight, ShiftRightUnsigned
    }

    private static readonly Expression s_zero = Integer(0);

    private static readonly Expression s_one = Integer(1);

    private static readonly Expression s_mask = Expression.LitralInst(PineValue.Blob([255, 255, 255, 255]));

    private static readonly Expression s_zeros = Expression.LitralInst(PineValue.Blob([0, 0, 0, 0]));

    private static readonly Expression s_signBit = Expression.LitralInst(PineValue.Blob([128, 0, 0, 0]));

    private static readonly Expression s_shiftMask = Expression.LitralInst(PineValue.Blob([0, 0, 0, 31]));

    private static readonly Expression s_positiveSign = Expression.LitralInst(PineValue.BlobSingleByte(4));

    private static readonly Expression s_empty = Expression.LitralInst(PineValue.EmptyList);

    private static readonly Lazy<PineValue> s_signedResult = new(() => EncodeIntegerResult(signed: true));

    private static readonly Lazy<PineValue> s_unsignedResult = new(() => EncodeIntegerResult(signed: false));

    private static readonly Lazy<PineValue> s_integerInput =
        new(() => ExpressionEncoding.EncodeExpressionAsValue(IntegerToBits(Expression.EnvironmentInstance)));

    private static readonly Lazy<Syntax.Concrete.File> s_bundledSyntax =
        new(
            () =>
            {
                var file =
                    ElmInElm.BundledFiles.ElmKernelModulesDefault.Value.GetNodeAtPath(["Bitwise.elm"]) as
                    FileTree.FileNode ??
                    throw new InvalidOperationException("Missing the bundled Bitwise module.");

                return
                    ElmSyntaxParser.ParseModuleText(Encoding.UTF8.GetString(file.Bytes.Span))
                    .Extract(error => throw new InvalidOperationException("Invalid bundled Bitwise module: " + error));
            });

    internal static IReadOnlyDictionary<FunctionId, Operation> FindBundledOperations(
        FileTree sources,
        CompilationPipelineStageResults pipeline,
        bool includeBundledKernelModules,
        IReadOnlyDictionary<string, Syntax.Concrete.File>? parsedSources)
    {
        var candidates =
            pipeline.SourceFunctionIds
            .Where(item => item.Key.Namespaces.LastOrDefault() is "Bitwise")
            .GroupBy(item => string.Join(".", item.Key.Namespaces));

        var result = new Dictionary<FunctionId, Operation>();

        foreach (var module in candidates)
        {
            if (!pipeline.SourceFilePaths.TryGetValue(module.Key, out var path))
                continue;

            var bundled = ElmInElm.BundledFiles.ElmKernelModulesDefault.Value;
            var bundledBitwise = bundled.GetNodeAtPath(["Bitwise.elm"]);
            var segments = path.Split('/');

            var actual =
                (includeBundledKernelModules ? bundled.GetNodeAtPath(segments) : null) ??
                sources.GetNodeAtPath(segments);

            // Package resolution may rewrite the module header. Verify the syntax
            // the compiler will consume, not the rewritten source bytes, in that case.
            var matches =
                parsedSources?.TryGetValue(module.Key, out var supplied) is true
                ?
                supplied.Declarations.SequenceEqual(s_bundledSyntax.Value.Declarations) &&
                supplied.Imports.SequenceEqual(s_bundledSyntax.Value.Imports)
                :
                actual is FileTree.FileNode file && bundledBitwise is FileTree.FileNode standard &&
                file.Bytes.Span.SequenceEqual(standard.Bytes.Span);

            if (!matches)
            {
                continue;
            }

            foreach (var (source, id) in module)
            {
                var operation =
                    source.DeclName switch
                    {
                        "and" => Operation.And,
                        "or" => Operation.Or,
                        "xor" => Operation.Xor,
                        "complement" => Operation.Complement,
                        "shiftLeftBy" => Operation.ShiftLeft,
                        "shiftRightBy" => Operation.ShiftRight,
                        "shiftRightZfBy" => Operation.ShiftRightUnsigned,

                        _ =>
                        (Operation?)null
                    };

                if (operation is { } admitted)
                    result.Add(id, admitted);
            }
        }

        return result;
    }

    internal static Result<CompilationError, Expression>? TryLower(
        FunctionId id,
        IReadOnlyList<IR.Expression> arguments,
        IReadOnlyDictionary<FunctionId, CompiledCallable> functions,
        Func<IR.Expression, Result<CompilationError, Expression>> compile)
    {
        if (!TryOperation(id, arguments, out var root, out var count))
            return null;

        var captures = new List<IR.Expression>();
        var operations = 0;
        var bits = Build(root, count, arguments, depth: 0);

        if (operations < 2)
            return null;

        var inputs = new Expression[captures.Count];

        for (var index = 0; index < inputs.Length; ++index)
        {
            var compiled = compile(captures[index]);

            if (compiled.IsErrOrNull() is { } error)
                return error;

            inputs[index] =
                new Expression.Eval(
                    Expression.LitralInst(s_integerInput.Value),
                    compiled.Extract(error => throw new InvalidOperationException(error.ToString())));
        }

        var decode = root == Operation.ShiftRightUnsigned ? s_unsignedResult.Value : s_signedResult.Value;
        var worker = new Expression.Eval(Expression.LitralInst(decode), bits);

        return
            new Expression.Eval(
                Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(worker)),
                Expression.ListInst(inputs));

        Expression Build(Operation operation, int? shift, IReadOnlyList<IR.Expression> operands, int depth)
        {
            ++operations;

            if (operation is Operation.ShiftLeft or Operation.ShiftRight or Operation.ShiftRightUnsigned)
            {
                var count =
                    shift is { } known
                    ?
                    Integer(known)
                    :
                    UnsignedInteger(Kernel(nameof(BuiltinFunction.bit_and), Child(operands[0], depth), s_shiftMask));

                var operand = Child(operands[1], depth);

                if (shift == 0)
                    return operand;

                if (operation == Operation.ShiftLeft)
                    return Kernel(nameof(BuiltinFunction.bit_shift_left), count, operand);

                var shifted = Kernel(nameof(BuiltinFunction.bit_shift_right), count, operand);

                if (operation == Operation.ShiftRightUnsigned)
                    return shifted;

                var fill =
                    shift is { } constant
                    ?
                    ShiftFill(constant)
                    :
                    Expression.BuiltinInst(
                        nameof(BuiltinFunction.bit_not),
                        Kernel(nameof(BuiltinFunction.bit_shift_right), count, s_mask));

                return
                    Kernel(
                        nameof(BuiltinFunction.bit_or),
                        shifted,
                        new Expression.Conditional(HasSign(operand), s_zeros, fill));
            }

            var left = Child(operands[0], depth);

            if (operation == Operation.Complement)
                return Expression.BuiltinInst(nameof(BuiltinFunction.bit_not), left);

            var name =
                operation switch
                {
                    Operation.And => nameof(BuiltinFunction.bit_and),
                    Operation.Or => nameof(BuiltinFunction.bit_or),
                    Operation.Xor => nameof(BuiltinFunction.bit_xor),

                    _ =>
                    throw new InvalidOperationException($"Unexpected Elm bitwise operation: {operation}.")
                };

            return Kernel(name, left, Child(operands[1], depth));
        }

        Expression Child(IR.Expression operand, int depth)
        {
            if (depth < 5 && operations < 24 &&
                operand is
                IR.Expression.Application { Function: IR.Expression.Identifier { Reference: Reference.Function func } } call &&
                TryOperation(func.Id, call.Arguments, out var operation, out var shift))
            {
                return Build(operation, shift, call.Arguments, depth + 1);
            }

            var parameter =
                ExpressionBuilder.BuildExpressionForPathInExpression([captures.Count], Expression.EnvironmentInstance);

            captures.Add(operand);
            return Pad(parameter);
        }

        bool TryOperation(
            FunctionId function,
            IReadOnlyList<IR.Expression> args,
            out Operation operation,
            out int? shift)
        {
            operation = default;
            shift = null;

            if (!functions.TryGetValue(function, out var artifact) || artifact.CoreBitwiseOperation is not { } word ||
                args.Count != artifact.ParameterCount)
            {
                return false;
            }

            operation = word;

            if (word is not (Operation.ShiftLeft or Operation.ShiftRight or Operation.ShiftRightUnsigned))
                return true;

            if (args[0] is IR.Expression.LiteralValue literal &&
                BuiltinFunction.SignedIntegerFromValueRelaxed(literal.Value) is { } offset)
            {
                shift = (int)(offset & 31);
            }

            return true;
        }
    }

    private static Expression IntegerToBits(Expression integer)
    {
        var magnitudeForNegative =
            Kernel(nameof(BuiltinFunction.skip), s_one, Kernel(nameof(BuiltinFunction.int_add), integer, s_one));

        // Match Bitwise.toBytes even for a relaxed negative zero.
        var canonical = Kernel(nameof(BuiltinFunction.int_add), integer, s_zero);

        var magnitudeForPositive = Kernel(nameof(BuiltinFunction.skip), s_one, canonical);

        return
            new Expression.Conditional(
                BuiltinHelpers.IntIsNonNegative(canonical),
                Expression.BuiltinInst(
                    nameof(BuiltinFunction.bit_not),
                    new Expression.Conditional(
                        Kernel(nameof(BuiltinFunction.equal), magnitudeForNegative, s_empty),
                        Pad(magnitudeForNegative),
                        s_zeros)),
                magnitudeForPositive);
    }

    private static Expression ShiftFill(int shift)
    {
        var fill = uint.MaxValue << (32 - shift);

        return
            Expression.LitralInst(
                PineValue.Blob([(byte)(fill >> 24), (byte)(fill >> 16), (byte)(fill >> 8), (byte)fill]));
    }

    private static Expression Pad(Expression blob) =>
        Kernel(nameof(BuiltinFunction.bit_or), Kernel(nameof(BuiltinFunction.bit_and), blob, s_mask), s_zeros);

    private static Expression HasSign(Expression bytes) =>
        Kernel(nameof(BuiltinFunction.equal), Kernel(nameof(BuiltinFunction.bit_and), bytes, s_signBit), s_signBit);

    private static Expression UnsignedInteger(Expression bytes) =>
        Kernel(nameof(BuiltinFunction.int_add), Kernel(nameof(BuiltinFunction.concat), s_positiveSign, bytes), s_zero);

    private static PineValue EncodeIntegerResult(bool signed)
    {
        var bytes = Expression.EnvironmentInstance;
        var magnitude = UnsignedInteger(bytes);

        return
            ExpressionEncoding.EncodeExpressionAsValue(
                signed
                ?
                Kernel(
                    nameof(BuiltinFunction.int_add),
                    magnitude,
                    new Expression.Conditional(HasSign(bytes), s_zero, Integer(-4294967296)))
                :
                magnitude);
    }

    private static Expression Integer(long value) => Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(value));

    private static Expression Kernel(string name, params Expression[] inputs) =>
        Expression.BuiltinInst(name, Expression.ListInst(inputs));
}
