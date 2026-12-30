using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using Xunit;

using PineVm = Pine.Core.Runtime.IntermediateVM.PineVM;
using Retained = Pine.Core.Runtime.InternalExpression;
using Kind = Pine.Core.Runtime.IntermediateVM.StackInstructionKind;

namespace Pine.Core.Tests.Runtime.IntermediateVM;

public class FixedWidthWordTests
{
    [Theory]
    [InlineData(16)]
    [InlineData(32)]
    [InlineData(64)]
    public void Word_chain_persists_and_converts_signed_unsigned_and_exact_width_results(int width)
    {
        var single = BigInteger.One << (width - 1);
        var mask = (single << 1) - 1;

        var frame =
            Frame(
                [
                    Word(Kind.Word_From_Integer, width, [0], 0),
                    Word(Kind.Word_Load_Const, width, [], 1, mask),
                    Word(Kind.Word_And, width, [0, 1], 0),
                    Word(Kind.Word_Load_Const, width, [], 1, 1),
                    Word(Kind.Word_Xor, width, [0, 1], 0),
                    Word(Kind.Word_Or, width, [0, 1], 0),
                    Word(Kind.Word_Not, width, [0], 0),
                    Word(Kind.Word_To_Integer_Signed, width, [0], 0),
                    Word(Kind.Word_To_Integer_Unsigned, width, [0], 1),
                    Word(Kind.Word_To_Blob, width, [0], 2),
                    StackInstruction.Build_List(3) with { Slots = new([0, 1, 2], [0]) },
                    StackInstruction.Return with { Slots = new([0], []) }
                ],
                3,
                2);

        var listing =
            StackInstructionTraceRenderer.RenderStackFrameInstructions(
                frame,
                StackInstructionTraceRenderer.RenderingOptions.Persistence);

        var restored =
            StackInstructionTextFormat.ParseStackFrameInstructions(listing.Text, hash => listing.ObservedValues[hash]);

        restored.Should().Be(frame);
        restored.WordSlotCount.Should().Be(2);
        var vm = CreateVm(restored);

        foreach (var source in new[] { -3 - (BigInteger.One << 120), single - 2, -single - 1 })
        {
            var bits = (~(source | 1)) & mask;
            var signed = bits >= single ? bits - (single << 1) : bits;
            var bytes = new byte[width / 8];
            var unpadded = bits.ToByteArray(isUnsigned: true, isBigEndian: true);
            unpadded.CopyTo(bytes, bytes.Length - unpadded.Length);

            Evaluate(vm, IntegerEncoding.EncodeSignedInteger(source)).Should().Be(
                PineValue.List(
                    [
                    IntegerEncoding.EncodeSignedInteger(signed),
                    IntegerEncoding.EncodeSignedInteger(bits),
                    PineValue.Blob(bytes)
                    ]));
        }
    }

    [Theory]
    [InlineData(16)]
    [InlineData(32)]
    [InlineData(64)]
    public void Word_shifts_do_not_mask_counts_and_keep_signed_shift_separate(int width)
    {
        var sign = BigInteger.One << (width - 1);
        var mask = (sign << 1) - 1;

        var vm =
            CreateVm(
                Frame(
                    [
                        Word(Kind.Word_From_Blob, width, [0], 0),
                        Word(Kind.Word_Load_Const, width, [], 1, width),
                        Word(Kind.Word_Shift_Left, width, [0, 1], 2),
                        Word(Kind.Word_To_Integer_Unsigned, width, [2], 0),
                        Word(Kind.Word_Shift_Right_Unsigned, width, [0, 1], 2),
                        Word(Kind.Word_To_Integer_Unsigned, width, [2], 1),
                        Word(Kind.Word_Shift_Right_Signed, width, [0, 1], 2),
                        Word(Kind.Word_To_Integer_Unsigned, width, [2], 2),
                        Word(Kind.Word_Load_Const, width, [], 1, 1),
                        Word(Kind.Word_Shift_Right_Signed, width, [0, 1], 2),
                        Word(Kind.Word_To_Integer_Signed, width, [2], 3),
                        StackInstruction.Build_List(4) with { Slots = new([0, 1, 2, 3], [0]) },
                        StackInstruction.Return with { Slots = new([0], []) }
                    ],
                    4,
                    3));

        var bytes = PineValue.Blob([255, 128, .. Enumerable.Repeat((byte)0, width / 8 - 1)]);
        var zero = IntegerEncoding.EncodeSignedInteger(0);

        Evaluate(vm, bytes).Should().Be(
            PineValue.List(
                [
                zero,
                zero,
                IntegerEncoding.EncodeSignedInteger(mask),
                IntegerEncoding.EncodeSignedInteger(-sign / 2)
                ]));
    }

    [Fact]
    public void Word_assembly_rejects_bad_width_constants_and_wrong_bank_indices()
    {
        var returnInput = StackInstruction.Return with { Slots = new([0], []) };
        Action width = () => Frame([Word(Kind.Word_From_Blob, 8, [0], 0), returnInput], 2, 1);
        Action output = () => Frame([Word(Kind.Word_From_Integer, 32, [0], 1), returnInput], 2, 1);
        Action input = () => Frame([Word(Kind.Word_To_Blob, 32, [1], 0), returnInput], 2, 1);
        Action constant = () => Frame([Word(Kind.Word_Load_Const, 16, [], 0, 65536), returnInput], 2, 1);

        width.Should().Throw<FormatException>();
        output.Should().Throw<FormatException>();
        input.Should().Throw<FormatException>();
        constant.Should().Throw<FormatException>();
    }

    [Fact]
    public void Word_operations_allocate_nothing_between_the_boundaries()
    {
        var shortChain = Prepare(2);
        var longChain = Prepare(2_048);
        var input = IntegerEncoding.EncodeSignedInteger(3_000_000_000L);

        for (var index = 0; index < 32; ++index)
        {
            Evaluate(shortChain, input);
            Evaluate(longChain, input);
        }

        var shortBytes = Measure(shortChain);
        var longBytes = Measure(longChain);

        longBytes.Should().Be(shortBytes);

        long Measure(PineVm vm)
        {
            var before = GC.GetAllocatedBytesForCurrentThread();
            var result = Evaluate(vm, input);
            var bytes = GC.GetAllocatedBytesForCurrentThread() - before;
            result.Should().Be(input);
            return bytes;
        }

        static PineVm Prepare(int operations) =>
            CreateVm(
                Frame(
                    [
                        Word(Kind.Word_From_Integer, 32, [0], 0),
                        .. Enumerable.Repeat(Word(Kind.Word_Not, 32, [0], 0), operations),
                        Word(Kind.Word_To_Integer_Unsigned, 32, [0], 0),
                        StackInstruction.Return with { Slots = new([0], []) }
                    ],
                    1,
                    1));
    }

    [Theory]
    [InlineData(16)]
    [InlineData(32)]
    [InlineData(64)]
    public void Normalized_blob_chains_lower_to_word_slots_without_changing_pine_results(int width)
    {
        var byteCount = width / 8;
        var zeros = Expression.LitralInst(PineValue.Blob(new byte[byteCount]));
        var ones = Expression.LitralInst(PineValue.Blob(Enumerable.Repeat(byte.MaxValue, byteCount).ToArray()));
        var literal = Expression.LitralInst(PineValue.Blob(Enumerable.Repeat((byte)0x83, byteCount).ToArray()));
        var shift = Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(3));

        var expression =
            Kernel(
                nameof(BuiltinFunction.bit_xor),
                Kernel(
                    nameof(BuiltinFunction.bit_shift_left),
                    shift,
                    Kernel(
                        nameof(BuiltinFunction.bit_or),
                        zeros,
                        Kernel(nameof(BuiltinFunction.bit_and), Expression.EnvironmentInstance, ones))),
                literal);

        var frame =
            InternalExpressionCompilation.CompileExpression(
                Retained.ExpressionConversion.FromCanonical(expression),
                specializations: [],
                new PineVMParseCache(),
                disableReduction: true,
                enableTailRecursionOptimization: false,
                skipInlining: (_, _) => false).Generic;

        frame.WordSlotCount.Should().Be(2);

        frame.Instructions.Select(instruction => instruction.Kind).Should().ContainInOrder(
            Kind.Word_From_Blob,
            Kind.Word_Shift_Left,
            Kind.Word_Xor,
            Kind.Word_To_Blob);

        frame.Instructions.Should().NotContain(instruction => instruction.Kind == Kind.Bit_And_Const);

        var listing =
            StackInstructionTraceRenderer.RenderStackFrameInstructions(
                frame,
                StackInstructionTraceRenderer.RenderingOptions.Persistence);

        var parsed =
            StackInstructionTextFormat.ParseStackFrameInstructions(listing.Text, hash => listing.ObservedValues[hash]);

        parsed.Should().Be(frame);
        var vm = CreateVm(parsed);
        var interpreter = Pine.Core.Runtime.ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());

        foreach (var input in new PineValue[]
        {
            PineValue.Blob([255]), PineValue.Blob([1, 2, 3, 4, 5, 6, 7, 8, 9]),
            PineValue.EmptyList, PineValue.EmptyBlob
        })
        {
            Evaluate(vm, input).Should().Be(interpreter.EvaluateExpressionDefault(expression, input));
        }

        static Expression Kernel(string name, params Expression[] args) =>
            Expression.BuiltinInst(name, Expression.ListInst(args));
    }

    [Theory]
    [InlineData(true, false, false)]
    [InlineData(false, true, true)]
    [InlineData(false, false, false)]
    public void Word_inlining_cost_depends_on_where_argument_branches_split_the_chain(
        bool branchBeforeFirst, bool branchBeforeSecond, bool keepCall)
    {
        var env = Expression.EnvironmentInstance;
        var flags = Expression.LitralInst(PineValue.Blob([255, 255, 255, 255]));
        var zeros = Expression.LitralInst(PineValue.Blob([0, 0, 0, 0]));

        var body =
            Kernel(
                nameof(BuiltinFunction.bit_xor),
                Expression.BuiltinInst(nameof(BuiltinFunction.bit_not), Normalize(Parameter(0))),
                Normalize(Parameter(1)));

        var branch =
            new Expression.Conditional(
                condition: Kernel(nameof(BuiltinFunction.equal), env, flags),
                falseBranch: zeros,
                trueBranch: flags);

        var inputs = Expression.ListInst([branchBeforeFirst ? branch : env, branchBeforeSecond ? branch : env]);
        var call = new Expression.Eval(Expression.LitralInst(ExpressionEncoding.EncodeExpressionAsValue(body)), inputs);
        var parseCache = new PineVMParseCache();

        var inlined =
            ReducePineExpression.TryInlineEvalBottomUp(
                call,
                ReductionConfig.Default,
                parseCache,
                reducedExpressionCache: null);

        (inlined is null).Should().Be(keepCall);

        Expression Normalize(Expression value) =>
            Kernel(nameof(BuiltinFunction.bit_or), Kernel(nameof(BuiltinFunction.bit_and), value, flags), zeros);

        static Expression Parameter(int index) =>
            Pine.Core.CodeGen.Pine.ExpressionBuilder.BuildExpressionForPathInExpression(
                [
                index
                ],
                Expression.EnvironmentInstance);

        static Expression Kernel(string name, params Expression[] args) =>
            Expression.BuiltinInst(name, Expression.ListInst(args));
    }

    private static StackInstruction Word(
        Kind kind, int width, System.Collections.Immutable.ImmutableArray<int> inputs, int output, BigInteger? bits = null) =>
        new(kind, IntegerLiteral: bits) { WordWidth = width, Slots = new(inputs, [output]) };

    private static StackFrameInstructions Frame(StackInstruction[] code, int pineSlots, int wordSlots) =>
        new(StaticFunctionInterface.Generic, code, pineSlots, 1, pineSlots, wordSlotCount: wordSlots);

    private static PineValue Evaluate(PineVm vm, PineValue input) =>
        vm.EvaluateExpression(Expression.EnvironmentInstance, input)
        .Extract(error => throw new InvalidOperationException(error));

    private static PineVm CreateVm(StackFrameInstructions frame) =>
        PineVm.CreateCustom(
            evalCache: null,
            evaluationConfigDefault: null,
            reportFunctionApplication: null,
            compilationEnvClasses: null,
            disableReductionInCompilation: true,
            selectPrecompiled: null,
            skipInlineForExpression: _ => false,
            enableTailRecursionOptimization: false,
            parseCache: null,
            precompiledLeaves: null,
            reportEnterPrecompiledLeaf: null,
            reportExitPrecompiledLeaf: null,
            optimizationParametersSerial: null,
            cacheFileStore: null,
            expressionCompilationOverrides:
            new Dictionary<Retained.Expression, ExpressionCompilation>
            {
                [Retained.ExpressionConversion.FromCanonicalCached(Expression.EnvironmentInstance)] = new(frame, [])
            });
}
