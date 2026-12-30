using AwesomeAssertions;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Numerics;
using System.Threading;
using Xunit;

using Membership = Pine.Core.Runtime.InternalExpression.Expression.EqualAnyBody;
using Scan = Pine.Core.Runtime.InternalExpression.Expression.ScanSliceBody;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Tests.Runtime;

public class ValueInterpreterSubstitutionTests
{
    private static Value Code(Expression expression) =>
        Value.Create(ExpressionEncoding2026.EncodeExpressionAsValue(expression));

    private static Value EncodedBody(PineValue.ListValue body) =>
        Value.CreateList(Array.ConvertAll(body.Items.ToArray(), Value.Create));

    [Fact]
    public void Caller_can_override_or_decline_at_root_and_nested_eval()
    {
        var code = Code(Expression.EnvironmentInstance);
        var body = new Expression.Eval(Expression.LitralInst(code.Evaluate()), Expression.EnvironmentInstance);
        var calls = 0;

        Value? Substitute(Value target, Value environment, CancellationToken token)
        {
            ++calls;
            return Value.AreEqual(target, code) ? environment : null;
        }

        var interpreter = new ValueInterpreter(Substitute);
        interpreter.Evaluate(Code(body), Value.EmptyBlob, out var work).Should().BeSameAs(Value.EmptyBlob);
        calls.Should().Be(2);
        work.EvalCalls.Should().Be(1);
        work.Substitutions.Should().Be(1);

        interpreter.Evaluate(code, Value.EmptyList, out work).Should().BeSameAs(Value.EmptyList);
        calls.Should().Be(3);
        work.Nodes.Should().Be(0);
        work.Substitutions.Should().Be(1);

        using var stop = new CancellationTokenSource();
        stop.Cancel();
        Action evaluate = () => interpreter.Evaluate(code, Value.EmptyBlob, stop.Token);
        evaluate.Should().Throw<OperationCanceledException>();
        calls.Should().Be(3);
    }

    [Fact]
    public void Membership_accepts_structurally_equal_code_and_self_without_materialization()
    {
        var code = EncodedBody(Membership.Instance.Encoded);
        var self = EncodedBody(Membership.Instance.Encoded);
        var item = Value.Create(PineValue.Blob([66]));

        foreach (var members in new[] { Value.Create(PineValue.Blob([65, 66])), Value.CreateList2(Value.EmptyList, item) })
        {
            var environment = Value.CreateList([self, item, members]);
            var actual = new ValueInterpreter().Evaluate(code, environment, out var work);
            actual.Should().BeSameAs(Value.KernelTrueValue);
            work.Substitutions.Should().Be(1);
            work.Nodes.Should().Be(0);
            environment.EvaluatedOrNull.Should().BeNull();
            code.EvaluatedOrNull.Should().BeNull();
            self.EvaluatedOrNull.Should().BeNull();
        }
    }

    [Fact]
    public void An_indirect_call_can_return_a_nonboolean_when_self_is_rebound()
    {
        var code = Value.Create(Membership.Instance.Encoded);
        var seven = IntegerEncoding.EncodeSignedInteger(7);
        var replacement = Code(Expression.LitralInst(seven));
        var members = Value.CreateList2(Value.EmptyList, Value.EmptyBlob);
        var environment = Value.CreateList([replacement, Value.EmptyBlob, members]);

        new ValueInterpreter().Evaluate(code, environment, out var work).Evaluate().Should().Be(seven);
        work.Substitutions.Should().Be(0);
        work.EvalCalls.Should().Be(1);

        ValueInterpreter.SubstituteKnownCalls(code, Value.EmptyList).Should().BeNull();
    }

    [Fact]
    public void Native_calls_and_reference_agree_on_sequences_offsets_and_strides()
    {
        var source = PineValue.Blob([65, 66, 65, 66, 67]);
        var a = PineValue.Blob([65]);
        var keys = PineValue.List([PineValue.Blob([65, 66]), PineValue.Blob([66])]);
        var numbers = PineValue.List([a, a, a, PineValue.EmptyBlob]);

        foreach (var sequence in new[] { source, numbers, PineValue.EmptyBlob, PineValue.EmptyList })
        {
            foreach (var item in new[] { a, PineValue.EmptyBlob, PineValue.EmptyList, keys })
            {
                Compare(Membership.Instance.CallWith(Expression.LitralInst(item), Expression.LitralInst(sequence)));
            }

            foreach (var body in new[] { Scan.While, Scan.Until })
            {
                foreach (var offset in new[]
                {
                    IntegerEncoding.EncodeSignedInteger(-5),
                    IntegerEncoding.EncodeSignedInteger(1),
                    IntegerEncoding.EncodeSignedInteger(BigInteger.One << 125),
                    PineValue.Blob([4, 0, 0]),
                    PineValue.Blob([2, 0]),
                    PineValue.EmptyList
                })
                {
                    foreach (var step in new[] { 1, 2, 3, int.MaxValue })
                    {
                        Compare(
                            body.CallWith(
                                Expression.LitralInst(sequence),
                                Expression.LitralInst(offset),
                                Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(step)),
                                Expression.LitralInst(
                                    sequence == numbers ? PineValue.List([PineValue.List([a])]) : keys)));
                    }
                }
            }
        }

        static void Compare(Expression call)
        {
            var code = Code(call);
            var expected = ValueInterpreter.Reference.Evaluate(code, Value.EmptyList, out var reference);
            reference.Substitutions.Should().Be(0);
            var actual = new ValueInterpreter().Evaluate(code, Value.EmptyList, out var optimized);
            optimized.Substitutions.Should().Be(1);
            actual.Evaluate().Should().Be(expected.Evaluate());
        }
    }

    [Fact]
    public void Scan_preserves_stride_from_large_negative_offsets_and_declines_nonprogressing_steps()
    {
        var code = Value.Create(Scan.While.Encoded);
        var keys = Value.Create(PineValue.List([PineValue.Blob([65])]));
        var source = Value.Create(PineValue.Blob([65, 66]));
        var start = Value.CreateInteger(-(BigInteger.One << 128) - 1);
        var frame = Value.CreateList([code, source, start, Value.CreateInteger(3), keys]);

        new ValueInterpreter().Evaluate(code, frame, out var work).Evaluate()
            .Should().Be(IntegerEncoding.EncodeSignedInteger(1));

        work.Substitutions.Should().Be(1);

        var zero = Value.CreateInteger(0);
        var loop = Value.CreateList([code, source, zero, zero, keys]);
        ValueInterpreter.SubstituteKnownCalls(code, loop).Should().BeNull();
        using var stop = new CancellationTokenSource(TimeSpan.FromMilliseconds(50));
        Action evaluate = () => new ValueInterpreter().Evaluate(code, loop, stop.Token);
        evaluate.Should().Throw<OperationCanceledException>();
    }
}
