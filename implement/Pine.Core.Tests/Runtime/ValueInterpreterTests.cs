using AwesomeAssertions;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Threading;
using Xunit;

using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Tests.Runtime;

public class ValueInterpreterTests
{
    private static Value Name(string text) => Value.Create(StringEncoding.ValueFromString(text));

    private static Value Literal(Value value) => Value.CreateList2(Name("Litral"), value);

    [Fact]
    public void Eval_executes_a_program_constructed_in_the_caller_without_materializing_it()
    {
        var payload = Value.CreateList1(Value.KernelTrueValue);
        var target = Value.CreateList1(Name("Environment"));
        var env = Value.CreateList2(target, payload);
        var getCode = Value.CreateList([Name("Builtin"), Name("head"), target]);
        var getEnv = Value.CreateList([Name("Builtin"), Name("reverse"), target]);
        var call = Value.CreateList([Name("Eval"), getCode, getEnv]);

        IPineValueInterpreter interpreter = ValueInterpreter.Reference;

        var result = interpreter.Evaluate(call, env);
        result.GetElementAt(0).Should().BeSameAs(payload);
        result.GetElementAt(1).Should().BeSameAs(target);
        call.EvaluatedOrNull.Should().BeNull();
        target.EvaluatedOrNull.Should().BeNull();
        payload.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Dynamic_list_program_and_opaque_label_preserve_the_literal_payload()
    {
        var payload = Value.CreateList1(Value.KernelFalseValue);
        var construct = Value.CreateList([Name("List"), Literal(Name("Litral")), Literal(payload)]);
        var label = Value.CreateList([Name("Label"), payload, construct]);
        var call = Value.CreateList([Name("Eval"), label, Literal(Value.EmptyBlob)]);

        var result = ValueInterpreter.Reference.Evaluate(call, Value.EmptyList, out var work);

        result.Should().BeSameAs(payload);
        work.EvalCalls.Should().Be(1);
        work.Nodes.Should().Be(7);
        payload.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Deep_non_tail_calls_use_the_explicit_stack_and_tail_calls_reuse_it()
    {
        const int depth = 30000;
        var builtin = Name("Builtin");
        var length = Name("length");
        var eval = Name("Eval");
        var identity = Value.CreateList1(Name("Environment"));
        var nested = identity;
        var tail = identity;

        for (var i = 0; i < depth; i++)
        {
            nested = Value.CreateList([builtin, length, nested]);
            tail = Value.CreateList([eval, Literal(tail), identity]);
        }

        var result = ValueInterpreter.Reference.Evaluate(nested, Value.EmptyList, out var work);
        result.Evaluate().Should().Be(IntegerEncoding.EncodeSignedInteger(2));
        work.MaxStackDepth.Should().Be(depth);
        work.Builtins.Should().Be(depth);

        ValueInterpreter.Reference.Evaluate(tail, Value.EmptyBlob, out work).Should().BeSameAs(Value.EmptyBlob);
        work.EvalCalls.Should().Be(depth);
        work.MaxStackDepth.Should().Be(1);
        tail.EvaluatedOrNull.Should().BeNull();
    }

    [Fact]
    public void Cancellation_stops_tail_recursion_and_unwinds_pending_frames()
    {
        var identity = Value.CreateList1(Name("Environment"));
        var loop = Value.CreateList([Name("Eval"), identity, identity]);
        var outer = Value.CreateList([Name("List"), Literal(Value.KernelTrueValue), loop]);
        using var stop = new CancellationTokenSource(TimeSpan.FromMilliseconds(50));

        Action evaluate = () => ValueInterpreter.Reference.Evaluate(outer, loop, stop.Token);
        evaluate.Should().Throw<OperationCanceledException>();

        ValueInterpreter.Reference.Evaluate(identity, Value.EmptyList).Should().BeSameAs(Value.EmptyList);
    }

    [Fact]
    public void View_reads_concrete_children_without_allocating_wrappers()
    {
        var child = PineValue.List([PineValue.EmptyBlob, PineValue.EmptyList]);
        var code = new ValueView(Value.Create(PineValue.List([child])));

        var before = GC.GetAllocatedBytesForCurrentThread();

        for (var i = 0; i < 10000; ++i)
            GC.KeepAlive(code.Item(0).Concrete);

        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        allocated.Should().Be(0);
        code.Item(0).Concrete.Should().BeSameAs(child);
    }
}
