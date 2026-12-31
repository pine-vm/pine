using AwesomeAssertions;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using Xunit;

using static Pine.Core.PineLanguage.ProgramStages.Stage;

namespace Pine.Core.Tests.Runtime;

public class ProgramStagesTests
{
    private static PineValue.ListValue Node(string tag, params PineValue[] fields) =>
        PineValue.List([StringEncoding.ValueFromString(tag), .. fields]);

    private static PineValue.ListValue Quote(PineValue payload) => Node("Litral", payload);

    [Fact]
    public void Assembly_quotation_labels_and_unknown_inputs()
    {
        var env = Node("Environment");
        var call = Node("Eval", env, env);
        var assemble = Node("List", Quote(StringEncoding.ValueFromString("Eval")), Quote(env), Quote(env));
        var quoted = Node("List", Quote(StringEncoding.ValueFromString("Litral")), Quote(call));
        var computed = Node("List", env, Quote(env), Quote(env));

        assemble.Stages[0].Should().Be(Constructor);
        assemble.Stages[1].Should().Be(TerminalEval);
        quoted.Stages[1].Should().Be(Constructor);
        quoted.Stages[2].Should().Be(TerminalEval);
        Node("Label", call, assemble).Stages[1].Should().Be(TerminalEval);
        computed.Stages[1].Should().Be(Unknown);
        env.Stages[1].Should().Be(Unknown);
        Node("Eval", env).Stages[0].Should().Be(Invalid);
        Node("List", PineValue.EmptyList, call).Stages[0].Should().NotBe(Constructor);
        Node("Builtin", env, env).Stages[0].Should().Be(General);
        Node("Conditional", env, env, env).Stages[0].Should().Be(General);
        System.Runtime.CompilerServices.Unsafe.SizeOf<ProgramStages>().Should().Be(4);
    }

    [Fact]
    public void Curried_builders_cover_up_to_four_applications()
    {
        for (var n = 1; n <= 5; ++n)
        {
            var code = FunctionValueBuilder.TryBuildCurriedFunctionValueAsTemplate(Expression.EnvironmentInstance, n);
            var stages = ((PineValue.ListValue)code!).Stages;

            for (var j = 0; j < Math.Min(n, 4); ++j)
                stages[j].Should().Be(j == n - 1 ? TerminalEval : Constructor);

            stages[4].Should().Be(Unknown);
        }
    }

    [Fact]
    public void Every_proved_stage_agrees_with_independent_syntax_walk_after_reference_evaluation()
    {
        var random = new Random(104729);
        var env = Node("Environment");
        var call = Node("Eval", env, env);
        var literal = StringEncoding.ValueFromString("Litral");
        var list = StringEncoding.ValueFromString("List");
        var eval = StringEncoding.ValueFromString("Eval");
        PineValue[] samples = [env, call, Quote(call), list, eval, literal, PineValue.EmptyList, Node("List", env)];
        PineValue Pick() => samples[random.Next(samples.Length)];

        PineValue Generate(int depth)
        {
            if (depth is 0)
                return Pick();

            PineValue Child() => Generate(depth - 1);

            return random.Next(10) switch
            {
                0 => Quote(Child()),
                1 => Node("Label", Child(), Child()),
                2 => Node("List", Child(), Child()),
                3 => Node("List", Quote(literal), Child()),
                4 => Node("List", Quote(list), Child(), Child()),
                5 => Node("List", Quote(eval), Child(), Child()),
                6 => Node("Eval", Child(), Child()),
                7 => Node("List", env, Child()),

                _ =>
                Pick()
            };
        }

        bool Simple(PineValue value)
        {
            if (value is not PineValue.ListValue node || node.Items.IsEmpty)
                return false;

            var fields = node.Items.Span;

            if (fields[0] == literal)
                return fields.Length is 2;

            if (fields[0] == StringEncoding.ValueFromString("Label"))
                return fields.Length is 3 && Simple(fields[2]);

            if (fields[0] != list)
                return node == env;

            foreach (var item in fields[1..])
            {
                if (!Simple(item))
                    return false;
            }

            return true;
        }

        var arguments = new PineValueInProcess[4];

        for (var trial = 0; trial < 10000; ++trial)
        {
            if (Generate(4) is not PineValue.ListValue root)
                continue;

            PineValue code = root;
            (root.Stages[0] is Constructor).Should().Be(Simple(code));

            for (var j = 0; j < 4; ++j)
            {
                arguments[j] = PineValueInProcess.Create(Pick());

                PineValue Evaluate(PineValue body) =>
                    ValueInterpreter.Reference.Evaluate(PineValueInProcess.Create(body), arguments[j]).Evaluate();

                var interpreter = new ConstructorInterpreter();
                var supplied = arguments.AsSpan(0, j + 1);

                if (root.Stages[j] is TerminalEval)
                {
                    var fields = ((PineValue.ListValue)code).Items.Span;
                    (fields.Length is 3 && fields[0] == eval && Simple(fields[1]) && Simple(fields[2])).Should().BeTrue();

                    if (j > 0)
                    {
                        interpreter.TryApply(root, supplied, out var target, out var input).Should().BeTrue();
                        target!.Evaluate().Should().Be(Evaluate(fields[1]));
                        input!.Evaluate().Should().Be(Evaluate(fields[2]));
                    }
                }

                if (root.Stages[j] is not Constructor)
                    break;

                Simple(code).Should().BeTrue();
                code = Evaluate(code);

                if (j > 0)
                {
                    interpreter.TryApply(root, supplied, out var target, out var result).Should().BeTrue();
                    target.Should().BeNull();
                    result!.Evaluate().Should().Be(code);
                }
            }
        }
    }
}
