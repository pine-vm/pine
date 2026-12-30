using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet;
using System;
using System.Numerics;
using Xunit;

using Builtin = Pine.Core.Runtime.InternalExpression.BuiltinFunction;
using Value = Pine.Core.Internal.PineValueInProcess;

namespace Pine.Core.Tests.Runtime;

public class ValueInterpreterDifferentialTests
{
    internal static void Check(PineValue code, PineValue environment, PineValue expected)
    {
        var program = Value.Create(code);
        var input = Value.Create(environment);

        ValueInterpreter.Reference.Evaluate(program, input).Evaluate().Should().Be(expected);
        new ValueInterpreter().Evaluate(program, input).Evaluate().Should().Be(expected);
    }

    [Fact]
    public void Generated_applications_agree_with_decoded_execution_and_the_sequential_VM()
    {
        var vm = ElmCompilerTestHelper.PineVMForProfiling(_ => { });
        var decoded = ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache());
        var random = new Random(1901);

        PineValue[] samples =
            [
            PineValue.EmptyBlob,
            PineValue.EmptyList,
            PineValue.Blob([4]),
            PineValue.Blob([2, 0]),
            PineValue.Blob([4, 0, 1]),
            PineValue.Blob([17, 23, 3]),
            PineValue.List([PineValue.EmptyBlob, PineKernelValues.TrueValue]),
            IntegerEncoding.EncodeSignedInteger(-2),
            IntegerEncoding.EncodeSignedInteger(0),
            IntegerEncoding.EncodeSignedInteger(1),
            IntegerEncoding.EncodeSignedInteger(BigInteger.One << 128)
            ];

        PineValue Pick() => samples[random.Next(samples.Length)];

        foreach (var builtin in Enum.GetValues<Builtin>())
        {
            var name = Core.Runtime.InternalExpression.BuiltinFunctions.ToName(builtin);

            foreach (var sample in samples)
            {
                var argument = Expression.EnvironmentInstance;
                var literal = Expression.LitralInst(Pick());

                Expression[] operands =
                    [
                    argument,
                    Expression.ListInst([argument, literal]),
                    Expression.ListInst([literal, argument]),
                    Expression.ListInst([literal, argument, Expression.LitralInst(Pick())])
                    ];

                foreach (var operand in operands)
                {
                    var application = Expression.BuiltinInst(name, operand);
                    var code = ExpressionEncoding2026.EncodeExpressionAsValue(application);
                    var expected = decoded.EvaluateExpressionDefault(application, sample);

                    Check(code, sample, expected);

                    vm.EvaluateExpression(application, sample)
                        .Extract(error => throw new Exception(error)).Should().Be(expected, name);
                }
            }
        }
    }

    [Fact]
    public void Unselected_or_invalid_fields_are_never_executed()
    {
        static Value Name(string text) => Value.Create(StringEncoding.ValueFromString(text));

        var identity = Value.CreateList1(Name("Environment"));
        var loop = Value.CreateList([Name("Eval"), identity, identity]);
        var seven = Value.CreateInteger(7);
        var literal = Value.CreateList2(Name("Litral"), seven);

        Value[] invalid =
            [
            Value.EmptyBlob,
            Value.EmptyList,
            Value.CreateList1(Name("Literal")),
            Value.CreateList2(Name("Environment"), loop),
            Value.CreateList([Name("Builtin"), Name("unknown"), loop]),
            Value.CreateList([Name("Builtin"), Name("length"), loop, literal]),
            Value.CreateList([Name("Conditional"), loop, literal]),
            Value.CreateList([Name("Eval"), loop, loop, loop])
            ];

        using var stop = new System.Threading.CancellationTokenSource(TimeSpan.FromSeconds(10));

        foreach (var interpreter in new[] { ValueInterpreter.Reference, new ValueInterpreter() })
        {
            foreach (var malformed in invalid)
            {
                var code = Value.CreateList([Name("Conditional"), malformed, literal, loop]);

                interpreter.Evaluate(code, loop, out var work, stop.Token).Should().BeSameAs(seven);
                work.Nodes.Should().Be(3);
                work.EvalCalls.Should().Be(0);
            }
        }
    }

    [Fact]
    public void Sliced_and_concatenated_code_is_executable_without_flattening_the_program()
    {
        var payload = IntegerEncoding.EncodeSignedInteger(42);
        var tag = StringEncoding.ValueFromString("Litral");
        var padded = PineValue.List([PineValue.EmptyList, tag, payload, PineValue.EmptyList]);
        var slice = Value.Slice(1, 2, Value.Create(padded));
        var concat = Value.ConcatBinary(Value.Create(PineValue.List([tag])), Value.Create(PineValue.List([payload])));

        foreach (var code in new[] { slice, concat })
        {
            var concrete = code.EvaluatedOrNull;
            ValueInterpreter.Reference.Evaluate(code, Value.EmptyList).Evaluate().Should().Be(payload);
            new ValueInterpreter().Evaluate(code, Value.EmptyList).Evaluate().Should().Be(payload);
            code.EvaluatedOrNull.Should().BeSameAs(concrete);
        }
    }
}
