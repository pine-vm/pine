using AwesomeAssertions;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Pine.Core.DotNet;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Text;
using Xunit;

namespace Pine.Core.Tests.DotNet;

/// <summary>
/// Test for the specifications from 'csharp-coding-guidelines.md'
/// </summary>
public class CSharpFormatTests
{
    [Fact]
    public void Wraps_a_long_is_pattern_in_a_conditional_expression()
    {
        var source = $"var value = {new string('a', 106)} is {{ }} integer ? integer : 0;";
        var formatted = FormatCSharpScriptOrThrow(source);

        formatted.Should().Contain(" is\n");
        formatted.Split('\n').Should().OnlyContain(line => line.Length <= FormatCSharpFile.MaximumLineLength);
        FormatCSharpScriptOrThrow(formatted).Should().Be(formatted);
    }

    [Fact]
    public void Preserves_argument_list_in_invocation_expression()
    {
        var inputSyntaxText =
            """"
            Result<string, PineValue>.ok(Pine.PineVM.KernelFunction.head(pine_environment).WithDefault(PineValue.EmptyList));
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_argument_list_in_obj_creation_expression()
    {
        var inputSyntaxText =
            """"
            new Expression.ParseAndEvalExpression(arg_a     , arg_b);
            """";

        var expectedFormattedText =
            """"
            new Expression.ParseAndEvalExpression(arg_a, arg_b);
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Does_not_line_break_empty_argument_list_in_obj_creation_expression()
    {
        var inputSyntaxText =
            """"
            new Expression.EnvironmentExpression();
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_nested_argument_list_in_obj_creation_expression()
    {
        var inputSyntaxText =
            """"
            new Expression.ParseAndEvalExpression(new Expression.ParseAndEvalExpression(arg_a_a, arg_a_b), arg_b);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_argument_list_in_obj_creation_expression_containing_invocation_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            new Expression.ParseAndEvalExpression(new Expression.ParseAndEvalExpression(PineVM.ParseKernelApplicationExpressionThrowOnUnknownName("head",arg_a_a), arg_a_b), arg_b);
            """";

        var expectedFormattedText =
            """"
            new Expression.ParseAndEvalExpression(
                new Expression.ParseAndEvalExpression(
                    PineVM.ParseKernelApplicationExpressionThrowOnUnknownName("head", arg_a_a),
                    arg_a_b),
                arg_b);
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Adds_newlines_between_statements_in_method_declaration()
    {
        var inputSyntaxText =
            """"
            int method_name()
            {
                var local =
                    0;
                return local;
            }
            """";

        var expectedFormattedText =
            """"
            int method_name()
            {
                var local =
                    0;

                return local;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Indents_in_arrow_expression_clause()
    {
        var inputSyntaxText =
            """"
            int method_declaration() =>
            1;
            """";

        var expectedFormattedText =
            """"
            int method_declaration() =>
                1;
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Indents_statements_in_if_statement_block()
    {
        var inputSyntaxText =
            """"
            if (condition)
            {
                    Console.WriteLine(
                        "Entering expr_function_240b663fa0_env_6acb138b");

            return expr_function_240b663fa0_env_6acb138b(
                    eval_generic,
                    pine_environment);
            }
            """";

        var expectedFormattedText =
            """"
            if (condition)
            {
                Console.WriteLine(
                    "Entering expr_function_240b663fa0_env_6acb138b");
            
                return
                    expr_function_240b663fa0_env_6acb138b(
                        eval_generic,
                        pine_environment);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Preserves_conditional_expression_on_single_line()
    {
        var inputSyntaxText =
            """"
            bool is_less_than_million(int integer) => integer < 1_000_000 ? true : false;
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Adds_newlines_between_member_declarations()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public int MyField;
                public int MyFunction()
                {
                    return 1;
                }
            }
            """";

        var expectedFormattedText =
            """"
            class MyClass
            {
                public int MyField;

                public int MyFunction()
                {
                    return 1;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Preserves_nested_invocations_single_line()
    {
        var inputSyntaxText =
            """"
            string method_declaration()
            {
                return
                    1.ToString().Trim().ToLower();
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_member_equals()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public int myField =
                
                1;

                public int MyProperty { get; set; } =
                      1;

                void method_declaration()
                {
                    var local =     1;
                }
            }
            """";

        var expectedFormattedText =
            """"
            class MyClass
            {
                public int myField =
                    1;

                public int MyProperty { get; set; } =
                    1;

                void method_declaration()
                {
                    var local = 1;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_switch_expression()
    {
        var inputSyntaxText =
            """"
            environment switch
            {
                PineValue.ListValue listValue => 11,
                _ =>
                13 }
            """";

        var expectedFormattedText =
            """"
            environment switch
            {
                PineValue.ListValue listValue => 11,

                _ =>
                13
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_switch_expression()
    {
        var inputSyntaxText =
            """"
            environment switch
            {
                PineValue.ListValue listValue =>
                listValue switch
                {
                [] =>17,

                _ =>
                    
                19   },
            
                _ =>
                13
            }
            """";

        var expectedFormattedText =
            """"
            environment switch
            {
                PineValue.ListValue listValue =>
                listValue switch
                {
                    [] => 17,

                    _ =>
                    19
                },

                _ =>
                13
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_parameter_list_single_line_in_method_declaration()
    {
        var inputSyntaxText =
            """"
            void method_name(int arg_a, int    arg_b,  int arg_c)
            {
            }
            """";

        var expectedFormattedText =
            """
            void method_name(int arg_a, int arg_b, int arg_c)
            {
            }
            """.Trim();

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_parameter_list_multiline_in_method_declaration()
    {
        var inputSyntaxText =
            """"
            void method_name(int arg_a, int arg_b,
            int arg_c)
            {
            }
            """";

        var expectedFormattedText =
            """"
            void method_name(
                int arg_a,
                int arg_b,
                int arg_c)
            {
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Preserves_function_arguments_simple_case_on_single_line()
    {
        var inputSyntaxText =
            """"
            parseInt_specialized(param_1_0, param_1_1);
            """";

        var expectedFormattedText =
            """
            parseInt_specialized(param_1_0, param_1_1);
            """.Trim();

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Preserves_function_arguments_simple_case_on_multiple_line()
    {
        var inputSyntaxText =
            """"
            parseInt_specialized(
                param_1_0,
                param_1_1);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_function_arguments_complex_case_on_separate_lines()
    {
        var inputSyntaxText =
            """"
            parseInt_specialized(Common.ValueFromPathInValueOrEmptyList(env, [1, 0]), param_1_1);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_collection_expression_simple_case_on_single_line()
    {
        var inputSyntaxText =
            """"
            var list = [param_1_0, param_1_1, 42];
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_collection_expression_complex_case_on_separate_lines()
    {
        var inputSyntaxText =
            """"
            var list = [PineValue.List([CommonValues.Tag_name_value_Ok, param_1_0]), param_1_1];
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Formats_nested_collection_arguments_with_multiline_elements()
    {
        var input =
            """
            Expression.BuiltinInst(
            input: Expression.ListInst(
                [Expression.BuiltinInst(
                    input: Expression.ListInst(
                        [Expression.LitralInst(
                            IntegerEncoding.EncodeSignedInteger(0)),
                        Expression.EnvironmentInstance]),
                    function: "take"), Expression.LitralInst(
                    PineValue.EmptyList)]),
            function: "equal");
            """;

        var expected =
            """
            Expression.BuiltinInst(
                input:
                Expression.ListInst(
                    [
                        Expression.BuiltinInst(
                            input:
                            Expression.ListInst(
                                [
                                    Expression.LitralInst(
                                        IntegerEncoding.EncodeSignedInteger(0)),
                                    Expression.EnvironmentInstance
                                ]),
                            function: "take"),
                        Expression.LitralInst(
                            PineValue.EmptyList)
                    ]),
                function: "equal");
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Theory]
    [InlineData("0")]
    [InlineData("Expression.EnvironmentInstance")]
    public void Moves_multiline_collection_element_to_new_line_at_group_indent(string firstElement)
    {
        var input =
            $$"""
            var items =
                [
                    {{firstElement}}, Expression.LitralInst(
                        PineValue.EmptyList), Expression.EnvironmentInstance
                ];
            """;

        var expected =
            $$"""
            var items =
                [
                    {{firstElement}},
                    Expression.LitralInst(
                        PineValue.EmptyList),
                    Expression.EnvironmentInstance
                ];
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Moves_collection_spread_to_new_line_when_formatting_makes_it_multiline()
    {
        var input =
            """
            var items =
                [
                    first, .. GetValues(firstArgumentWithAnEspeciallyLongName, secondArgumentWithALongName, thirdArgumentWithALongName), last
                ];
            """;

        var expected =
            """
            var items =
                [
                    first,
                    .. GetValues(
                        firstArgumentWithAnEspeciallyLongName,
                        secondArgumentWithALongName,
                        thirdArgumentWithALongName),
                    last
                ];
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Preserves_comments_when_moving_multiline_collection_element()
    {
        var input =
            """
            var items =
                [
                    first, /* before */ Build(
                        value /* argument */), /* after */ last
                ];
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Theory]
    [InlineData("Build")]
    [InlineData("new Widget")]
    [InlineData("new")]
    public void Moves_multiline_named_argument_expression_after_colon(string expression)
    {
        var input =
            $$"""
            Call(
                input: {{expression}}(
                    first,
                    second),
                other: value);
            """;

        var expected =
            $$"""
            Call(
                input:
                {{expression}}(
                    first,
                    second),
                other: value);
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Preserves_comments_when_breaking_multiline_named_argument()
    {
        var input =
            """
            Call(
                first,

                // Before argument
                input: /* Before expression */ Build(
                    value),
                other: value);
            """;

        var expected =
            """
            Call(
                first,

                // Before argument
                input:
                /* Before expression */
                Build(
                    value),
                other: value);
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Separates_single_line_collection_group_after_multiline_item()
    {
        var input =
            """
            var items =
                [
                    Expression.LitralInst(
                        IntegerEncoding.EncodeSignedInteger(
                            1)), Expression.EnvironmentInstance, other
                ];
            """;

        var expected =
            """
            var items =
                [
                    Expression.LitralInst(
                        IntegerEncoding.EncodeSignedInteger(
                            1)),
                    Expression.EnvironmentInstance, other
                ];
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_return_statement_simple_case_on_same_line()
    {
        var inputSyntaxText =
            """"
            return parseInt_specialized(param_1_0, param_1_1);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_return_statement_complex_case_on_new_line()
    {
        var inputSyntaxText =
            """"
            return PineValue.List([PineValue.List([CommonValues.Tag_name_value_Ok, local_003]), local_004]);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Adds_empty_line_between_blocks()
    {
        var inputSyntaxText =
            """"
            if (condition1)
            {
                DoSomething();
            } {
                DoSomethingElse();
            }
            while (running)
            {
                Process();
                }
            """";

        var expectedFormattedText =
            """"
            if (condition1)
            {
                DoSomething();
            }

            {
                DoSomethingElse();
            }

            while (running)
            {
                Process();
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Adds_empty_line_between_switch_cases()
    {
        var inputSyntaxText =
            """"
            switch (value)
            {
                case 1:
                    DoOne();
                    break;
                case 2:
                    DoTwo();
                    break;
                default:
                    DoDefault();
                    break;
            }
            """";

        var expectedFormattedText =
            """"
            switch (value)
            {
                case 1:
                    DoOne();
                    break;

                case 2:
                    DoTwo();
                    break;

                default:
                    DoDefault();
                    break;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_simple_if_block()
    {
        var inputSyntaxText =
            """"
            if(xyz) { DoSomething(); }
            """";

        var expectedFormattedText =
            """"
            if (xyz)
            {
                DoSomething();
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_if_else_blocks()
    {
        var inputSyntaxText =
            """"
            if(xyz) { DoSomething(); } else { DoSomethingElse(); }  
            """";

        var expectedFormattedText =
            """"
            if (xyz)
            {
                DoSomething();
            }
            else
            {
                DoSomethingElse();
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_if_else_blocks()
    {
        var inputSyntaxText =
            """"
            if (abc)
            {
            if(xyz) { DoSomething(); } else { DoSomethingElse(); }
            }
            else
            {
            if (abcd)
            {
                DoSomething();
            }
            else
            {
                DoSomethingElse();
            }
            }            
            """";

        var expectedFormattedText =
            """"
            if (abc)
            {
                if (xyz)
                {
                    DoSomething();
                }
                else
                {
                    DoSomethingElse();
                }
            }
            else
            {
                if (abcd)
                {
                    DoSomething();
                }
                else
                {
                    DoSomethingElse();
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_blocks()
    {
        var inputSyntaxText =
            """"
            if (condition1)
            {
                DoSomething();
            } {
                DoSomethingElse();

            if (abc)
            {
                DoSomething();
            }
            while (running)
            {
                Process();

                if(abcd)
                {
            DoSomethingElse();
                }
                }
            }
            
            """";

        var expectedFormattedText =
            """"
            if (condition1)
            {
                DoSomething();
            }

            {
                DoSomethingElse();

                if (abc)
                {
                    DoSomething();
                }

                while (running)
                {
                    Process();

                    if (abcd)
                    {
                        DoSomethingElse();
                    }
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_while_loop_with_collection_expressions()
    {
        var inputSyntaxText =
            """
            while (running)
            {
                var items = [GetItemFromDatabase(connectionString, [1, 2]), ProcessItem(currentItem)];
                while (items.Any())
                {
                    ProcessItems(items);
                    items = [GetNextBatch(query, [item.Id, item.Category]), ValidateItems(items)];
                }
            }
            """.Trim();

        var expectedFormattedText =
            """
            while (running)
            {
                var items = [GetItemFromDatabase(connectionString, [1, 2]), ProcessItem(currentItem)];

                while (items.Any())
                {
                    ProcessItems(items);
                    items = [GetNextBatch(query, [item.Id, item.Category]), ValidateItems(items)];
                }
            }
            """.Trim();

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_nested_foreach_loop_with_method_invocations_in_collections()
    {
        var inputSyntaxText =
            """
            foreach (var category in categories)
            {
                var results = [ProcessCategory(category, [option1, option2]), ValidateCategory(category)];
                foreach (var result in results)
                {
                    UpdateDatabase(connectionString, [result.Id, TransformResult(result, [param1, param2])]);
                }
            }
            """.Trim();

        var expectedFormattedText =
            """
            foreach (var category in categories)
            {
                var results = [ProcessCategory(category, [option1, option2]), ValidateCategory(category)];

                foreach (var result in results)
                {
                    UpdateDatabase(connectionString, [result.Id, TransformResult(result, [param1, param2])]);
                }
            }
            """.Trim();

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_deeply_nested_collection_with_multiple_method_invocations()
    {
        var inputSyntaxText =
            """
            var simpleNested = [ProcessData(GetRawData([source1, source2])), TransformData(inputData)];
            """.Trim();

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_while_loop_with_nested_collection_and_method_chain()
    {
        var inputSyntaxText =
            """"
            while (condition)
            {
                var processedItems = [item.Transform([config1, config2]), GetDefaultItem()];
                DoSomething(processedItems);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_indexer_setter_assignments()
    {
        var inputSyntaxText =
            """"
            void setup(Dictionary<string, object> dict)
            {
                dict[CommonReusedValues.List_9a1e26cb] =
                Dispatch_9a1e26cb;

                dict[CommonReusedValues.List_6a38b355] = Dispatch_6a38b355;

                dict[simple_key] = method_call(param1, param2);
            }
            """";

        var expectedFormattedText =
            """"
            void setup(Dictionary<string, object> dict)
            {
                dict[CommonReusedValues.List_9a1e26cb] =
                    Dispatch_9a1e26cb;

                dict[CommonReusedValues.List_6a38b355] = Dispatch_6a38b355;

                dict[simple_key] = method_call(param1, param2);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_file_scoped_namespace_with_two_empty_lines_before_class()
    {
        var inputSyntaxText =
            """"
            namespace MyNamespace;
            public class MyClass
            {
                public int MyField;
            }
            """";

        var expectedFormattedText =
            """"
            namespace MyNamespace;

            public class MyClass
            {
                public int MyField;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: false);
    }


    [Fact]
    public void Formats_using_directives_with_static_usings_separated()
    {
        var inputSyntaxText =
            """"
            using Zebra;
            using static System.Math;
            using System.Collections.Generic;
            using static System.Console;
            using Apple;
            namespace MyNamespace;
            public class MyClass
            {
            }
            """";

        var expectedFormattedText =
            """"
            using Apple;
            using System.Collections.Generic;
            using Zebra;

            using static System.Console;
            using static System.Math;

            namespace MyNamespace;

            public class MyClass
            {
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: false);
    }


    [Fact]
    public void Formats_using_directives_followed_by_namespace_with_two_empty_lines()
    {
        var inputSyntaxText =
            """"
            using System;
            using System.Linq;
            namespace MyNamespace
            {
                public class MyClass
                {
                }
            }
            """";

        var expectedFormattedText =
            """"
            using System;
            using System.Linq;

            namespace MyNamespace
            {
                public class MyClass
                {
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: false);
    }


    [Fact]
    public void Sorts_using_directives_case_insensitive()
    {
        var inputSyntaxText =
            """"
            using Pine.Core.IO;
            using Pine.Core.Http;
            using Pine.Core.Interpreter.IntermediateVM;
            namespace MyNamespace;
            public class MyClass
            {
            }
            """";

        var expectedFormattedText =
            """"
            using Pine.Core.Http;
            using Pine.Core.Interpreter.IntermediateVM;
            using Pine.Core.IO;

            namespace MyNamespace;

            public class MyClass
            {
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: false);
    }


    [Fact]
    public void Formats_multiline_named_argument_layout()
    {
        var inputSyntaxText =
            """"
            KernelFunctionFused.TakeLast(
                takeCountValue: Global_Anonymous.zzz_anon_627f403e_dca18c16(
                    KernelFunction.length(local_000),
                    local_000),
                argument: local_000);
            """";

        var expected =
            """
            KernelFunctionFused.TakeLast(
                takeCountValue:
                Global_Anonymous.zzz_anon_627f403e_dca18c16(
                    KernelFunction.length(local_000),
                    local_000),
                argument: local_000);
            """;

        AssertFormattedSyntax(inputSyntaxText, expected, scriptMode: true);
    }


    [Fact]
    public void Preserves_single_line_declarations_without_blank_line()
    {
        var inputSyntaxText =
            """"
            void method_name()
            {
                var a = 1;
                var b = 2;
                var c = 3;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Indentation_depends_only_on_content_not_on_existing_indent()
    {
        var inputSyntaxText =
            """"
            if (condition)
            {
                        DoSomething();
                                    DoSomethingElse();
            }
            """";

        var expectedFormattedText =
            """"
            if (condition)
            {
                DoSomething();
                DoSomethingElse();
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Preserves_single_line_comments_in_method_body()
    {
        var inputSyntaxText =
            """"
            void method_name()
            {
                // This is a comment about x
                var x = 1;
                // This is a comment about y
                var y = 2;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_multi_line_comments_in_method_body()
    {
        var inputSyntaxText =
            """"
            void method_name()
            {
                /* This is a
                   multi-line comment */
                var x = 1;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_trailing_single_line_comment()
    {
        var inputSyntaxText =
            """"
            void method_name()
            {
                var x = 1; // inline comment
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_xml_doc_comments_on_class()
    {
        var inputSyntaxText =
            """"
            /// <summary>
            /// This is a doc comment on the class.
            /// </summary>
            class MyClass
            {
                public int MyField;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_xml_doc_comments_on_method()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                /// <summary>
                /// This is a doc comment on the method.
                /// </summary>
                /// <param name="x">The parameter.</param>
                /// <returns>The result.</returns>
                int MyMethod(int x)
                {
                    return x;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_xml_doc_comments_on_file_scoped_class()
    {
        var inputSyntaxText =
            """"
            using System;

            namespace MyNamespace;

            /// <summary>
            /// This is a doc comment on the class.
            /// </summary>
            public class MyClass
            {
                /// <summary>
                /// This is a doc comment on the method.
                /// </summary>
                public int MyMethod()
                {
                    return 1;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_method_with_tuple_return_type_and_single_param_on_new_line()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public static (ReadOnlyMemory<byte> hashBytes, int encodingBytesLength)
                    ComputeHashForValue(
                    PineValue value)
                {
                    using var stream = new System.IO.MemoryStream();

                    ValueEncodingFlatDeterministic.Encode(stream, value);

                    var encodingBytes = stream.ToArray();

                    var hashBytes = SHA256.HashData(encodingBytes);

                    return (hashBytes, encodingBytes.Length);
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Aligns_indentation_in_multiline_invocation()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
               public void MyMethod()
               {
                  var hash =
                       PineValueHashTree.ComputeHash(
                           pineValue,
                              delegateGetHashOfComponent: TryGetCached,
                            reportComputedHash: RecordComputed);
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    var hash =
                        PineValueHashTree.ComputeHash(
                            pineValue,
                            delegateGetHashOfComponent: TryGetCached,
                            reportComputedHash: RecordComputed);
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Consolidates_spaces_in_else_if()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    if (charSpaceIndex is 0)
                    {
                        if (currentByte is 32)
                        {
                            charSpaceIndex = i;
                        }
                    }
                    else   if  (currentByte is 0)
                    {
                        charNullIndex = i;
                        break;
                    }
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    if (charSpaceIndex is 0)
                    {
                        if (currentByte is 32)
                        {
                            charSpaceIndex = i;
                        }
                    }
                    else if (currentByte is 0)
                    {
                        charNullIndex = i;
                        break;
                    }
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Consolidates_indentation_in_switch_block()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    switch(node)
                    {
                       case   PineValue.BlobValue:
                          stack.Push((node, true));
                          break;

                        case PineValue.ListValue listValue:
                              stack.Push((node, true));

                           var itemsSpan = listValue.Items.Span;

                            for(var i = itemsSpan.Length - 1; i >= 0; i--)
                            {
                                  stack.Push((itemsSpan[i], false)  );
                            }

                            break;

                       default :
                            throw new NotImplementedException(
                                  "Not implemented for value type: " + node.GetType().FullName);
                    }
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    switch (node)
                    {
                        case PineValue.BlobValue:
                            stack.Push((node, true));
                            break;
            
                        case PineValue.ListValue listValue:
                            stack.Push((node, true));
            
                            var itemsSpan = listValue.Items.Span;
            
                            for (var i = itemsSpan.Length - 1; i >= 0; i--)
                            {
                                stack.Push((itemsSpan[i], false));
                            }
            
                            break;
            
                        default:
                            throw new NotImplementedException(
                                "Not implemented for value type: " + node.GetType().FullName);
                    }
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_single_line_invocation_and_assignment()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    if (!computedHashes.TryGetValue(child, out var childHash))
                    {
                        throw new InvalidOperationException("Missing hash for child value.");
                    }

                    elementHashes[i] = childHash;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_various_single_line_statements_and_expressions()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public void MyMethod()
                {
                    var asciiStringUpToFirstSpace =
                        System.Text.Encoding.ASCII.GetString(serializedValue.Span[..charSpaceIndex]);

                    var asciiStringDigits =
                        System.Text.Encoding.ASCII.GetString(
                            serializedValue.Span[(charSpaceIndex + 1)..charNullIndex]);

                    if (loadResult.IsOkOrNull() is not { } ok)
                        throw new Exception("Unexpected result: " + loadResult);

                    if (ComputeHash(pineValue).Span.SequenceEqual(hash.Span))
                        return pineValue;

                    if (asciiStringUpToFirstSpace is "blob")
                    {
                        var expectedCount = serializedValue.Length - charNullIndex - 1;

                        var count = int.Parse(asciiStringDigits);

                        if (count != expectedCount)
                            return "Unexpected count: got " + count + ", but I expected " + expectedCount;

                        return PineValue.Blob(serializedValue[(charNullIndex + 1)..]);
                    }
                }


                public static ReadOnlyMemory<byte> ComputeHashSorted(FileTree treeNode) =>
                    ComputeHashNotSorted(FileTree.Sort(treeNode));


                public ReadOnlyMemory<byte> GetHash(PineValue pineValue) =>
                    GetHash(pineValue, shouldCache: _ => true);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_record_declaration_members()
    {
        var inputSyntaxText =
            """"
            internal readonly record struct HashComputationResult(
                ReadOnlyMemory<byte> RootHash,
                ReadOnlyMemory<byte> RootSerialization,
                IReadOnlyCollection<PineValue> RootDependencies);


            public record CacheByFileName(IFileStore FileStore)
            {
                public ReadOnlyMemory<byte> GetOrUpdate(string fileName, Func<ReadOnlyMemory<byte>> getNew) =>
                    GetOrTryAdd(fileName, () => getNew())!.Value;


                public ReadOnlyMemory<byte>? GetOrTryAdd(string fileName, Func<ReadOnlyMemory<byte>?> tryBuild)
                {
                    var entryPath = ImmutableList.Create(fileName);

                    var fromCache = FileStore.GetFileContent(entryPath);

                    if (fromCache is not null)
                        return fromCache;

                    var file = tryBuild();

                    if (file.HasValue)
                    {
                        FileStore.SetFileContent(entryPath, file.Value.ToArray());
                    }

                    return file;
                }


                public record InnerR(
                    int A,
                    int B)
                {
                    public int Sum(
                        int x,
                        int y)
                    {
                        return A + B + x + y;
                    }
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Preserves_interface_declaration_members()
    {
        var inputSyntaxText =
            """"
            public interface IConsole
            {
                void WriteLine(string text) =>
                    WriteLine(text, TextColor.Default);


                void WriteLine(string text, TextColor color) =>
                    Write(text + "\n", color);


                void Write(string text, TextColor color) =>
                    Write([(text, color)]);


                void Write(IReadOnlyList<(string text, TextColor color)> coloredTexts);


                public record struct ColoredText(string text, TextColor color);


                public enum TextColor
                {
                    Default,
                    Green,
                    Red
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Preserves_try_catch_block()
    {
        var inputSyntaxText =
            """"
            try
            {
                var json = JsonSerializer.Deserialize(lineText, EchoJsonSerializerContext.Default.JsonElement);

                Console.WriteLine(JsonSerializer.Serialize(json, EchoJsonSerializerContext.Default.JsonElement) + "\n");
            }
            catch (Exception ex)
            {
                Console.Error.WriteLine("Failed with runtime exception:\n" + ex);
                return 1;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_lambda_in_invocation_argument()
    {
        var inputSyntaxText =
            """"
            echoJsonCommand.SetHandler(
                () =>
                {
                    EchoJson.EchoJsonLoop();
                });
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_class_parameters()
    {
        var inputSyntaxText =
            """"
            public class FormatCSharpSyntaxRewriter(
                char indentChar,
                int indentCharsPerLevel)
                : CSharpSyntaxRewriter
            {
                public FormatCSharpSyntaxRewriter()
                    : this(
                          indentChar: ' ',
                          indentCharsPerLevel: 4)
                {
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Preserves_pipeline_with_lambda()
    {
        var inputSyntaxText =
            """"
            var reformattedArgs =
                node.Arguments
                .Select((argumentSyntax, index) =>
                {
                    var trailingComments = StripWhitespaceTrivia(argumentSyntax.GetTrailingTrivia());

                    if (index is 0)
                        return argumentSyntax.WithLeadingTrivia().WithTrailingTrivia(trailingComments);
                    else
                        return argumentSyntax.WithLeadingTrivia(s_singleSpace).WithTrailingTrivia(trailingComments);

                    return
                        element
                        .WithLeadingTrivia(leadingTrivia)
                        .WithTrailingTrivia(trailingComments);
                }).ToList();

            var reformattedMultiLineArgs =
                node.Arguments
                .Select((argumentSyntax, index) =>
                {
                    var originalArg = originalNode.Arguments[index];
                    var trailingComments = StripWhitespaceTrivia(originalArg.GetTrailingTrivia());
            
                    // Preserve leading comments on the argument, with LineFeed prefix for multi-line layout
                    var leadingTrivia =
                        HasPreservableTrivia(originalArg.GetLeadingTrivia())
                        ?
                        new SyntaxTriviaList(SyntaxFactory.LineFeed)
                        .AddRange(BuildLeadingTriviaPreservingComments(
                            originalArg.GetLeadingTrivia(),
                            argumentIndentationTrivia))
                        :
                        new SyntaxTriviaList(SyntaxFactory.LineFeed, argumentIndentationTrivia);
            
                    return
                        argumentSyntax
                        .WithLeadingTrivia(leadingTrivia)
                        .WithTrailingTrivia(trailingComments);
                }).ToList();
            
            """";

        AssertFormattingIsStable(inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_pipeline_with_multiple_invocations_and_named_arguments()
    {
        var inputSyntaxText =
            """"
            var responseSlice =
                responseChunk
                .PadRight(totalWidth: expectedChunk.Length, ' ')
                .Substring(startIndex: sliceStartIndex, length: sliceLength);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_empty_lines_between_comments()
    {
        var inputSyntaxText =
            """"
            class MyClass
                : IMyInterface
            {
                void Method() =>
                    DoSomething();


                // This is a comment.
                // Another comment.

                /// <inheritdoc/>
                void MyMethod()
                {
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_comments_after_return_statement()
    {
        var inputSyntaxText =
            """"
            void A()
            {
                return; // This is a comment after a return statement.
            }


            void B()
            {
                return; /* This is a comment after a return statement. */
            }


            int C()
            {
                return 13;
                // This is a comment after a return statement.
            }

            
            int D()
            {
                return 17;

                // This is a comment after a return statement.
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_switch_expression_in_initializer()
    {
        var inputSyntaxText =
            """"
            System.Console.ForegroundColor =
               color   switch
               {
                    IConsole.TextColor.Default =>
                        InitialForegroundColor,
                    IConsole.TextColor.Green => System.ConsoleColor.Green,
                    IConsole.TextColor.Red => System.ConsoleColor.Red,
                    _ => throw new System.NotImplementedException(),
               };
            """";

        var expectedSyntaxText =
            """"
            System.Console.ForegroundColor =
                color switch
                {
                    IConsole.TextColor.Default =>
                    InitialForegroundColor,

                    IConsole.TextColor.Green => System.ConsoleColor.Green,
                    IConsole.TextColor.Red => System.ConsoleColor.Red,

                    _ =>
                    throw new System.NotImplementedException(),
                };
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_conditional_in_arrow_body_expression()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                private static ReadOnlyMemory<byte> CountEncoding(uint count) =>
                    count < s_preencodedCounts.Length
                        ? s_preencodedCounts[(int)count]
                        : System.Text.Encoding.ASCII.GetBytes(count.ToString());
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                private static ReadOnlyMemory<byte> CountEncoding(uint count) =>
                    count < s_preencodedCounts.Length
                    ?
                    s_preencodedCounts[(int)count]
                    :
                    System.Text.Encoding.ASCII.GetBytes(count.ToString());
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_single_line_and_multi_line_lists()
    {
        var inputSyntaxText =
            """"
            int[] alfa =
                [1, 2,
                3];

            var beta =
                func(1, 2, 3);

            var gamma =
                func(1, 2,
                3);

            """";

        var expectedSyntaxText =
            """"
            int[] alfa =
                [
                1, 2,
                3
                ];

            var beta =
                func(1, 2, 3);

            var gamma =
                func(
                    1,
                    2,
                    3);

            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_initializer_multi_line_containing_object_initializer()
    {
        var inputSyntaxText =
            """"
            var mutatedDict = new Dictionary<string, PineValue>
            {
                [expectedInCompilerKey] =
                PineValue.List(
                    [
                        .. source.ValuesExpectedInCompilerBlobs
                        .Cast<PineValue>(),
                        .. source.ValuesExpectedInCompilerLists
                    ])
            };

            """";

        var expectedSyntaxText =
            """"
            var mutatedDict =
                new Dictionary<string, PineValue>
                {
                    [expectedInCompilerKey] =
                    PineValue.List(
                        [
                            .. source.ValuesExpectedInCompilerBlobs
                            .Cast<PineValue>(),
                            .. source.ValuesExpectedInCompilerLists
                        ])
                };

            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_indentation_in_pipeline()
    {
        var inputSyntaxText =
            """"
            normalizedParam =
                normalizedParam
            .WithIdentifier(normalizedParam.Identifier.WithLeadingTrivia());

            """";

        var expectedSyntaxText =
            """"
            normalizedParam =
                normalizedParam
                .WithIdentifier(normalizedParam.Identifier.WithLeadingTrivia());

            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_indentation_in_local_method_and_pipeline()
    {
        var inputSyntaxText =
            """"
            void M()
            {
                LocalDeclarationStatementSyntax ParamDeclarationStatement(IReadOnlyList<int> paramPath)
                {
                    var localName = paramToLocalMap[paramPath];

                    var (declType, initExpr) = ParamDeclarationInitExpr(paramPath);

                    return
                        SyntaxFactory.LocalDeclarationStatement(
                            SyntaxFactory.VariableDeclaration(
                                CompileTypeSyntax.TypeSyntaxFromType(declType, declarationSyntaxContext))
                            .WithVariables(
                                SyntaxFactory.SingletonSeparatedList(
                                    SyntaxFactory.VariableDeclarator(
                                        SyntaxFactory.Identifier(localName))
                                    .WithInitializer(
                                        SyntaxFactory.EqualsValueClause(
                                            initExpr)))));
                }
            }

            return
                classDeclarations
                .ToFrozenDictionary(
                    cd => FilePathFromClassDeclaration(cd.declSyntax, [.. namespacePrefix, .. cd.namespaces]),
                    cd =>
                    (ReadOnlyMemory<byte>)
                    Encoding.UTF8.GetBytes(
                        BuildCompilationUnitSyntax(
                            cd.declSyntax,
                            staticProgram.DeclarationSyntaxContext,
                            [.. namespacePrefix, .. cd.namespaces]).ToFullString())
                    .AsMemory(),
                    comparer:
                    EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());

            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Switches_argument_list_exceeding_length_to_multi_line()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    func("123456789", "123456789", "123456789", "123456789", "123456789", 123456789, "123456789", "123456789", decl_name);
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    func(
                        "123456789",
                        "123456789",
                        "123456789",
                        "123456789",
                        "123456789",
                        123456789,
                        "123456789",
                        "123456789",
                        decl_name);
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Breaks_initializer_to_new_line_when_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    var very_long_variable_name_that_exceeds_the_maximum_line_length_limit = CreateWithVeryLongMethodName("alpha", "bravo", "charlie");
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    var very_long_variable_name_that_exceeds_the_maximum_line_length_limit =
                        CreateWithVeryLongMethodName("alpha", "bravo", "charlie");
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Separates_type_declarations_by_two_empty_lines()
    {
        var inputSyntaxText =
            """"
            class FirstClass
            {
                public int Field;
            }
            class SecondClass
            {
                public int Field;
            }
            """";

        var expectedSyntaxText =
            """"
            class FirstClass
            {
                public int Field;
            }

            class SecondClass
            {
                public int Field;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Breaks_expression_body_to_new_line_when_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                public ReadOnlyMemory<byte> GetVeryLongMethodNameForHashComputation(PineValue pineValue) => ComputeHashWithLongMethodName(pineValue);
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                public ReadOnlyMemory<byte> GetVeryLongMethodNameForHashComputation(PineValue pineValue) =>
                    ComputeHashWithLongMethodName(pineValue);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Breaks_member_access_dot_to_new_line_when_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    SomeObject.GetItemsFromDatabaseWithAVeryLongMethodName(connectionString).TransformAllResultsWithAnotherVeryLongName(parameters);
                }
            }
            """";

        var expectedSyntaxText =
            """"
            class MyClass
            {
                void M()
                {
                    SomeObject.GetItemsFromDatabaseWithAVeryLongMethodName(connectionString)
                        .TransformAllResultsWithAnotherVeryLongName(parameters);
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Breaks_switch_arm_expression_to_new_line_when_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            var result = value switch
            {
                SomeVeryLongPatternName => SomeVeryLongMethodCallName(parameterAlpha, parameterBravo, parameterCharlie, parameterDelta),

                _ => throw new System.NotImplementedException()
            };
            """";

        var expectedSyntaxText =
            """"
            var result =
                value switch
                {
                    SomeVeryLongPatternName =>
                    SomeVeryLongMethodCallName(parameterAlpha, parameterBravo, parameterCharlie, parameterDelta),

                    _ =>
                    throw new System.NotImplementedException()
                };
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_return_statement_multi_line_expression_on_new_line()
    {
        var inputSyntaxText =
            """"
            string method_declaration()
            {
                return SomeFunction(
                    arg1,
                    arg2);
            }
            """";

        var expectedFormattedText =
            """"
            string method_declaration()
            {
                return
                    SomeFunction(
                        arg1,
                        arg2);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedFormattedText, scriptMode: true);
    }


    [Fact]
    public void Formats_multi_line_conditional_with_tokens_on_own_lines()
    {
        var inputSyntaxText =
            """"
            var x = condition
                ? trueValue
                : falseValue;
            """";

        var expectedSyntaxText =
            """"
            var x =
                condition
                ?
                trueValue
                :
                falseValue;
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_conditional_expression_when_line_exceeds_maximum_length()
    {
        var inputSyntaxText =
            """"
            var alfa = someConditionCheckingExpression.IsTrue ? firstAlternativeValueExpressionResult : secondAlternativeValueExpressionResult;
            """";

        var expectedSyntaxText =
            """"
            var alfa =
                someConditionCheckingExpression.IsTrue
                ?
                firstAlternativeValueExpressionResult
                :
                secondAlternativeValueExpressionResult;
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_lambda_block_in_invocation()
    {
        var inputSyntaxText =
            """"
            var filteredDecls =
                declarations.Where(d =>
                {
                    var variable = d.Declaration.Variables.FirstOrDefault();
                    return variable is not null && mutatedUsed.Contains(variable.Identifier.ValueText);
                }).ToImmutableArray();
            """";

        var expectedSyntaxText =
            """"
            var filteredDecls =
                declarations.Where(
                    d =>
                    {
                        var variable = d.Declaration.Variables.FirstOrDefault();
                        return variable is not null && mutatedUsed.Contains(variable.Identifier.ValueText);
                    }).ToImmutableArray();
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_anonymous_method_block_in_invocation()
    {
        var inputSyntaxText =
            """"
            List<nint> windowHandles = new();

            EnumWindows(delegate(nint wnd, nint param) {
                windowHandles.Add(wnd);

                // Return true to iterate all windows.
                return true;
            }, nint.Zero);
            """";

        var expectedSyntaxText =
            """"
            List<nint> windowHandles = new();

            EnumWindows(
                delegate (nint wnd, nint param)
                {
                    windowHandles.Add(wnd);

                    // Return true to iterate all windows.
                    return true;
                },
                nint.Zero);
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_named_anonymous_method_argument_without_losing_brace_comment()
    {
        var inputSyntaxText =
            """"
            Register(callback: delegate { // No parameter list.
                Run();
            });
            """";

        var expectedSyntaxText =
            """"
            Register(
                callback:
                delegate
                { // No parameter list.
                    Run();
                });
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Stable_conditional_expression_inside_lambda_argument()
    {
        // Reproduces NameMapper.cs instability: conditional expression inside a lambda
        // argument gets different indentation between first and second format passes.
        var inputSyntaxText =
            """"
            namespace MyNamespace;

            public class MyClass
            {
                public static string MapNames(
                    string file,
                    Func<string, string> mapFunc) => file;


                public static string MapNames(
                    string file,
                    Dictionary<string, string> namesMap)
                {
                    return MapNames(file, originalName =>
                        namesMap.TryGetValue(originalName, out var mappedName)
                        ? mappedName
                        : originalName);
                }
            }
            """";

        AssertFormattingIsStable(inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_lambda_block_body_inside_return_argument()
    {
        // Reproduces CodeAnalysis.cs instability: lambda with block body inside
        // a return statement's argument list gets different indentation.
        var inputSyntaxText =
            """"
            namespace MyNamespace;

            public class MyClass
            {
                public static string Process(string input)
                {
                    return Transform(input, path =>
                    {
                        if (path.Length > 10)
                        {
                            return null;
                        }

                        return "default";
                    });
                }


                public static string Transform(string s, Func<string, string> f) => s;
            }
            """";

        AssertFormattingIsStable(inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_catch_clause_with_empty_block()
    {
        // Reproduces CommonMappings.cs instability: catch clause formatting
        // with trailing whitespace before opening brace.
        var inputSyntaxText =
            """"
            void M()
            {
                try
                {
                    DoSomething();
                }
                catch
                {
                }

                if (true)
                    return;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Stable_multiline_comment_followed_by_doc_comment()
    {
        // Reproduces FileEvent.cs instability: blank line between multiline comment
        // and doc comment is lost or changed between format passes.
        var inputSyntaxText =
            """"
            namespace MyNamespace;

            /**
             * A file event.
            interface FileEvent
            {
                uri: string;
            }
             */

            /// <summary>
            /// Represents a file event.
            /// </summary>
            public record FileEvent(
                string Uri);
            """";

        AssertFormattingIsStable(inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_switch_expression_keyword_whitespace()
    {
        // Reproduces formatter instability: trailing whitespace
        // before 'switch' keyword is inconsistent between format passes.
        var inputSyntaxText =
            """"
            string M(string kind)
            {
                var result = kind switch
                {
                    "a" => "alpha",
                    "b" => "beta",
                    _ => null,
                };

                return result;
            }
            """";

        AssertFormattingIsStable(inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Stable_collection_inside_argument_list()
    {
        // Reproduces FunctionValueBuilder.cs / EncodeAsElmValue.cs instability: collection
        // expression inside argument list stays single-line on first format but breaks to
        // multi-line on second format due to indentation changes.
        var inputSyntaxText =
            """"
            namespace MyNamespace;

            public class MyClass
            {
                public static object Build(string tag, object[] args)
                {
                    return
                        CreateInstance(
                            [CreateInstance([LiteralTag(tag), ..args.Select(a => Encode(a))])]);
                }


                public static object CreateInstance(object[] items) => items;


                public static object LiteralTag(string tag) => tag;


                public static object Encode(object a) => a;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_parameter_list_near_line_length_limit()
    {
        // Reproduces EnumerableExtensions.cs instability: parameter list just under
        // MaximumLineLength stays single-line first but breaks on second pass.
        var inputSyntaxText =
            """"
            namespace MyNamespace;

            public static class Extensions
            {
                public static IEnumerable<string> OrderByNatural(this IEnumerable<string> items, StringComparer? cmp = null) =>
                    items.OrderBy(s => s, cmp);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Stable_trailing_comment_before_closing_brace()
    {
        // Regression test for the oscillation bug described in FormattingTestPerformanceAnalysis.md:
        // A trailing // comment on the last statement before a closing brace used to cause
        // FormatSinglePass to never converge. The fix (filtering LineFeeds from StripWhitespace
        // output in FormatStatementList) ensures that the trailing comment produces exactly
        // one LineFeed, preventing the double-LineFeed that triggered the oscillation.
        var inputSyntaxText =
            """"
            namespace N;

            class C
            {
                void M()
                {
                    if (x < 0)
                    {
                        x = -x; // negate
                    }

                    return;
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }


    [Fact]
    public void Collection_expression_single_line_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            return
                PineValue.List([
                    CommonReusedValues.Blob_Str_String,
                    PineValue.List([KernelFunctionFused.TakeAndSkip(skipCountValue: Global_Anonymous.zzz_anon_7b433b8b_d4fe90b2(CommonReusedValues.Blob_Int_0, local_000), takeCountValue: Global_Anonymous.zzz_anon_627f403e_dca18c16(KernelFunction.length(local_000), local_000), argument: local_000)])
                ]);
            """";

        var expectedSyntaxText =
            """"
            return
                PineValue.List(
                    [
                    CommonReusedValues.Blob_Str_String,
                    PineValue.List(
                        [
                        KernelFunctionFused.TakeAndSkip(
                            skipCountValue: Global_Anonymous.zzz_anon_7b433b8b_d4fe90b2(CommonReusedValues.Blob_Int_0, local_000),
                            takeCountValue: Global_Anonymous.zzz_anon_627f403e_dca18c16(KernelFunction.length(local_000), local_000),
                            argument: local_000)
                        ])
                    ]);
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Formats_initializer_on_new_line_in_object_creation()
    {
        var inputSyntaxText =
            """"
            var versionOption = new Option<bool>("-v")
            {
                Description = "Show version information"
            };
            """";

        var expectedSyntaxText =
            """"
            var versionOption =
                new Option<bool>("-v")
                {
                    Description = "Show version information"
                };
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Formats_object_initializer_after_multiline_constructor_arguments_stably()
    {
        var input =
            """
            var x = new C(
                1)
                { P = 2 };
            """;

        var expected =
            """
            var x =
                new C(
                    1)
                {
                    P = 2
                };
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Formats_implicit_object_initializer_after_multiline_constructor_arguments_stably()
    {
        var input =
            """
            C x = new(
                1)
                { P = 2 };
            """;

        var expected =
            """
            C x =
                new(
                    1)
                {
                    P = 2
                };
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Preserves_comment_before_object_initializer_after_constructor_arguments()
    {
        var input =
            """
            var x = new C(
                1)
                // keep
                { P = 2 };
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Formats_argument_list_containing_lambda_containing_try_catch_block()
    {
        var inputSyntaxText =
            """"
            Parallel.ForEach(files, (filePath) =>
            {
                try
                {
                    var originalContent = File.ReadAllText(filePath);
                    var result = formatFile(originalContent);

                    switch (result)
                    {
                        case FormatFileResult.Error errorResult:
                            parseErrors.Add((filePath, errorResult.ErrorText));
                            break;

                        case FormatFileResult.Stable:
                            alreadyFormatted.Add(filePath);
                            break;

                        case FormatFileResult.Changed changedResult:
                            needsFormatting.Add((filePath, changedResult.FormattedText));
                            break;
                    }
                }
                catch (Exception ex)
                {
                    parseErrors.Add((filePath, ex.Message));
                }
            });
            """";

        var expectedSyntaxText =
            """"
            Parallel.ForEach(
                files,
                (filePath) =>
                {
                    try
                    {
                        var originalContent = File.ReadAllText(filePath);
                        var result = formatFile(originalContent);

                        switch (result)
                        {
                            case FormatFileResult.Error errorResult:
                                parseErrors.Add((filePath, errorResult.ErrorText));
                                break;

                            case FormatFileResult.Stable:
                                alreadyFormatted.Add(filePath);
                                break;

                            case FormatFileResult.Changed changedResult:
                                needsFormatting.Add((filePath, changedResult.FormattedText));
                                break;
                        }
                    }
                    catch (Exception ex)
                    {
                        parseErrors.Add((filePath, ex.Message));
                    }
                });
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Preserves_record_constructor_empty_single_line()
    {
        var inputSyntaxText =
            """"
            public abstract record FormatFileResult
            {
                private FormatFileResult() { }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }


    [Fact]
    public void Switches_argument_list_containing_multi_line_argument_to_multi_line()
    {
        var inputSyntaxText =
            """"
            decl =
                alfa(beta(
                    gamma(delta(a, b))));
            """";

        var expectedSyntaxText =
            """"
            decl =
                alfa(
                    beta(
                        gamma(delta(a, b))));
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Formats_member_declarations_containing_collections()
    {
        var inputSyntaxText =
            """"
            public static class MyClass
            {
                public static readonly PineValue List_Single_List_Single_List_c6f65d71 =
                    PineValue.List([List_Single_List_c6f65d71]);

                public static readonly PineValue List_13572e94 = PineValue.List([Blob_Str_List, List_Single_List_Single_List_c6f65d71]);

                public static readonly PineValue List_Single_List_Single_List_c6f65d71 =
                    PineValue.List([List_Single_List_c6f65d71]);

                public static readonly PineValue List_f3328233 =
                    PineValue.List([List_976730e9, List_b43468c9, List_4af1f0ec, List_2a07a877]);
            }
            """";

        var expectedSyntaxText =
            """"
            public static class MyClass
            {
                public static readonly PineValue List_Single_List_Single_List_c6f65d71 =
                    PineValue.List([List_Single_List_c6f65d71]);

                public static readonly PineValue List_13572e94 =
                    PineValue.List([Blob_Str_List, List_Single_List_Single_List_c6f65d71]);

                public static readonly PineValue List_Single_List_Single_List_c6f65d71 =
                    PineValue.List([List_Single_List_c6f65d71]);

                public static readonly PineValue List_f3328233 =
                    PineValue.List([List_976730e9, List_b43468c9, List_4af1f0ec, List_2a07a877]);
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: false);
    }

    [Fact]
    public void Formats_nested_infix_operator_and_conditionals_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            if ((local_001 == PineKernelValues.TrueValue ? false : true) == (local_003 == PineKernelValues.TrueValue ? false : true))
            {
                return local_008;
            }
            """";

        var expectedSyntaxText =
            """"
            if ((local_001 == PineKernelValues.TrueValue ? false : true) ==
                (local_003 == PineKernelValues.TrueValue ? false : true))
            {
                return local_008;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: false);
    }

    [Fact]
    public void Formats_named_argument_on_line_exceeding_length_limit()
    {
        var inputSyntaxText =
            """"
            return
                KernelFunctionFused.ListPrependItem(
                    itemToPrepend: CommonReusedValues.Blob_Char_hyphen,
                    notItemToPrepend: Global_Anonymous.zzz_anon_12af8dcc_24a48553(KernelFunction.negate(param_1_0), someother(param_1_0)));
            """";

        var expectedSyntaxText =
            """"
            return
                KernelFunctionFused.ListPrependItem(
                    itemToPrepend: CommonReusedValues.Blob_Char_hyphen,
                    notItemToPrepend:
                    Global_Anonymous.zzz_anon_12af8dcc_24a48553(KernelFunction.negate(param_1_0), someother(param_1_0)));
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: false);
    }

    [Fact]
    public void Formats_if_condition_exceeding_line_length_and_nested_condition()
    {
        var inputSyntaxText =
            """"
            if ((local_002 == PineKernelValues.TrueValue) && (CommonReusedValues.Blob_Str_Elm_Float == PineValueExtension.ValueFromPathOrEmptyList(param_1_0, [0])))
            {
                PineValue local_003 = PineValueExtension.ValueFromPathOrEmptyList(param_1_0, [1]);
                PineValue local_004 = PineValueExtension.ValueFromPathOrEmptyList(param_1_1, [1]);

                if (KernelFunctionSpecialized.int_mul(
                    PineValueExtension.ValueFromPathOrEmptyList(local_003, [0]),
                    PineValueExtension.ValueFromPathOrEmptyList(local_004, [1])) == KernelFunctionSpecialized.int_mul(
                    PineValueExtension.ValueFromPathOrEmptyList(local_004, [0]),
                    PineValueExtension.ValueFromPathOrEmptyList(local_003, [1])))
                {
                    return CommonReusedValues.List_ac855cb8;
                }

                if (KernelFunctionSpecialized.int_is_sorted_asc_as_boolean(
                    KernelFunctionSpecialized.int_mul(
                        PineValueExtension.ValueFromPathOrEmptyList(local_003, [0]),
                        PineValueExtension.ValueFromPathOrEmptyList(local_004, [1])),
                    KernelFunctionSpecialized.int_mul(
                        PineValueExtension.ValueFromPathOrEmptyList(local_004, [0]),
                        PineValueExtension.ValueFromPathOrEmptyList(local_003, [1]))))
                {
                    return CommonReusedValues.List_af0e3cad;
                }

                return CommonReusedValues.List_50724673;
            }
            """";

        var expectedSyntaxText =
            """"
            if ((local_002 == PineKernelValues.TrueValue) &&
                (CommonReusedValues.Blob_Str_Elm_Float == PineValueExtension.ValueFromPathOrEmptyList(param_1_0, [0])))
            {
                PineValue local_003 = PineValueExtension.ValueFromPathOrEmptyList(param_1_0, [1]);
                PineValue local_004 = PineValueExtension.ValueFromPathOrEmptyList(param_1_1, [1]);

                if (KernelFunctionSpecialized.int_mul(
                    PineValueExtension.ValueFromPathOrEmptyList(local_003, [0]),
                    PineValueExtension.ValueFromPathOrEmptyList(local_004, [1])) ==
                    KernelFunctionSpecialized.int_mul(
                        PineValueExtension.ValueFromPathOrEmptyList(local_004, [0]),
                        PineValueExtension.ValueFromPathOrEmptyList(local_003, [1])))
                {
                    return CommonReusedValues.List_ac855cb8;
                }

                if (KernelFunctionSpecialized.int_is_sorted_asc_as_boolean(
                    KernelFunctionSpecialized.int_mul(
                        PineValueExtension.ValueFromPathOrEmptyList(local_003, [0]),
                        PineValueExtension.ValueFromPathOrEmptyList(local_004, [1])),
                    KernelFunctionSpecialized.int_mul(
                        PineValueExtension.ValueFromPathOrEmptyList(local_004, [0]),
                        PineValueExtension.ValueFromPathOrEmptyList(local_003, [1]))))
                {
                    return CommonReusedValues.List_af0e3cad;
                }

                return CommonReusedValues.List_50724673;
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: false);
    }

    [Fact]
    public void Formats_boolean_operation_chain_exceeding_line_length()
    {
        var inputSyntaxText =
            """"
            var putOnNewLine = node.Expression is ThrowExpressionSyntax || SpansMultipleLines(node) || node.Pattern is DiscardPatternSyntax || node.Pattern is DeclarationPatternSyntax;
            """";

        var expectedSyntaxText =
            """"
            var putOnNewLine =
                node.Expression is ThrowExpressionSyntax || SpansMultipleLines(node) || node.Pattern is DiscardPatternSyntax ||
                node.Pattern is DeclarationPatternSyntax;
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Formats_boolean_operation_chain_containing_comment()
    {
        var inputSyntaxText =
            """"
            var needsBlank = NeedBlankBetweenStatements(stmts[i - 1], orig)
                // Also check formatted versions: formatting may break a single-line
                || SpansMultipleLines(result[i - 1].ToFullString().Trim())
                || SpansMultipleLines(fmt.ToFullString().Trim());
            """";

        var expectedSyntaxText =
            """"
            var needsBlank =
                NeedBlankBetweenStatements(stmts[i - 1], orig)
                // Also check formatted versions: formatting may break a single-line
                || SpansMultipleLines(result[i - 1].ToFullString().Trim())
                || SpansMultipleLines(fmt.ToFullString().Trim());
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Preserves_argument_line_break_in_return_method_chain()
    {
        var inputSyntaxText =
            """"
            return node.WithEqualsToken(node.EqualsToken.WithTrailingTrivia(s_space)).WithValue(
                fmtValue.WithLeadingTrivia());
            """";

        var expectedSyntaxText =
            """"
            return
                node.WithEqualsToken(node.EqualsToken.WithTrailingTrivia(s_space)).WithValue(
                    fmtValue.WithLeadingTrivia());
            """";

        AssertFormattedSyntax(inputSyntaxText, expectedSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Preserves_indent_for_method_chain_in_return_statement_in_local_method()
    {
        var inputSyntaxText =
            """"
            void M()
            {
                ElmValue ApplyForElmArgument(ElmValue x)
                {
                    var pineValue =
                        invokeFunction([ElmValueEncoding.ElmValueAsPineValue(x)]);

                    return
                        ElmValueEncoding.PineValueAsElmValue(pineValue.evalReport.ReturnValue.Evaluate(), null, null)
                        .Extract(err => throw new Exception("Failed decoding result as Elm value: " + err));
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Preserves_indent_for_method_chain_in_expression_statement()
    {
        var inputSyntaxText =
            """"
            void M()
            {
                ElmValue ApplyForElmArgument(ElmValue x)
                {
                    CoreBitwise.IdentifyFunctionValue(CoreBitwise.Complement_FunctionValue())
                        .Should().Be("complement");
                }
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Preserves_indent_for_argument_list_in_invocation_of_function_from_expression()
    {
        var inputSyntaxText =
            """"
            // Now apply the argument to the function value
            var (result, _) =
                ElmCompilerTestHelper.CreateFunctionValueInvocationDelegate(functionValue, parseCache)
                ([IntegerEncoding.EncodeSignedInteger(42)]);
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Preserves_empty_line_between_using_alias_statement_and_class_declaration()
    {
        var inputSyntaxText =
            """"
            using AwesomeAssertions;
            using Xunit;

            namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Inlining;

            using Inlining = Core.Elm.ElmCompilerInDotnet.Inlining;

            public class InliningCrossModuleTests
            {
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: false);
    }

    [Fact]
    public void Preserves_operator_application_chain_in_throw_statement_argument()
    {
        var inputSyntaxText =
            """"
            if (parseResult.IsErrOrNull() is { } parseErr)
            {
                throw new Exception(
                    "Failed to parse function value as expression: " + parseErr +
                    " (argument index: " + argIndex + ")");
            }
            """";

        AssertFormattedSyntax(inputSyntaxText, inputSyntaxText, scriptMode: true);
    }

    [Fact]
    public void Formats_simple_while_statement()
    {
        var whileStatementSyntax =
            SyntaxFactory.WhileStatement(
                SyntaxFactory.LiteralExpression(SyntaxKind.TrueLiteralExpression),
                SyntaxFactory.Block(
                    SyntaxFactory.ExpressionStatement(
                        SyntaxFactory.InvocationExpression(
                            SyntaxFactory.IdentifierName("DoSomething")))));

        var expectedSyntaxText =
            """"
            while (true)
            {
                DoSomething();
            }
            """";

        AssertFormattedSyntax(whileStatementSyntax, expectedSyntaxText);
    }

    [Fact]
    public void Adds_spacing_between_class_member_declarations()
    {
        var whileStatementSyntax =
            SyntaxFactory.ClassDeclaration("C")
            .WithMembers(
                SyntaxFactory.List<MemberDeclarationSyntax>(
                    [
                    SyntaxFactory.FieldDeclaration(
                        SyntaxFactory.VariableDeclaration(
                            SyntaxFactory.PredefinedType(
                                SyntaxFactory.Token(SyntaxKind.IntKeyword)))
                        .WithVariables(
                            SyntaxFactory.SingletonSeparatedList(
                                SyntaxFactory.VariableDeclarator(
                                    SyntaxFactory.Identifier("a"))
                                .WithInitializer(
                                    SyntaxFactory.EqualsValueClause(
                                        SyntaxFactory.LiteralExpression(
                                            SyntaxKind.NumericLiteralExpression,
                                            SyntaxFactory.Literal(41))))))),
                    SyntaxFactory.FieldDeclaration(
                        SyntaxFactory.VariableDeclaration(
                            SyntaxFactory.PredefinedType(
                                SyntaxFactory.Token(SyntaxKind.IntKeyword)))
                        .WithVariables(
                            SyntaxFactory.SingletonSeparatedList(
                                SyntaxFactory.VariableDeclarator(
                                    SyntaxFactory.Identifier("b"))
                                .WithInitializer(
                                    SyntaxFactory.EqualsValueClause(
                                        SyntaxFactory.LiteralExpression(
                                            SyntaxKind.NumericLiteralExpression,
                                            SyntaxFactory.Literal(43)))))))
                    ]));

        var expectedSyntaxText =
            """"
            class C
            {
                int a = 41;

                int b = 43;
            }
            """";

        AssertFormattedSyntax(whileStatementSyntax, expectedSyntaxText);
    }

    [Fact]
    public void Formats_multiline_empty_array_initializer_without_throwing_and_stays_stable()
    {
        var input =
            """"
            var value =
                new[]
                {
                };
            """";

        AssertFormattingIsStable(input, scriptMode: true);
    }

    [Fact]
    public void Formatting_only_changes_whitespace_and_adds_embedded_blocks_in_Pine_Core_files()
    {
        var repositoryPath = FindGitRepository();

        var pineCoreFiles =
            GitCore.LoadFromLocalFiles.LoadSubdirectoryContentsFromHead(
                repositoryPath,
                ["implement", "Pine.Core"]);

        var csFiles =
            pineCoreFiles
            .Where(
                kvp =>
                kvp.Key[kvp.Key.Count - 1].EndsWith(".cs", StringComparison.OrdinalIgnoreCase))
            .ToList();

        csFiles.Should().NotBeEmpty();

        var failures = new List<string>();
        var skippedFiles = new List<(string path, string reason)>();

        foreach (var file in csFiles)
        {
            // Paths are already relative to the Pine.Core subdirectory
            var relativePath = string.Join("/", file.Key);
            var originalText = Encoding.UTF8.GetString(file.Value.Span);

            string formattedText;
            string formattedTwice;

            try
            {
                var firstResult = CSharpFormat.FormatCSharpFile(originalText);

                if (firstResult.IsErrOrNull() is { } firstErr)
                {
                    failures.Add($"{relativePath}: formatting cycle detected");
                    continue;
                }

                if (firstResult.IsOkOrNull() is not { } firstFormattedText)
                {
                    throw new NotImplementedException(
                        "Unexpected result type: " + firstResult.GetType().Name);
                }

                formattedText = firstFormattedText;

                // If the file was already formatted (no change on first pass),
                // skip the stability check — format(x) == x implies format(format(x)) == x.
                if (formattedText == originalText)
                {
                    formattedTwice = formattedText;
                }
                else
                {
                    var secondResult = CSharpFormat.FormatCSharpFile(formattedText);

                    if (secondResult.IsErrOrNull() is { } secondErr)
                    {
                        failures.Add($"{relativePath}: formatting cycle on second pass");
                        continue;
                    }

                    if (secondResult.IsOkOrNull() is not { } secondFormattedText)
                    {
                        throw new NotImplementedException(
                            "Unexpected result type on second pass: " + secondResult.GetType().Name);
                    }

                    formattedTwice = secondFormattedText;
                }
            }
            catch (Exception ex)
            {
                failures.Add($"{relativePath}: formatter threw {ex.GetType().Name}: {ex.Message}");
                continue;
            }

            // Assert formatting is stable: formatting a second time must return the same result.
            if (formattedText != formattedTwice)
            {
                var stableMinLen = Math.Min(formattedText.Length, formattedTwice.Length);
                var stableDiffIndex = 0;

                for (var i = 0; i < stableMinLen; i++)
                {
                    if (formattedText[i] != formattedTwice[i])
                    {
                        stableDiffIndex = i;
                        break;
                    }
                }

                if (stableDiffIndex is 0 && formattedText.Length != formattedTwice.Length)
                    stableDiffIndex = stableMinLen;

                var stableContextStart = Math.Max(0, stableDiffIndex - 40);

                var expectedStable =
                    formattedText[stableContextStart..Math.Min(formattedText.Length, stableDiffIndex + 40)];

                var actualStable =
                    formattedTwice[stableContextStart..Math.Min(formattedTwice.Length, stableDiffIndex + 40)];

                failures.Add(
                    $"{relativePath}: formatting is NOT stable (second pass differs at index {stableDiffIndex}).\n" +
                    $"  Expected (first format): \"{EscapeNewlines(expectedStable)}\"\n" +
                    $"  Actual   (second format): \"{EscapeNewlines(actualStable)}\"");

                continue;
            }

            var originalNonWhitespace = StripWhitespace(originalText);
            var formattedNonWhitespace = StripWhitespace(formattedText);

            if (originalNonWhitespace == formattedNonWhitespace)
                continue;

            if (originalNonWhitespace.Count(c => c == '{') < formattedNonWhitespace.Count(c => c == '{') &&
                StripWhitespace(AddEmbeddedBodyBlocks(originalText)) ==
                StripWhitespace(AddEmbeddedBodyBlocks(formattedText)))
            {
                continue;
            }

            // The formatter sorts using directives alphabetically, which reorders non-whitespace
            // characters without losing any content. Detect this by checking if the sorted
            // character sequences are identical (same characters, just reordered).
            var originalSorted = new string([.. originalNonWhitespace.OrderBy(c => c)]);
            var formattedSorted = new string([.. formattedNonWhitespace.OrderBy(c => c)]);

            if (originalSorted == formattedSorted)
            {
                skippedFiles.Add((relativePath, "using directive sorting (reorders but preserves all content)"));
                continue;
            }

            // If we get here, the formatter changed or lost non-whitespace content.
            // Find the first difference to help debugging.
            var minLen = Math.Min(originalNonWhitespace.Length, formattedNonWhitespace.Length);
            var diffIndex = 0;

            for (var i = 0; i < minLen; i++)
            {
                if (originalNonWhitespace[i] != formattedNonWhitespace[i])
                {
                    diffIndex = i;
                    break;
                }
            }

            if (diffIndex is 0 && originalNonWhitespace.Length != formattedNonWhitespace.Length)
                diffIndex = minLen;

            var contextStart = Math.Max(0, diffIndex - 40);

            var expectedContext =
                originalNonWhitespace[contextStart..Math.Min(originalNonWhitespace.Length, diffIndex + 40)];

            var actualContext =
                formattedNonWhitespace[contextStart..Math.Min(formattedNonWhitespace.Length, diffIndex + 40)];

            failures.Add(
                $"{relativePath}: non-whitespace characters differ at position {diffIndex}.\n" +
                $"  Expected (original, length {originalNonWhitespace.Length}): \"{expectedContext}\"\n" +
                $"  Actual   (formatted, length {formattedNonWhitespace.Length}): \"{actualContext}\"");
        }

        failures.Should().BeEmpty(
            $"Formatting changed non-whitespace characters in {failures.Count} file(s):\n" +
            string.Join("\n", failures) +
            (skippedFiles.Count > 0
            ?
            $"\n\nSkipped {skippedFiles.Count} file(s):\n" +
            string.Join("\n", skippedFiles.Select(s => $"  {s.path}: {s.reason}"))
            :
            ""));
    }

    private static string EscapeNewlines(string text) =>
        text.Replace("\r", "\\r").Replace("\n", "\\n");

    private static string AddEmbeddedBodyBlocks(string text)
    {
        var root = CSharpSyntaxTree.ParseText(text).GetRoot();

        static BlockSyntax AsBlock(StatementSyntax statement) =>
            statement as BlockSyntax ?? SyntaxFactory.Block(statement);

        return
            root.ReplaceNodes(
                root.DescendantNodes().Where(node => node is StatementSyntax or ElseClauseSyntax),
                (_, rewritten) =>
                rewritten switch
                {
                    IfStatementSyntax conditional => conditional.WithStatement(AsBlock(conditional.Statement)),

                    ElseClauseSyntax { Statement: not IfStatementSyntax } alternative =>
                    alternative.WithStatement(AsBlock(alternative.Statement)),

                    ForStatementSyntax loop => loop.WithStatement(AsBlock(loop.Statement)),
                    ForEachStatementSyntax loop => loop.WithStatement(AsBlock(loop.Statement)),
                    ForEachVariableStatementSyntax loop => loop.WithStatement(AsBlock(loop.Statement)),
                    WhileStatementSyntax loop => loop.WithStatement(AsBlock(loop.Statement)),
                    DoStatementSyntax loop => loop.WithStatement(AsBlock(loop.Statement)),

                    _ =>
                    rewritten
                })
            .ToFullString();
    }


    private static string StripWhitespace(string text) =>
        new([.. text.Where(c => !char.IsWhiteSpace(c))]);


    /// <summary>
    /// Searches upward from the directory of the calling source file to find the nearest
    /// valid Git working directory, including linked worktrees.
    /// <para>
    /// Starting from the directory containing the source file identified by <paramref name="callerFilePath"/>,
    /// each ancestor directory is checked for a directory or worktree pointer file named <c>.git</c>. A candidate
    /// <c>.git</c> directory is considered valid only if it contains at least one file (at any depth),
    /// which distinguishes a real Git repository from an empty directory that happens to be named <c>.git</c>.
    /// </para>
    /// <para>
    /// This method is designed to be general-purpose and suitable for inclusion in a public API
    /// (e.g., GitCore). It makes no assumptions about how many directory levels separate the caller
    /// from the repository root.
    /// </para>
    /// </summary>
    /// <param name="callerFilePath">
    /// The path of the calling source file, automatically provided by the compiler via
    /// <see cref="CallerFilePathAttribute"/>. The search starts from the directory containing this file.
    /// </param>
    /// <returns>The absolute path to the nearest repository working directory.</returns>
    /// <exception cref="Exception">
    /// Thrown when no valid Git directory or worktree pointer is found in an ancestor.
    /// </exception>
    private static string FindGitRepository([CallerFilePath] string? callerFilePath = null)
    {
        var startDirectory = Path.GetDirectoryName(callerFilePath)!;

        var currentDirectory = Path.GetFullPath(startDirectory);

        while (true)
        {
            var candidate = Path.Combine(currentDirectory, ".git");

            if (Directory.Exists(candidate) && DirectoryContainsAnyFile(candidate))
            {
                return currentDirectory;
            }

            if (File.Exists(candidate))
            {
                var pointer = File.ReadAllText(candidate).Trim();

                if (!pointer.StartsWith("gitdir: ", StringComparison.Ordinal))
                    throw new InvalidDataException("Invalid Git directory pointer: " + candidate);

                var gitDirectory = Path.GetFullPath(pointer["gitdir: ".Length..], currentDirectory);

                if (!Directory.Exists(gitDirectory) || !DirectoryContainsAnyFile(gitDirectory))
                {
                    throw new DirectoryNotFoundException(
                        "Git directory pointer target is missing or empty: " + gitDirectory);
                }

                return currentDirectory;
            }

            var parent = Path.GetDirectoryName(currentDirectory);

            if (parent is null || parent == currentDirectory)
            {
                throw new Exception(
                    "Could not find a valid .git directory in any ancestor of '" + startDirectory + "'");
            }

            currentDirectory = parent;
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Git_repository_discovery_supports_worktree_pointer_files(bool absolutePath)
    {
        var root =
            Path.Combine(Environment.CurrentDirectory, "artifacts", "git-directory-" + Guid.NewGuid().ToString("N"));

        var worktree = Path.Combine(root, "worktree");
        var gitDirectory = Path.Combine(root, "metadata");

        try
        {
            Directory.CreateDirectory(Path.Combine(worktree, "src"));
            Directory.CreateDirectory(gitDirectory);
            File.WriteAllText(Path.Combine(gitDirectory, "HEAD"), "ref: refs/heads/test\n");

            File.WriteAllText(
                Path.Combine(worktree, ".git"),
                "gitdir: " + (absolutePath ? gitDirectory : Path.GetRelativePath(worktree, gitDirectory)) + "\n");

            FindGitRepository(Path.Combine(worktree, "src", "Test.cs")).Should().Be(worktree);
        }
        finally
        {
            Directory.Delete(root, recursive: true);
        }
    }

    /// <summary>
    /// Returns <c>true</c> if the directory at <paramref name="directoryPath"/> contains at least one file,
    /// searching recursively through all subdirectories.
    /// </summary>
    private static bool DirectoryContainsAnyFile(string directoryPath) =>
        Directory.EnumerateFiles(directoryPath, "*", SearchOption.AllDirectories).Any();

    private static void AssertFormattedSyntax(
        string inputSyntaxText,
        string expectedFormattedText,
        bool scriptMode)
    {
        Func<string, string> formatOnce =
            scriptMode
            ?
            FormatCSharpScriptOrThrow
            :
            FormatCSharpFileOrThrow;

        var formattedSyntaxText = formatOnce(inputSyntaxText);

        formattedSyntaxText.Trim().Should().Be(expectedFormattedText.Trim());

        if (inputSyntaxText != expectedFormattedText)
        {
            // Assert stability: Formatting a second time should yield the same result

            var formattedTwice = formatOnce(formattedSyntaxText);

            formattedTwice.Trim().Should().Be(expectedFormattedText.Trim());
        }
    }

    private static void AssertFormattedSyntax(
        SyntaxNode syntaxNode,
        string expectedFormattedText)
    {
        var formatResult = FormatCSharpFile.FormatSyntaxTree(SyntaxFactory.SyntaxTree(syntaxNode));

        var formattedSyntaxText =
            formatResult switch
            {
                Result<FormatCSharpFile.CycleError, SyntaxTree>.Ok ok => ok.Value.ToString(),

                Result<FormatCSharpFile.CycleError, SyntaxTree>.Err err =>
                throw new Exception("Formatting cycle detected"),

                _ =>
                throw new NotImplementedException()
            };

        formattedSyntaxText.Trim().Should().Be(expectedFormattedText.Trim());
    }


    /// <summary>
    /// Asserts that formatting is idempotent: formatting once and formatting twice
    /// produce the same result (format(format(x)) == format(x)).
    /// Does NOT assert any particular expected output.
    /// </summary>
    private static void AssertFormattingIsStable(string inputSyntaxText, bool scriptMode)
    {
        Func<string, string> formatOnce =
            scriptMode
            ?
            FormatCSharpScriptOrThrow
            :
            FormatCSharpFileOrThrow;

        var formattedOnce = formatOnce(inputSyntaxText);
        var formattedTwice = formatOnce(formattedOnce);

        formattedTwice.Trim().Should().Be(formattedOnce.Trim());
    }


    /// <summary>
    /// Asserts that formatting only changes whitespace characters,
    /// and that the result is stable (idempotent).
    /// </summary>
    private static void AssertFormattingOnlyChangesWhitespace(string inputSyntaxText, bool scriptMode)
    {
        Func<string, string> formatOnce =
            scriptMode
            ?
            FormatCSharpScriptOrThrow
            :
            FormatCSharpFileOrThrow;

        var formattedOnce = formatOnce(inputSyntaxText);
        var formattedTwice = formatOnce(formattedOnce);

        // Assert stability
        formattedTwice.Trim().Should().Be(
            formattedOnce.Trim(),
            "Formatting must be stable (second pass must match first)");

        // Assert only whitespace changed
        var origNonWs = StripWhitespace(inputSyntaxText);
        var fmtNonWs = StripWhitespace(formattedOnce);

        fmtNonWs.Should().Be(
            origNonWs,
            "Formatting must only change whitespace characters");
    }

    private static string FormatCSharpFileOrThrow(string inputSyntaxText) =>
        CSharpFormat.FormatCSharpFile(inputSyntaxText) switch
        {
            Result<FormatCSharpFile.CycleError, string>.Ok ok => ok.Value,

            Result<FormatCSharpFile.CycleError, string>.Err err =>
            throw new Exception("Formatting cycle detected"),

            _ =>
            throw new NotImplementedException()
        };


    private static string FormatCSharpScriptOrThrow(string inputSyntaxText) =>
        CSharpFormat.FormatCSharpScript(inputSyntaxText) switch
        {
            Result<FormatCSharpFile.CycleError, string>.Ok ok => ok.Value,

            Result<FormatCSharpFile.CycleError, string>.Err err =>
            throw new Exception("Formatting cycle detected"),

            _ =>
            throw new NotImplementedException()
        };


    [Fact]
    public void Preserves_trailing_comment_on_field_declaration()
    {
        var input =
            """
            class C
            {
                private const int RandomSweepDenominator = 100_000; // ~0.01% chance per new bucket
                private const int RandomSweepSampleSize = 100_000;
            }
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: false);
    }


    [Fact]
    public void Preserves_comment_in_member_access_chain()
    {
        var input =
            """
            var specialized =
                specializations
                // Order to prefer more specific constraints when selecting at runtime.
                .OrderDescending(comparer);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_between_chained_method_calls()
    {
        var input =
            """
            var operatorToFunction =
                ImmutableDictionary<string, (string ModuleName, string FunctionName)>.Empty
                // Basics operators
                .Add("+", ("Basics", "add"))
                .Add("-", ("Basics", "sub"));
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_trailing_comment_on_argument()
    {
        var input =
            """
            var result = Func(
                updatesExpr,
                Expression.EmptyList, // processed fields (initially empty)
                recordFieldsExpr);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_inline_comment_after_condition_in_else_if()
    {
        var input =
            """
            if (x)
            {
                Row++;
            }
            else if (ch is not '\r') // Skip CR when counting position
            {
                CurrentColumn++;
            }
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_in_switch_expression_arm()
    {
        var input =
            """
            return type switch
            {
                ValueType.Generic =>
                    // boolean == PineKernelValues.TrueValue
                    SyntaxFactory.BinaryExpression(SyntaxKind.EqualsExpression, left, right),
                ValueType.Integer =>
                    left,
            };
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_after_switch_expression_arm_expression()
    {
        var input =
            """
            return pattern switch
            {
                Pattern.AllPattern => null, // Wildcard pattern contains no constant value
                Pattern.VarPattern => null,
                Pattern.IntPattern intPattern =>
                    intPattern.Value,
            };
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_between_named_arguments()
    {
        var input =
            """
            var result = Func(
                trueBranch: floatFloatEqual, // Both floats - compare cross-products
                falseBranch: floatIntEqual);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_block_comment_in_expression()
    {
        var input =
            """
            var firstArgExpr = inputList.Items[0];

            /* if (firstArgExpr is Expression.ListExpression innerList)
            {
                return innerList;
            } */

            {
                var nonEmptyItems = new List<int>(capacity);
            }
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_after_arrow_expression_clause()
    {
        var input =
            """
            class C
            {
                public static string CacheDirectory =>
                    // https://stackoverflow.com/questions/39224518
                    Path.Combine(
                        Environment.GetEnvironmentVariable("HOME")!,
                        ".cache");
            }
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: false);
    }


    [Fact]
    public void Preserves_comment_in_conditional_expression()
    {
        var input =
            """
            return
                charValue is 39
                ? "\\'" // single quote must be escaped
                : CharDefaultEscaping(charValue);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void While_statement_is_stable_with_internal_whitespace()
    {
        var input =
            """
            while (                        NextTokenMatches(peek => peek.Kind is TokenKind.Comma))
            {
                Advance();
            }
            """;

        AssertFormattingIsStable(input, scriptMode: true);
    }


    [Fact]
    public void Switch_expression_arm_when_clause_spacing_is_stable()
    {
        var input =
            """
            return expr switch
            {
                FuncOrValue funcOrValue when funcOrValue.ModuleName.Count is 0 &&
                    replacements.TryGetValue(funcOrValue.Name, out var replacement)  =>
                    replacement.Value,

                _ =>
                    expr,
            };
            """;

        AssertFormattingIsStable(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_on_conditional_expression_colon()
    {
        var input =
            """
            return
                charValue is 39
                ? "\\'"
                : // single quote must be escaped in Elm char literals
                CharDefaultEscaping(charValue) ??
                char.ConvertFromUtf32(charValue);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_on_binary_operator()
    {
        var input =
            """
            var result = allComments.Any(c =>
                !c.Lexeme.StartsWith("{-|") && // not a doc comment
                c.Start.Row > commentToken.End.Row);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_before_else_statement()
    {
        var input =
            """
            if (hex.Length <= 4)
                targetLength = 4;
            else if (hex.Length <= 8)
                targetLength = 8;
            else
                // Round up to next multiple of 8
                targetLength = (hex.Length + 7) / 8 * 8;
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_comment_on_collection_element()
    {
        var input =
            """
            var result = Func([
                updatesExpr,
                Expression.EmptyList, // processed fields (initially empty)
                recordFieldsExpr // remaining fields
            ]);
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Case_pattern_when_clause_whitespace_is_stable()
    {
        var input =
            """
            switch (expr)
            {
                case Expression.FunctionOrValue funcOrValue when funcOrValue.ModuleName.Count is 0 && replacements.TryGetValue(funcOrValue.Name, out var replacement):
                    return replacement.Value;
            }
            """;

        AssertFormattingIsStable(input, scriptMode: true);
    }


    [Fact]
    public void Preserves_trailing_comment_on_continue_statement()
    {
        var input =
            """
            foreach (var item in items)
            {
                if (visited.Contains(item))
                {
                    continue; // Skip to avoid infinite loop
                }

                Process(item);
            }
            """;

        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }


    [Fact]
    public void Case_pattern_when_clause_multiline_is_stable()
    {
        var input =
            """
            switch (expr)
            {
                case Expression.FunctionOrValue funcOrValue when
                    funcOrValue.ModuleName.Count is 0 &&
                    substitutions.TryGetValue(funcOrValue.Name, out var replacement):
                    return replacement.Value;
            }
            """;

        AssertFormattingIsStable(input, scriptMode: true);
    }


    [Fact]
    public void If_with_single_line_body_stays_without_braces()
    {
        var input =
            """
            if (condition)
                DoSomething();
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("if (Check(\n    first,\n    second))")]
    [InlineData("while (Check(\n    first,\n    second))")]
    [InlineData("for (var i = 0;\n    i < count;\n    i++)")]
    [InlineData("foreach (var item in\n    GetItems())")]
    [InlineData("await foreach (var item in\n    GetItems())")]
    [InlineData("foreach (var (first, second) in\n    GetPairs())")]
    [InlineData("await foreach (var (first, second) in\n    GetPairs())")]
    [InlineData("using (var resource = GetResource(\n    first,\n    second))")]
    [InlineData("await using (var resource = GetResource(\n    first,\n    second))")]
    [InlineData("fixed (int* pointer = GetPointer(\n    first,\n    second))")]
    public void Multiline_control_flow_header_requires_braces(string header)
    {
        var input = header + "\n    DoSomething();";

        var expected =
            header +
            """

            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("if (condition)")]
    [InlineData("if (condition) // Header comment")]
    [InlineData("using (var resource = GetResource())")]
    [InlineData("await using (var resource = GetResource())")]
    [InlineData("using (var resource = GetResource()) // Header comment")]
    [InlineData("await using (var resource = GetResource()) // Header comment")]
    [InlineData("fixed (int* pointer = GetPointer())")]
    [InlineData("fixed (int* pointer = GetPointer()) // Header comment")]
    [InlineData("fixed /* Header comment */ (int* pointer = GetPointer())")]
    [InlineData("fixed (/* Pointer comment */ int* pointer = GetPointer())")]
    [InlineData("fixed (int* pointer = GetPointer() /* Pointer comment */)")]
    public void Single_line_control_flow_header_does_not_require_braces(string header)
    {
        var input = header + "\n    DoSomething();";

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattedSyntax("// Leading comment\n" + input, "// Leading comment\n" + input, scriptMode: true);
    }

    [Theory]
    [InlineData("using")]
    [InlineData("await using")]
    public void Multiline_using_body_requires_braces(string keyword)
    {
        var input =
            $$"""
            {{keyword}} (var resource = GetResource()) // Header comment
                // Before body
                DoSomething(
                    first,
                    second); // After body
            """;

        var expected =
            $$"""
            {{keyword}} (var resource = GetResource()) // Header comment
            {
                // Before body
                DoSomething(
                    first,
                    second); // After body
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("using")]
    [InlineData("await using")]
    public void Using_body_wrapped_by_formatter_requires_braces(string keyword)
    {
        var input =
            $$"""
            {{keyword}} (var resource = GetResource())
                DoSomething(firstArgumentWithAVeryLongDescriptiveName, secondArgumentWithAVeryLongDescriptiveName, thirdArgumentWithAVeryLongDescriptiveName);
            """;

        var expected =
            $$"""
            {{keyword}} (var resource = GetResource())
            {
                DoSomething(
                    firstArgumentWithAVeryLongDescriptiveName,
                    secondArgumentWithAVeryLongDescriptiveName,
                    thirdArgumentWithAVeryLongDescriptiveName);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Nested_using_statements_get_braces_and_blank_line_separation(bool blankLineBeforeBody)
    {
        var input =
            """
            class Example
            {
                void Check()
                {
                    var calls = profile[PineVMWorkProfile.Metric.EvalDirectCalls];
                    using (profile.Enter())

                        using (PineVMWorkProfile.EnterEvaluation(null, default, null))
                            BaselineDirect(input.Expression, input.Environment)!.Value.evalWorkCounters.Should().Be(expectedUnprofiled);
                    profile[PineVMWorkProfile.Metric.EvalDirectCalls].Should().Be(calls);
                    PineVMWorkProfile.Current.Should().BeNull();
                }
            }
            """;

        if (!blankLineBeforeBody)
            input = input.Replace("using (profile.Enter())\n\n", "using (profile.Enter())\n");

        var expected =
            """
            class Example
            {
                void Check()
                {
                    var calls = profile[PineVMWorkProfile.Metric.EvalDirectCalls];

                    using (profile.Enter())
                    {
                        using (PineVMWorkProfile.EnterEvaluation(null, default, null))
                        {
                            BaselineDirect(input.Expression, input.Environment)!.Value.evalWorkCounters.Should().Be(
                                expectedUnprofiled);
                        }
                    }

                    profile[PineVMWorkProfile.Metric.EvalDirectCalls].Should().Be(calls);
                    PineVMWorkProfile.Current.Should().BeNull();
                }
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("using (GetResource())", false)]
    [InlineData("await using (GetResource())", false)]
    [InlineData("while (condition)", false)]
    [InlineData("using (GetResource())", true)]
    [InlineData("await using (GetResource())", true)]
    [InlineData("while (condition)", true)]
    [InlineData("using (GetResource(\n    first,\n    second))", true)]
    public void Inserted_body_braces_do_not_retain_leading_blank_lines(string header, bool hasComment)
    {
        var comment = hasComment ? "    // Before body\n\n" : "";

        var input =
            header + "\n\n\n" + comment +
            """
                DoSomething(
                    first,
                    second);
            """;

        var expected =
            header + "\n{\n" + comment +
            """
                DoSomething(
                    first,
                    second);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Inserted_using_body_braces_do_not_retain_blank_lines_after_directives()
    {
        var input =
            """
            using (GetResource())
            #if FEATURE

                First(
                    first,
                    second);
            #else

                Second(
                    first,
                    second);
            #endif
            """;

        var expected =
            """
            using (GetResource())
            #if FEATURE

                First(
                    first,
                    second);
            #else
            {
                Second(
                    first,
                    second);
            }
            #endif
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Existing_using_body_block_preserves_leading_blank_line()
    {
        var input =
            """
            using (GetResource())
            {

                DoSomething(
                    first,
                    second);
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Theory]
    [InlineData("using")]
    [InlineData("await using")]
    public void Using_body_braces_preserve_conditional_compilation(string keyword)
    {
        var input =
            $$"""
            {{keyword}} (var resource = GetResource()) // Header comment
            #if FEATURE
                First(
                    first,
                    second); // Trailing comment
            #else
                Second(
                    first,
                    second);
            #endif
            """;

        foreach (var defineFeature in new[] { false, true })
        {
            var source = (defineFeature ? "#define FEATURE\n" : "") + input;
            var formatted = FormatCSharpScriptOrThrow(source);

            foreach (var symbols in new[] { Array.Empty<string>(), ["FEATURE"] })
            {
                var tree =
                    CSharpSyntaxTree.ParseText(
                        formatted.Replace("#define FEATURE\n", ""),
                        new CSharpParseOptions(kind: SourceCodeKind.Script, preprocessorSymbols: symbols));

                tree.GetDiagnostics().Should().BeEmpty();
            }

            StripWhitespace(formatted.Replace("{", "").Replace("}", "")).Should().Be(StripWhitespace(source));
            formatted.Should().Contain("\n{\n");
            formatted.Should().Contain(" // Header comment");
            formatted.Should().Contain(" // Trailing comment");
            AssertFormattedSyntax(formatted, formatted, scriptMode: true);
        }
    }

    [Theory]
    [InlineData("using", false)]
    [InlineData("await using", false)]
    [InlineData("using", true)]
    [InlineData("await using", true)]
    public void Using_body_braces_reject_conditional_compilation_boundaries(string keyword, bool internalDirective)
    {
        var input =
            internalDirective
            ?
            $$"""
            {{keyword}} (var resource = GetResource())
                DoSomething(
            #if FEATURE
                    first,
            #endif
                    second);
            """
            :
            $$"""
            #define FEATURE
            #if FEATURE
            {{keyword}} (var resource = GetResource())
            #endif
                DoSomething(
                    first,
                    second);
            """;

        var format = () => FormatCSharpScriptOrThrow(input);

        format.Should().Throw<NotSupportedException>()
            .WithMessage("*conditional-compilation boundaries*");
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (var i = 0; i < count; i++)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("foreach (var item in new[] { first, second })")]
    [InlineData("await foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    [InlineData("await foreach (var (first, second) in pairs)")]
    [InlineData("foreach ((int first, int second) in pairs)")]
    public void Single_line_loop_header_and_body_stay_without_braces(string header)
    {
        var expected = header + "\n    DoSomething();";

        AssertFormattedSyntax(header + " DoSomething();", expected, scriptMode: true);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
        AssertFormattedSyntax(expected, expected, scriptMode: false);

        AssertFormattedSyntax(
            "// Leading comment\n" + expected,
            "// Leading comment\n" + expected,
            scriptMode: true);
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (var i = 0; i < count; i++)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("await foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    [InlineData("await foreach (var (first, second) in pairs)")]
    [InlineData("foreach ((int first, int second) in pairs)")]
    public void Multiline_loop_body_requires_braces(string header)
    {
        var statement = "DoSomething(\n        first,\n        second);";

        var expected =
            header +
            """

            {
                DoSomething(
                    first,
                    second);
            }
            """;

        AssertFormattedSyntax(header + "\n    " + statement, expected, scriptMode: true);
        AssertFormattedSyntax(header + "\n    " + statement, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (;;)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("await foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    [InlineData("await foreach (var (first, second) in pairs)")]
    public void Single_line_loop_preserves_existing_block(string header)
    {
        var expected =
            header +
            """

            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(header + " { DoSomething(); }", expected, scriptMode: true);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (;;)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    public void Single_line_loop_preserves_header_and_body_comments(string header)
    {
        var input =
            header +
            """
             // Header comment
                // Body comment
                DoSomething(); // Trailing comment
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (;;)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("await foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    public void Empty_single_line_loop_statement_stays_without_braces(string header)
    {
        var expected = header + "\n    ;";

        AssertFormattedSyntax(header + ";", expected, scriptMode: true);
        AssertFormattedSyntax(expected, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("while (condition)", 0)]
    [InlineData("for (;;)", 0)]
    [InlineData("foreach (var item in items)", 0)]
    [InlineData("foreach (var (first, second) in pairs)", 0)]
    [InlineData("do", 0)]
    [InlineData("while (condition)", 1)]
    [InlineData("for (;;)", 1)]
    [InlineData("foreach (var item in items)", 1)]
    [InlineData("foreach (var (first, second) in pairs)", 1)]
    [InlineData("do", 1)]
    [InlineData("while (condition)", 2)]
    [InlineData("for (;;)", 2)]
    [InlineData("foreach (var item in items)", 2)]
    [InlineData("foreach (var (first, second) in pairs)", 2)]
    [InlineData("do", 2)]
    [InlineData("while (condition)", 3)]
    [InlineData("for (;;)", 3)]
    [InlineData("foreach (var item in items)", 3)]
    [InlineData("foreach (var (first, second) in pairs)", 3)]
    [InlineData("do", 3)]
    [InlineData("while (condition)", 4)]
    [InlineData("for (;;)", 4)]
    [InlineData("foreach (var item in items)", 4)]
    [InlineData("foreach (var (first, second) in pairs)", 4)]
    public void Loop_preserves_conditional_compilation(string header, int conditionalLayout)
    {
        var suffix = header is "do" ? "\nwhile (condition);" : "";

        var input =
            conditionalLayout switch
            {
                1 =>
                $$"""
                {{header}}
                #if !FEATURE
                if (otherCondition)
                #endif
                First();
                {{suffix}}
                """,

                2 =>
                $$"""
                {{header}}
                if (otherCondition)
                #if FEATURE
                First();
                #else
                Second();
                #endif
                {{suffix}}
                """,

                3 =>
                $$"""
                {{header}}
                #if FEATURE
                while (otherCondition)
                #if INNER
                First();
                #else
                Second();
                #endif
                #else
                Third();
                #endif
                {{suffix}}
                """,

                4 =>
                $$"""
                {{header}}
                #if FEATURE
                First();
                After();
                #else
                Second();
                #endif
                {{suffix}}
                """,

                _ =>
                $$"""
                {{header}}
                #if FEATURE
                First();
                #else
                Second();
                #endif
                {{suffix}}
                """
            };

        foreach (var defineFeature in new[] { false, true })
        {
            var source = (defineFeature ? "#define FEATURE\n" : "") + input;

            if (conditionalLayout is 2 ||
                (conditionalLayout is 1 && !defineFeature) ||
                (conditionalLayout is 3 && defineFeature))
            {
                var format = () => FormatCSharpScriptOrThrow(source);

                format.Should().Throw<NotSupportedException>()
                    .WithMessage("*conditional-compilation boundaries*");

                continue;
            }

            var formatted = FormatCSharpScriptOrThrow(source);

            foreach (var symbols in new[]
            {
                [], new[] { "FEATURE" }, ["INNER"], ["FEATURE", "INNER"]
            })
            {
                var parsed =
                    CSharpSyntaxTree.ParseText(
                        formatted.Replace("#define FEATURE\n", ""),
                        new CSharpParseOptions(kind: SourceCodeKind.Script, preprocessorSymbols: symbols));

                parsed.GetDiagnostics().Should().BeEmpty();
            }

            var tree = CSharpSyntaxTree.ParseText(formatted, new CSharpParseOptions(kind: SourceCodeKind.Script));

            var loop =
                tree.GetRoot().DescendantNodes().OfType<StatementSyntax>()
                .First(
                    statement => statement is
                    WhileStatementSyntax or ForStatementSyntax or
                    ForEachStatementSyntax or ForEachVariableStatementSyntax or DoStatementSyntax);

            var body =
                loop switch
                {
                    WhileStatementSyntax statement => statement.Statement,
                    ForStatementSyntax statement => statement.Statement,
                    ForEachStatementSyntax statement => statement.Statement,
                    ForEachVariableStatementSyntax statement => statement.Statement,
                    DoStatementSyntax statement => statement.Statement,

                    _ =>
                    throw new NotImplementedException()
                };

            body.Should().NotBeOfType<BlockSyntax>();

            if (conditionalLayout is 4 && defineFeature)
            {
                loop.GetLastToken().GetNextToken().ValueText.Should().Be("After");
            }

            formatted.Should().Contain("First();");

            if (conditionalLayout is not 1)
                formatted.Should().Contain("Second();");

            AssertFormattingIsStable(source, scriptMode: true);
        }
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (;;)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    [InlineData("do")]
    public void Multiline_loop_body_braces_preserve_comments_and_conditional_compilation(string header)
    {
        var suffix = header is "do" ? "\nwhile (condition);" : "";

        var input =
            $$"""
            {{header}} // Header comment
            #if FEATURE
                // Body comment
                First(
                    first,
                    second); // Trailing comment
            #else
                Second(
                    first,
                    second);
            #endif
            {{suffix}}
            """;

        foreach (var defineFeature in new[] { false, true })
        {
            var source = (defineFeature ? "#define FEATURE\n" : "") + input;
            var formatted = FormatCSharpScriptOrThrow(source);

            foreach (var symbols in new[] { [], new[] { "FEATURE" } })
            {
                var tree =
                    CSharpSyntaxTree.ParseText(
                        formatted.Replace("#define FEATURE\n", ""),
                        new CSharpParseOptions(kind: SourceCodeKind.Script, preprocessorSymbols: symbols));

                tree.GetDiagnostics().Should().BeEmpty();
            }

            StripWhitespace(formatted.Replace("{", "").Replace("}", "")).Should().Be(StripWhitespace(source));
            formatted.Should().Contain("\n{\n");
            formatted.Should().Contain(" // Header comment");
            formatted.Should().Contain(" // Trailing comment");
            AssertFormattingIsStable(source, scriptMode: true);
        }
    }

    [Theory]
    [InlineData("while (condition)", false)]
    [InlineData("for (;;)", false)]
    [InlineData("foreach (var item in items)", false)]
    [InlineData("foreach (var (first, second) in pairs)", false)]
    [InlineData("while (condition)", true)]
    [InlineData("for (;;)", true)]
    [InlineData("foreach (var item in items)", true)]
    [InlineData("foreach (var (first, second) in pairs)", true)]
    public void Conditional_loop_header_only_rejects_required_brace_insertion(string header, bool multilineBody)
    {
        var statement =
            multilineBody
            ?
            "int.TryParse(\n        text,\n        out var value);"
            :
            "int.TryParse(text, out var value);";

        var input =
            $$"""
            #define FEATURE
            #if FEATURE
            {{header}}
            #endif
                {{statement}}
            #if !FEATURE
            Use(value);
            #endif
            """;

        if (multilineBody)
        {
            var format = () => FormatCSharpScriptOrThrow(input);

            format.Should().Throw<NotSupportedException>()
                .WithMessage("*conditional-compilation boundaries*");
        }
        else
        {
            var formatted = FormatCSharpScriptOrThrow(input);
            StripWhitespace(formatted).Should().Be(StripWhitespace(input));
            AssertFormattingIsStable(input, scriptMode: true);
        }
    }

    [Theory]
    [InlineData("do { name = prefix + nextName++; } while (!usedNames.Add(name));")]
    [InlineData("do\n{\n    name = prefix + nextName++;\n}\n\n\nwhile (!usedNames.Add(name));")]
    public void Do_loop_has_block_body_and_while_on_next_line(string input)
    {
        var expected =
            """
            do
            {
                name = prefix + nextName++;
            }
            while (!usedNames.Add(name));
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("do name = prefix + nextName++; while (!usedNames.Add(name));")]
    [InlineData("do                  name = prefix + nextName++;\n\nwhile (!usedNames.Add(name));")]
    public void Do_loop_with_single_line_body_stays_without_braces(string input)
    {
        var expected =
            """
            do
                name = prefix + nextName++;
            while (!usedNames.Add(name));
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Fact]
    public void Empty_do_loop_statement_stays_without_braces()
    {
        var expected =
            """
            do
                ;
            while (condition);
            """;

        AssertFormattedSyntax("do; while (condition);", expected, scriptMode: true);
        AssertFormattedSyntax(expected, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("DoSomething(\n        first,\n        second);", "condition")]
    [InlineData("DoSomething();", "Check(\n    first,\n    second)")]
    public void Do_loop_with_multiline_body_or_condition_requires_braces(string statement, string condition)
    {
        var input = "do\n    " + statement + "\nwhile (" + condition + ");";
        var expected = "do\n{\n    " + statement + "\n}\nwhile (" + condition + ");";

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("while (condition)")]
    [InlineData("for (;;)")]
    [InlineData("foreach (var item in items)")]
    [InlineData("await foreach (var item in items)")]
    [InlineData("foreach (var (first, second) in pairs)")]
    [InlineData("await foreach (var (first, second) in pairs)")]
    [InlineData("do")]
    public void Loop_body_wrapped_by_formatter_requires_braces(string header)
    {
        var suffix = header is "do" ? "\nwhile (condition);" : "";

        var input =
            header +
            "\n    Call(firstArgumentWithAVeryLongDescriptiveName, secondArgumentWithAVeryLongDescriptiveName, thirdArgumentWithAVeryLongDescriptiveName);" +
            suffix;

        var expected =
            header +
            """

            {
                Call(
                    firstArgumentWithAVeryLongDescriptiveName,
                    secondArgumentWithAVeryLongDescriptiveName,
                    thirdArgumentWithAVeryLongDescriptiveName);
            }
            """ +
            suffix;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("while (")]
    [InlineData("foreach (var item in ")]
    [InlineData("await foreach (var item in ")]
    [InlineData("foreach (var (first, second) in ")]
    [InlineData("await foreach (var (first, second) in ")]
    public void Loop_header_wrapped_by_formatter_requires_braces(string prefix)
    {
        var condition =
            "Check(firstArgumentWithAVeryLongDescriptiveName, secondArgumentWithAVeryLongDescriptiveName, thirdArgumentWithAVeryLongDescriptiveName)";

        var formattedHeader =
            prefix +
            """
            Check(
                firstArgumentWithAVeryLongDescriptiveName,
                secondArgumentWithAVeryLongDescriptiveName,
                thirdArgumentWithAVeryLongDescriptiveName))
            """;

        var block =
            """
            {
                DoSomething();
            }
            """;

        var input = prefix + condition + ")" + "\n    DoSomething();";

        var expected = formattedHeader + "\n" + block;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattedSyntax(expected, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("Check(/* important */ value)")]
    [InlineData("Check(// important\n    value)")]
    public void Do_loop_preserves_comments_in_condition(string condition)
    {
        foreach (var braced in new[] { false, true })
        {
            var input = "do " + (braced ? "{ DoSomething(); }" : "DoSomething();") + " while (" + condition + ");";

            var expected =
                (braced || condition.Contains('\n') ? "do\n{\n    DoSomething();\n}" : "do\n    DoSomething();") +
                "\nwhile (" + condition + ");";

            AssertFormattedSyntax(input, expected, scriptMode: true);
            AssertFormattedSyntax(input, expected, scriptMode: false);
            AssertFormattedSyntax(expected, expected, scriptMode: true);
        }
    }

    [Fact]
    public void Deeply_nested_unbraced_loops_format_stably()
    {
        var input = string.Concat(Enumerable.Repeat("while (condition) ", 30)) + "DoSomething();";

        var formatted = FormatCSharpScriptOrThrow(input);
        var tree = CSharpSyntaxTree.ParseText(formatted, new CSharpParseOptions(kind: SourceCodeKind.Script));

        tree.GetDiagnostics().Should().BeEmpty();
        tree.GetRoot().DescendantNodes().OfType<WhileStatementSyntax>().Should().HaveCount(30);
        AssertFormattedSyntax(formatted, formatted, scriptMode: true);
    }

    [Fact]
    public void Do_loop_preserves_comments_around_body_and_while()
    {
        var input =
            """
            do // Before body
                // Inside body
                DoSomething(); // After statement
            // Before condition
            while (condition); // After loop
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("// After body")]
    [InlineData("/* After body */")]
    public void Do_loop_preserves_comments_between_block_and_while(string comment)
    {
        var input =
            $$"""
            do
            {
                DoSomething();
            } {{comment}}

            // Before condition

            while (condition);
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Do_loop_preserves_directives_before_while()
    {
        var input =
            """
            do
            {
                DoSomething();
            }
            #region Condition

            while (condition);
            #endregion
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Nested_loop_bodies_get_braces_without_changing_else_binding()
    {
        var input =
            """
            for (;;)
                while (condition)
                    do
                        if (otherCondition)
                            DoSomething();
                        else
                            DoOtherThing();
                    while (keepGoing);
            """;

        var expected =
            """
            for (;;)
            {
                while (condition)
                {
                    do
                    {
                        if (otherCondition)
                            DoSomething();

                        else
                            DoOtherThing();
                    }
                    while (keepGoing);
                }
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Foreach_with_multiline_array_initializer_and_single_line_body_gets_braces()
    {
        var input =
            """
            foreach (var option in new[]
            {
                viewportWidthOption, viewportHeightOption, screenWidthOption, screenHeightOption
            })
                NumericOptionParsing.SetCountParser(option);
            """;

        var expected =
            """
            foreach (var option in new[]
            {
                viewportWidthOption, viewportHeightOption, screenWidthOption, screenHeightOption
            })
            {
                NumericOptionParsing.SetCountParser(option);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var item")]
    [InlineData("foreach (var (first, second)")]
    [InlineData("await foreach (var (first, second)")]
    [InlineData("foreach ((int first, int second)")]
    public void Foreach_keeps_in_keyword_with_loop_variable(string header)
    {
        var input =
            $$"""
            {{header}}
            in items)
            {
                DoSomething();
            }
            """;

        var expected =
            $$"""
            {{header}} in items)
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("foreach (var item")]
    [InlineData("foreach (var (first, second)")]
    [InlineData("await foreach (var (first, second)")]
    public void Foreach_keeps_in_keyword_before_source_on_separate_line(string header)
    {
        var input =
            $$"""
            {{header}}
            in
                GetItems(
                    first,
                    second))
            {
                DoSomething();
            }
            """;

        var expected =
            $$"""
            {{header}} in
                GetItems(
                    first,
                    second))
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Foreach_joins_in_keyword_in_bundled_declarations_loop()
    {
        var input =
            """
            foreach (var (qualifiedName, declaration)
            in EnumerateBundledKernelModuleDeclarations(appCodeTree))
            {
                declarations[qualifiedName] = declaration;
            }
            """;

        var expected =
            """
            foreach (var (qualifiedName, declaration) in EnumerateBundledKernelModuleDeclarations(appCodeTree))
            {
                declarations[qualifiedName] = declaration;
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Foreach_keeps_in_keyword_with_end_of_multiline_deconstruction()
    {
        var input =
            """
            foreach (var (
                first,
                second)
                in items)
            {
                DoSomething();
            }
            """;

        var expected =
            """
            foreach (var (
                first,
                second) in items)
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("var item")]
    [InlineData("var (first, second)")]
    public void Foreach_preserves_directive_requiring_break_before_in_keyword(string variable)
    {
        var input =
            $$"""
            foreach ({{variable}}
            #if DEBUG
            #endif
                in items)
            {
                DoSomething();
            }
            """;

        var formatted = FormatCSharpScriptOrThrow(input);

        StripWhitespace(formatted).Should().Be(StripWhitespace(input));
        SyntaxFactory.ParseSyntaxTree(formatted).GetRoot().ContainsDiagnostics.Should().BeFalse();
        AssertFormattingIsStable(input, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var item")]
    [InlineData("foreach (var (first, second)")]
    public void Foreach_preserves_block_comment_before_in_keyword(string header)
    {
        var input =
            $$"""
            {{header}}
                /* Keep the variable comment */
            in items)
            {
                DoSomething();
            }
            """;

        var expected =
            $$"""
            {{header}} /* Keep the variable comment */ in items)
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var item")]
    [InlineData("foreach (var (first, second)")]
    public void Foreach_preserves_line_comment_requiring_break_before_in_keyword(string header)
    {
        var input =
            $$"""
            {{header}} // Keep the variable comment
                in items)
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("new[]")]
    [InlineData("new Option<int?>[]")]
    [InlineData("new List<Option<int?>>")]
    [InlineData("new List<Option<int?>>()")]
    public void Foreach_initializer_preserves_item_grouping_and_editor_indent(string creation)
    {
        var input =
            $$"""
            class Example
            {
                void Configure()
                {
                    foreach (var option in {{creation}}
                    {
                        viewportWidthOption, viewportHeightOption, // viewport options

                        screenWidthOption, screenHeightOption
                    })
                        SetCountParser(option);
                }
            }
            """;

        var expected =
            $$"""
            class Example
            {
                void Configure()
                {
                    foreach (var option in {{creation}}
                    {
                        viewportWidthOption, viewportHeightOption, // viewport options

                        screenWidthOption, screenHeightOption
                    })
                    {
                        SetCountParser(option);
                    }
                }
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("foreach")]
    [InlineData("await foreach")]
    public void Foreach_nested_initializers_align_with_their_creation_expressions(string keyword)
    {
        var input =
            $$"""
            class Example
            {
                void Process()
                {
                    {{keyword}} (var row in new[]
                        {
                            // Keep the rows comment
                            new[]
                            {
                                1, 2
                            },
                            new[] { 3, 4 }
                        })
                    {
                        ProcessRow(row);
                    }
                }
            }
            """;

        var expected =
            $$"""
            class Example
            {
                void Process()
                {
                    {{keyword}} (var row in new[]
                    {
                        // Keep the rows comment
                        new[]
                        {
                            1, 2
                        },
                        new[] { 3, 4 }
                    })
                    {
                        ProcessRow(row);
                    }
                }
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Theory]
    [InlineData("foreach (var (first, second) in")]
    [InlineData("await foreach (var (first, second) in")]
    [InlineData("foreach (var (first, second) /* pair */ in")]
    [InlineData("foreach (var (first, second) in /* pairs */")]
    public void Deconstructing_foreach_initializer_preserves_item_grouping_and_editor_indent(string header)
    {
        var input =
            $$"""
            {{header}} new[]
            {
                (1, 2), (3, 4)
            })
                DoSomething();
            """;

        var expected =
            $$"""
            {{header}} new[]
            {
                (1, 2), (3, 4)
            })
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var item in")]
    [InlineData("await foreach (var item in")]
    [InlineData("foreach (var (first, second) in")]
    [InlineData("await foreach (var (first, second) in")]
    public void Foreach_initializer_on_separate_line_does_not_double_indent(string header)
    {
        var input =
            $$"""
            {{header}}
                new[]
                {
                    first,
                    second
                })
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Deconstructing_foreach_preserves_comments_before_source_on_separate_line()
    {
        var input =
            """
            foreach (var (first, second) in
                // Keep this comment
                new[]
                {
                    (1, 2),
                    (3, 4)
                })
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("\n", 0, 4)]
    [InlineData("\r\n", 0, 4)]
    [InlineData("\n", 2, 4)]
    [InlineData("\r\n", 8, 4)]
    [InlineData("\n", 8, 12)]
    [InlineData("\r\n", 16, 12)]
    public void Foreach_initializer_reindent_preserves_raw_string_value_and_line_endings(
        string lineEnding,
        int blankLineSpaces,
        int originalIndent)
    {
        var input =
            """"
            foreach (var item in new[]
            {
                """
                first

                second
                """
            })
            {
                DoSomething();
            }
            """";

        input =
            input
            .Replace("\n    ", "\n" + new string(' ', originalIndent))
            .Replace("\n\n", "\n" + new string(' ', blankLineSpaces) + "\n")
            .Replace("\n", lineEnding);

        var originalLiteral =
            SyntaxFactory.ParseSyntaxTree(input).GetRoot()
            .DescendantNodes().OfType<LiteralExpressionSyntax>().Single();

        var formatted = FormatCSharpScriptOrThrow(input);
        var formattedRoot = SyntaxFactory.ParseSyntaxTree(formatted).GetRoot();
        var formattedLiteral = formattedRoot.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();

        formattedRoot.ContainsDiagnostics.Should().BeFalse();
        formattedLiteral.Token.ValueText.Should().Be(originalLiteral.Token.ValueText);
        formattedLiteral.Token.Text.Split('\n')[^1].Should().Be("    \"\"\"");

        AssertFormattingIsStable(input, scriptMode: true);
    }

    [Fact]
    public void Wraps_overlong_array_initializer_inside_a_call()
    {
        var input =
            """
            var result =
                CreateList(
                    new PineValueInProcess[] { value_157_15, value_157_16, value_157_10, value_157_18, value_157_11, value_157_20, value_157_12, value_157_22, value_157_13, value_157_24, value_157_14 });
            """;

        var expected =
            """
            var result =
                CreateList(
                    new PineValueInProcess[]
                    {
                        value_157_15,
                        value_157_16,
                        value_157_10,
                        value_157_18,
                        value_157_11,
                        value_157_20,
                        value_157_12,
                        value_157_22,
                        value_157_13,
                        value_157_24,
                        value_157_14
                    });
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Wraps_only_initializer_groups_that_exceed_the_line_limit()
    {
        var input =
            """
            var items =
                new[]
                {
                    left, right,
                    longElementNameNumberOne, longElementNameNumberTwo, longElementNameNumberThree, longElementNameNumberFour, longElementNameNumberFive,
                    first, last,
                };
            """;

        var expected =
            """
            var items =
                new[]
                {
                    left, right,
                    longElementNameNumberOne,
                    longElementNameNumberTwo,
                    longElementNameNumberThree,
                    longElementNameNumberFour,
                    longElementNameNumberFive,
                    first, last,
                };
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Multiline_initializer_preserves_items_that_share_a_closing_line()
    {
        var input =
            """
            var items =
                new[]
                {
                    Call(
                        first,
                        second), Other()
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Multiline_nested_collection_initializer_preserves_its_argument_grouping()
    {
        var input =
            """
            var items =
                new Dictionary<string, int>
                {
                    {
                        GetKey(
                            first,
                            second), 42
                    }
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("new[]")]
    [InlineData("new string[]")]
    [InlineData("new List<string>")]
    [InlineData("new List<string>()")]
    public void Multiline_initializer_preserves_grouped_module_names(string creation)
    {
        var input =
            $$"""
            var coreModules =
                {{creation}}
                {
                    "Basics", "List", "Maybe", "Result", "String", "Char", "Tuple",
                    "Array", "Dict", "Set", "Bitwise",
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("new Options")]
    [InlineData("new Options()")]
    [InlineData("new()")]
    [InlineData("options with")]
    public void Multiline_object_initializer_preserves_grouping_while_normalizing_indent(string creation)
    {
        var input =
            $$"""
            Options options =
                {{creation}}
            {
            Width = 10, Height = 20, // viewport

            Left = 30,
            Top = 40, Visible = true,
            };
            """;

        var expected =
            $$"""
            Options options =
                {{creation}}
                {
                    Width = 10, Height = 20, // viewport

                    Left = 30,
                    Top = 40, Visible = true,
                };
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Multiline_control_flow_header_preserves_body_comments_when_adding_braces()
    {
        var input =
            """
            if (Check(
                first,
                second))
                // Before body
                DoSomething(); // After body
            else
                Other();
            """;

        var expected =
            """
            if (Check(
                first,
                second))
            {
                // Before body
                DoSomething(); // After body
            }
            else
                Other();
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Else_if_with_multiline_header_gets_braces_without_changing_else_binding()
    {
        var input =
            """
            if (first)
                First();
            else if (Check(
                second,
                third))
                Second();
            else
                Third();
            """;

        var expected =
            """
            if (first)
                First();

            else if (Check(
                second,
                third))
            {
                Second();
            }
            else
                Third();
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Control_flow_header_wrapped_by_formatter_requires_braces()
    {
        var input =
            """
            if (Check(firstArgumentWithAVeryLongDescriptiveName, secondArgumentWithAVeryLongDescriptiveName, thirdArgumentWithAVeryLongDescriptiveName))
                DoSomething();
            """;

        var expected =
            """
            if (Check(
                firstArgumentWithAVeryLongDescriptiveName,
                secondArgumentWithAVeryLongDescriptiveName,
                thirdArgumentWithAVeryLongDescriptiveName))
            {
                DoSomething();
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }


    [Fact]
    public void If_with_multiline_body_gets_braces()
    {
        var input =
            """
            if (condition)
                CallMethod(
                    arg1,
                    arg2);
            """;

        var expected =
            """
            if (condition)
            {
                CallMethod(
                    arg1,
                    arg2);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }


    [Fact]
    public void Else_with_multiline_body_gets_braces()
    {
        var input =
            """
            if (condition)
            {
                A();
            }
            else
                OtherMethod(
                    arg1,
                    arg2);
            """;

        var expected =
            """
            if (condition)
            {
                A();
            }
            else
            {
                OtherMethod(
                    arg1,
                    arg2);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }


    [Fact]
    public void If_and_else_with_multiline_bodies_both_get_braces()
    {
        var input =
            """
            if (condition)
                CallMethod(
                    arg1,
                    arg2);
            else
                OtherMethod(
                    arg1,
                    arg2);
            """;

        var expected =
            """
            if (condition)
            {
                CallMethod(
                    arg1,
                    arg2);
            }
            else
            {
                OtherMethod(
                    arg1,
                    arg2);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }


    [Fact]
    public void If_with_multiline_body_already_in_block_stays_unchanged()
    {
        var input =
            """
            if (condition)
            {
                CallMethod(
                    arg1,
                    arg2);
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }


    [Fact]
    public void If_with_multiline_return_gets_braces()
    {
        var input =
            """
            if (condition)
                return SomeMethod(
                    arg1,
                    arg2);
            """;

        var expected =
            """
            if (condition)
            {
                return
                    SomeMethod(
                        arg1,
                        arg2);
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Switch_expression_preserves_blank_lines_between_arm_groups()
    {
        var input =
            """
            var r =
                o switch
                {
                    string s => s.Length,

                    int n => n,
                    double d => (int)d,

                    _ =>
                    0
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Switch_expression_throw_expression_indents_constructor_arg()
    {
        var input =
            """
            var r =
                o switch
                {
                    int n => n,

                    _ =>
                    throw new NotImplementedException(
                        "not implemented")
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Methods_separated_by_single_blank_line()
    {
        var input =
            """
            class C
            {
                void A()
                {
                }

                void B()
                {
                }
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Or_pattern_continuation_lines_have_consistent_indentation()
    {
        var input =
            """
            var r =
                o switch
                {
                    int or string or
                    double or float or
                    decimal =>
                    1,

                    _ =>
                    0
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Preserves_line_breaks_before_or_patterns_in_switch_expression_arms(bool scriptMode)
    {
        var input =
            """
            class C
            {
                public static StackEffect GetStackEffect(StackInstruction instruction) =>
                    instruction.Kind switch
                    {
                        StackInstructionKind.Local_Set_Literal
                        or StackInstructionKind.Local_Int_Add_Const
                        or StackInstructionKind.Jump_Const =>
                        new(PopCount: 0, PushCount: 0),

                        _ =>
                        throw new NotImplementedException()
                    };
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode);
    }

    [Theory]
    [InlineData("or")]
    [InlineData("and")]
    public void Binary_pattern_operators_on_separate_lines_have_consistent_indentation(string patternOperator)
    {
        var input =
            $$"""
            var r =
                o switch
                {
                    >= 0
                        {{patternOperator}}
                            <= 100 =>
                    true,

                    _ =>
                    false
                };
            """;

        var expected =
            $$"""
            var r =
                o switch
                {
                    >= 0
                    {{patternOperator}}
                    <= 100 =>
                    true,

                    _ =>
                    false
                };
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_expression_body_containing_switch_after_comment()
    {
        var input =
            """"
            public static readonly Lazy<string> ProgramExecutableFileName =
                new(() =>
                // Assembly.GetExecutingAssembly().Location for cases where process comes from `dotnet test`
                Assembly.GetExecutingAssembly().Location switch
                {
                    { Length: > 0 } executingAssemblyLocation =>
                    executingAssemblyLocation,

                    _ =>
                    Environment.ProcessPath ??
                    /*
                     * Do not rely on Environment.ProcessPath because it is often null:
                     * https://github.com/dotnet/runtime/issues/66323
                     * */
                    Process.GetCurrentProcess().MainModule!.FileName
                });
            """";

        var expectedOutput =
            """"
            public static readonly Lazy<string> ProgramExecutableFileName =
                new(
                    () =>
                    // Assembly.GetExecutingAssembly().Location for cases where process comes from `dotnet test`
                    Assembly.GetExecutingAssembly().Location switch
                    {
                        { Length: > 0 } executingAssemblyLocation =>
                        executingAssemblyLocation,

                        _ =>
                        Environment.ProcessPath ??
                        /*
                         * Do not rely on Environment.ProcessPath because it is often null:
                         * https://github.com/dotnet/runtime/issues/66323
                         * */
                        Process.GetCurrentProcess().MainModule!.FileName
                    });
            """";

        AssertFormattedSyntax(input, expectedOutput, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_else_if_operator_application()
    {
        var input =
            """"
            if (a)
            {
            }
            else if (this is Leaf thisLeaf &&
                     thisLeaf.Values.Length + newItems.Length <= MaxLeafSizeForConsolidation)
            {
            }
            """";

        var expectedOutput =
            """"
            if (a)
            {
            }
            else if (this is Leaf thisLeaf &&
                thisLeaf.Values.Length + newItems.Length <= MaxLeafSizeForConsolidation)
            {
            }
            """";

        AssertFormattedSyntax(input, expectedOutput, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_initializer()
    {
        var input =
            """"
            var types = new[]
            {
                typeof(object),
                typeof(Func<>),
                typeof(BigInteger),
                typeof(IImmutableList<>),
            };
            """";

        var expectedOutput =
            """"
            var types =
                new[]
                {
                    typeof(object),
                    typeof(Func<>),
                    typeof(BigInteger),
                    typeof(IImmutableList<>),
                };
            """";

        AssertFormattedSyntax(input, expectedOutput, scriptMode: true);
    }

    [Fact]
    public void Formats_lambda_breaking_to_new_line()
    {
        var input =
            """"
            var hasComments = brace.LeadingTrivia.Any(t =>
                !IsWhitespace(t) && !IsLineBreak(t));
            """";

        var expectedOutput =
            """"
            var hasComments =
                brace.LeadingTrivia.Any(
                    t =>
                    !IsWhitespace(t) && !IsLineBreak(t));
            """";

        AssertFormattedSyntax(input, expectedOutput, scriptMode: true);
    }

    [Fact]
    public void Breaks_nested_chain_exceeding_line_length_limit()
    {
        var input =
            """"
            var close = node.CloseBraceToken.WithLeadingTrivia(EnsureLeadingBreaks(node.CloseBraceToken.LeadingTrivia, 1, indent)).WithTrailingTrivia();
            """";

        var expectedOutput =
            """"
            var close =
                node.CloseBraceToken
                .WithLeadingTrivia(EnsureLeadingBreaks(node.CloseBraceToken.LeadingTrivia, 1, indent)).WithTrailingTrivia();
            """";

        AssertFormattedSyntax(input, expectedOutput, scriptMode: true);
    }

    [Fact]
    public void Preserves_coalesce_expression()
    {
        var input =
            """"
            var blockSyntax =
                (statementSyntax as BlockSyntax)
                ??
                SyntaxFactory.Block(statementSyntax);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Breaks_declaration_exceeding_line_length_in_block()
    {
        var input =
            """"
            {
                local_param_1_0 = local_param_1_0.PrependItems([PineValue.List([Test.blobBytesFromChar(local_param_1_1.GetHead())])]);
            }
            """";

        var expected =
            """"
            {
                local_param_1_0 =
                    local_param_1_0.PrependItems([PineValue.List([Test.blobBytesFromChar(local_param_1_1.GetHead())])]);
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Invocation_argument_list_exceeding_line_length_containing_member_access_to_preserve()
    {
        var input =
            """"
            return InferExpressionType(parenExpr.Expression.Value, parameterNames, parameterTypes, localBindingTypes, currentModuleName, functionReturnTypes);
            """";

        var expected =
            """"
            return
                InferExpressionType(
                    parenExpr.Expression.Value,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionReturnTypes);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Orders_using_directives_containing_alias_and_comments()
    {
        var input =
            """"
            using System;
            using System.Linq;
            using Pine.Core.Elm.ElmSyntax.SyntaxModel;

            using ModuleName = System.Collections.Generic.IReadOnlyList<string>;

            using SyntaxTypes = Pine.Core.Elm.ElmSyntax.Stil4mElmSyntax7;

            // Alias to avoid ambiguity with System.Range
            using Range = Pine.Core.Elm.ElmSyntax.SyntaxModel.Range;

            namespace Pine.Core.Elm.ElmCompilerInDotnet;
            """";

        var expected =
            """"
            using Pine.Core.Elm.ElmSyntax.SyntaxModel;
            using System;
            using System.Linq;

            using ModuleName = System.Collections.Generic.IReadOnlyList<string>;

            using SyntaxTypes = Pine.Core.Elm.ElmSyntax.Stil4mElmSyntax7;

            // Alias to avoid ambiguity with System.Range
            using Range = Pine.Core.Elm.ElmSyntax.SyntaxModel.Range;

            namespace Pine.Core.Elm.ElmCompilerInDotnet;
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Formats_switch_with_comments_at_end_of_arms()
    {
        var input =
            """"
            return pattern switch
            {
                SyntaxTypes.Pattern.ParenthesizedPattern p =>
                    AsConstantPattern(p.Pattern.Value),

                SyntaxTypes.Pattern.AllPattern =>
                    null, // Wildcard pattern contains no constant value

                SyntaxTypes.Pattern.VarPattern =>
                    null, // Variable pattern is not constant
            };
            """";

        var expected =
            """"
            return
                pattern switch
                {
                    SyntaxTypes.Pattern.ParenthesizedPattern p =>
                    AsConstantPattern(p.Pattern.Value),

                    SyntaxTypes.Pattern.AllPattern =>
                    null, // Wildcard pattern contains no constant value

                    SyntaxTypes.Pattern.VarPattern =>
                    null, // Variable pattern is not constant
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_return_with()
    {
        var input =
            """"
            return this with
            {
                TypeImportMap = mergedTypeImportMap,
                ValueImportMap = mergedValueImportMap,
                OperatorToFunction = operatorToFunction
            };
            """";

        var expected =
            """"
            return
                this with
                {
                    TypeImportMap = mergedTypeImportMap,
                    ValueImportMap = mergedValueImportMap,
                    OperatorToFunction = operatorToFunction
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_invocation_argument_list_with_comment_at_end_of_argument()
    {
        var input =
            """"
            var (collectedVars, errors) = CollectPatternVariablesWithShadowCheck(
                arg.Value,
                arg.Range,
                context.ModuleLevelDeclarations, // Check against module-level declarations
                parameterVariables);
            """";

        var expected =
            """"
            var (collectedVars, errors) =
                CollectPatternVariablesWithShadowCheck(
                    arg.Value,
                    arg.Range,
                    context.ModuleLevelDeclarations, // Check against module-level declarations
                    parameterVariables);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_spacing_between_statements_in_switch_statement_switch_section()
    {
        var input =
            """"
            switch (abc)
            {
                case 123:

                    if (def)
                    {
                    }

                    break;
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_argument_list_single_line_on_dedicated_line()
    {
        var input =
            """"
            private static ElmValue ApplyWithPineArgs(
                PineValue functionValue, params PineValue[] pineArgs) =>
                FromPine(CoreLibraryTestHelper.ApplyGenericPine(functionValue, pineArgs));
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_switch_section_when_clause()
    {
        var input =
            """"
            switch ((expected, actual))
            {
                case (InferredType.TupleType expTuple, InferredType.TupleType actTuple) when expTuple.ElementTypes.Count == actTuple.ElementTypes.Count:
                    for (var i = 0; i < expTuple.ElementTypes.Count; i++)
                    {
                        CollectTypeVariableSubstitutions(expTuple.ElementTypes[i], actTuple.ElementTypes[i], substitutions);
                    }
                    break;

            }
            """";

        var expected =
            """"
            switch ((expected, actual))
            {
                case (InferredType.TupleType expTuple, InferredType.TupleType actTuple)
                when expTuple.ElementTypes.Count == actTuple.ElementTypes.Count:

                    for (var i = 0; i < expTuple.ElementTypes.Count; i++)
                    {
                        CollectTypeVariableSubstitutions(expTuple.ElementTypes[i], actTuple.ElementTypes[i], substitutions);
                    }

                    break;

            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_empty_lines_in_object_initializer()
    {
        var input =
            """"
            private static readonly Dictionary<string, OperatorTypeConstraints> s_operatorConstraints =
                new()
                {
                    // Integer division forces Int type
                    ["//"] = new(ResultType: s_intType, LeftOperandType: s_intType, RightOperandType: s_intType),

                    // Float division forces Float type
                    ["/"] = new(ResultType: s_floatType, LeftOperandType: s_floatType, RightOperandType: s_floatType),

                    // Logical operators force Bool on everything
                    ["&&"] = new(ResultType: s_boolType, LeftOperandType: s_boolType, RightOperandType: s_boolType),
                    ["||"] = new(ResultType: s_boolType, LeftOperandType: s_boolType, RightOperandType: s_boolType),
                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_return_with_on_single_line()
    {
        var input =
            """"
            return module with { Declarations = newDeclarations };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_invocation_exceeding_line_length_with_argument_chain_to_preserve()
    {
        var input =
            """"
            var isRecursive = IsRecursiveFunction(funcKey, funcInfo.Function, functions, ImmutableHashSet<(ModuleName, string)>.Empty.WithComparer(s_moduleNameTupleComparer));
            """";

        var expected =
            """"
            var isRecursive =
                IsRecursiveFunction(
                    funcKey,
                    funcInfo.Function,
                    functions,
                    ImmutableHashSet<(ModuleName, string)>.Empty.WithComparer(s_moduleNameTupleComparer));
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_collection_exceeding_line_length_containing_member_access_invocations()
    {
        var input =
            """"
            public static CoreFunctionInfo? GetBasicsFunctionInfo(string functionName)
            {
                return functionName switch
                {
                    // (+) : number -> number -> number
                    "add" => new CoreFunctionInfo(
                        [TypeInference.InferredType.Number(), TypeInference.InferredType.Number(), TypeInference.InferredType.Number()],
                        args => Generic_Add(args[0], args[1])),
                };
            }
            """";

        var expected =
            """"
            public static CoreFunctionInfo? GetBasicsFunctionInfo(string functionName)
            {
                return functionName switch
                {
                    // (+) : number -> number -> number
                    "add" =>
                    new CoreFunctionInfo(
                        [
                        TypeInference.InferredType.Number(),
                        TypeInference.InferredType.Number(),
                        TypeInference.InferredType.Number()
                        ],
                        args => Generic_Add(args[0], args[1])),
                };
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_switch_arm_containing_chain_spanning_multiple_lines()
    {
        var input =
            """"
            private static CanonicalizationResult<Node<SyntaxTypes.Expression>> CanonicalizeExpressionNode(
                Node<SyntaxTypes.Expression> exprNode,
                CanonicalizationContext context)
            {
                var expr = exprNode.Value;

                var canonicalizedExpr =
                    expr switch
                    {
                        SyntaxTypes.Expression.Integer integer =>
                            NoErrors((SyntaxTypes.Expression)integer),

                        SyntaxTypes.Expression.ListExpr list =>
                            CanonicalizationResultExtensions.ConcatMap(list.Elements, e => CanonicalizeExpressionNode(e, context))
                                .MapValue(elements => (SyntaxTypes.Expression)new SyntaxTypes.Expression.ListExpr([.. elements])),
                    };

                return canonicalizedExpr.MapValue(expr => new Node<SyntaxTypes.Expression>(exprNode.Range, expr));
            }
            """";

        var expected =
            """"
            private static CanonicalizationResult<Node<SyntaxTypes.Expression>> CanonicalizeExpressionNode(
                Node<SyntaxTypes.Expression> exprNode,
                CanonicalizationContext context)
            {
                var expr = exprNode.Value;

                var canonicalizedExpr =
                    expr switch
                    {
                        SyntaxTypes.Expression.Integer integer =>
                        NoErrors((SyntaxTypes.Expression)integer),

                        SyntaxTypes.Expression.ListExpr list =>
                        CanonicalizationResultExtensions.ConcatMap(list.Elements, e => CanonicalizeExpressionNode(e, context))
                        .MapValue(elements => (SyntaxTypes.Expression)new SyntaxTypes.Expression.ListExpr([.. elements])),
                    };

                return canonicalizedExpr.MapValue(expr => new Node<SyntaxTypes.Expression>(exprNode.Range, expr));
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_empty_lines_in_collection()
    {
        var input =
            """"
            return new ElmValue.ElmRecord(
                [
                    ("name",
                    ElmValue.StringInstance(exposedType.Name)),

                    ("open",
                    EncodeMaybe(EncodeRange, exposedType.Open)),
                ]);
            """";

        var expected =
            """"
            return
                new ElmValue.ElmRecord(
                    [
                        ("name",
                        ElmValue.StringInstance(exposedType.Name)),

                        ("open",
                        EncodeMaybe(EncodeRange, exposedType.Open)),
                    ]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_two_empty_lines_after_namespace_declaration()
    {
        var input =
            """"
            namespace Pine.Core;


            public record ParsedComment();
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Preserves_consecutive_statements_after_comment()
    {
        var input =
            """"
            // Exposing on same line - format it properly
            currentContext = currentContext.AdvanceSpaceSeparator(); // space before "exposing"
            var exposingTokenLoc = currentContext.CurrentLocation();
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_consecutive_statements_after_comment_in_method()
    {
        var input =
            """"
            void M()
            {
                // Decimal integer
                var decValue = long.Parse(literalText);
                return new Expression.Integer(decValue);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_consecutive_statements_in_if_and_else_blocks()
    {
        var input =
            """"
            if (isFirstItem)
            {
                // First item - format without leading separator
                var result = formatItem(item, currentContext);
                allFormattedItems.Add(result.FormattedNode);
                isFirstItem = false;
            }
            else
            {
                // Subsequent items - add separator
                var separatorLoc = currentContext.CurrentLocation();
                currentContext = currentContext.Advance(Keywords.Comma.Length).AdvanceSpaceSeparator();
                var result = formatItem(item, currentContext);
                restItems.Add((separatorLoc, result.FormattedNode));
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_conditional_containing_chains_exceeding_line_length()
    {
        var input =
            """"
            if (a is 0)
            {
                if (b is 0)
                {
                    if (c is 0)
                    {
                        if (i is 0)
                        {
                            var commentsAfterEqualsOnSameLine = constructorOnSameRowAsEquals
                                ? commentQueries.GetOnRowBetweenColumns(equalsRow, equalsColumn, constructor.Range.Start.Column).ToList()
                                : [.. commentQueries.GetOnRowAfterColumn(equalsRow, equalsColumn)];
                        }
                    }
                }
            }
            """";

        var expected =
            """"
            if (a is 0)
            {
                if (b is 0)
                {
                    if (c is 0)
                    {
                        if (i is 0)
                        {
                            var commentsAfterEqualsOnSameLine =
                                constructorOnSameRowAsEquals
                                ?
                                commentQueries.GetOnRowBetweenColumns(equalsRow, equalsColumn, constructor.Range.Start.Column)
                                .ToList()
                                :
                                [.. commentQueries.GetOnRowAfterColumn(equalsRow, equalsColumn)];
                        }
                    }
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_indent_in_multiline_comment()
    {
        var input =
            """"
            public static InfixOperatorInfo GetInfo(string symbol) =>
                /*
                 * module Basics:
                 * ----
                infix right 0 (<|) = apL
                infix left  0 (|>) = apR
                 * */

                 1234;
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_space_between_infix_operator_and_comment()
    {
        var input =
            """"
            var hasInterveningComments = allComments.Any(c =>
                !c.Lexeme.StartsWith("{-|") && // not a doc comment
                c.Start.Row > commentToken.End.Row && // after this doc comment
                c.Start.Row < Peek.Start.Row); // before the declaration
            """";

        var expected =
            """"
            var hasInterveningComments =
                allComments.Any(
                    c =>
                    !c.Lexeme.StartsWith("{-|") && // not a doc comment
                    c.Start.Row > commentToken.End.Row && // after this doc comment
                    c.Start.Row < Peek.Start.Row); // before the declaration
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_collection_containing_lambda()
    {
        var input =
            """"
            return
            [.. ConsumeWhileLazy(
                token =>
                token.Type is TokenType.Comment ||
                token.Type is TokenType.Whitespace ||
                token.Type is TokenType.Newline)
            ];
            """";

        var expected =
            """"
            return
                [
                .. ConsumeWhileLazy(
                    token =>
                    token.Type is TokenType.Comment ||
                    token.Type is TokenType.Whitespace ||
                    token.Type is TokenType.Newline)
                ];
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Indents_item_in_collection_in_case_section()
    {
        /*
         * Apparently Visual Studio has a specific rule here indenting the collection item
         * further than it does in other cases.
         * However, we deviate here from Visual Studio for better consistency and simplicity.
         * */

        var input =
            """"
            private static Node<ExpressionSyntax> FormatExpression(Node<ExpressionSyntax> node)
            {
                var formattedValue = node.Value switch
                {
                    ExpressionSyntax.Application app =>
                    FormatApplication(node.Range, app),

                    ExpressionSyntax.CaseExpression caseExpr =>
                    new ExpressionSyntax.CaseExpression(
                        new CaseBlock(
                            CaseTokenLocation: caseExpr.CaseBlock.CaseTokenLocation,
                            Expression: caseExpr.CaseBlock.Expression,
                            OfTokenLocation: caseExpr.CaseBlock.OfTokenLocation,
                            Cases: [.. caseExpr.CaseBlock.Cases.Select(c => c with
                            {
                                Expression = FormatExpression(c.Expression)
                            })])),

                    ExpressionSyntax.FunctionOrValue funcOrVal =>
                    funcOrVal,
                };
            }
            """";

        var expected =
            """"
            private static Node<ExpressionSyntax> FormatExpression(Node<ExpressionSyntax> node)
            {
                var formattedValue =
                    node.Value switch
                    {
                        ExpressionSyntax.Application app =>
                        FormatApplication(node.Range, app),

                        ExpressionSyntax.CaseExpression caseExpr =>
                        new ExpressionSyntax.CaseExpression(
                            new CaseBlock(
                                CaseTokenLocation: caseExpr.CaseBlock.CaseTokenLocation,
                                Expression: caseExpr.CaseBlock.Expression,
                                OfTokenLocation: caseExpr.CaseBlock.OfTokenLocation,
                                Cases:
                                [
                                    .. caseExpr.CaseBlock.Cases.Select(
                                        c => c with
                                        {
                                            Expression = FormatExpression(c.Expression)
                                        })
                                ])),

                        ExpressionSyntax.FunctionOrValue funcOrVal =>
                        funcOrVal,
                    };
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_elseif_expression_and_comment()
    {
        var input =
            """"
            foreach (var ch in text)
            {
                if (ch is '\n')
                {
                    CurrentRow++;
                    CurrentColumn = 1;
                }
                else if (ch is not '\r') // Skip CR when counting position
                {
                    CurrentColumn++;
                }
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_empty_line_between_multiline_comment_and_using_directives()
    {
        var input =
            """"
            using Pine.Core.Elm.ElmSyntax.SyntaxModel;

            /*
             * Types for modelling parsed concrete syntax, based on
             * https://github.com/stil4m/elm-syntax/tree/58671250026416cdae72100bb0c67da17dec92ee/src/Elm/Syntax
             * */

            using ModuleName = System.Collections.Generic.IReadOnlyList<string>;

            namespace Pine.Core.Elm.ElmSyntax.Stil4mElmSyntax7;
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Preserves_empty_line_between_arguments()
    {
        var input =
            """"
            return
                ParseModuleName(blobContentAsString)
                .Unpack(
                    fromErr: _ =>
                    Maybe<(IReadOnlyList<string> path, string content)>.nothing(),

                    fromOk: moduleName =>
                    (blobPathAndContent.path, blobContentAsString));
            """";

        var expected =
            """
            return
                ParseModuleName(blobContentAsString)
                .Unpack(
                    fromErr:
                    _ =>
                    Maybe<(IReadOnlyList<string> path, string content)>.nothing(),

                    fromOk:
                    moduleName =>
                    (blobPathAndContent.path, blobContentAsString));
            """;

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Indents_tuple_items_in_collection()
    {
        var input =
            """"
            t = ElmValue.TagInstance(
                "PortModule",
                [new ElmValue.ElmRecord(
                    [
                    ("exposingList",
                    EncodeNode(EncodeExposing, moduleData.ModuleData.ExposingList)),
                    ("moduleName",
                    EncodeNode(EncodeModuleName, moduleData.ModuleData.ModuleName)),
                    ])
                ]);
            """";

        var expected =
            """"
            t =
                ElmValue.TagInstance(
                    "PortModule",
                    [
                        new ElmValue.ElmRecord(
                            [
                            ("exposingList",
                            EncodeNode(EncodeExposing, moduleData.ModuleData.ExposingList)),
                            ("moduleName",
                            EncodeNode(EncodeModuleName, moduleData.ModuleData.ModuleName)),
                            ])
                    ]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_indents_expression_body_in_property()
    {
        var input =
            """"
            public int Count => this switch
            {
                Empty =>
                0,

                NonEmpty nonEmpty =>
                1 + nonEmpty.Rest.Count,
            };
            """";

        var expected =
            """"
            public int Count =>
                this switch
                {
                    Empty =>
                    0,

                    NonEmpty nonEmpty =>
                    1 + nonEmpty.Rest.Count,
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_comments_after_if_token_and_else_token()
    {
        var input =
            """"
            if (entry.Mode is "40000") // Directory
            {
                CollectBlobShasFromTree(entry.HashBase16, getObjectBySHA1, blobShas);
            }
            else // File (blob)
            {
                blobShas.Add(entry.HashBase16);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_invocation_on_return_value_method_name_on_same_line()
    {
        var input =
            """"
            subtreeObject.Type.Should().Be(
                PackFile.ObjectType.Tree,
                "Navigated path should point to a tree");

            rendered.Trim().Should().Be(
                expectedTokensModuleText.Trim());
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_invocation_on_return_value_exceeding_line_length_preserving_method_name_on_same_line()
    {
        var input =
            """"
            currentSha.Should().Be("377a8477cff1f2c40108634b524dcf80a3e41db1", "First commit should be the start commit. Found unexpected hash.");

            directObj.Data.Span.SequenceEqual(indexBasedObj.Data.Span).Should().BeTrue($"Object {sha1} should have the same data in both parsing methods");
            """";

        var expected =
            """"
            currentSha.Should().Be(
                "377a8477cff1f2c40108634b524dcf80a3e41db1",
                "First commit should be the start commit. Found unexpected hash.");

            directObj.Data.Span.SequenceEqual(indexBasedObj.Data.Span).Should().BeTrue(
                $"Object {sha1} should have the same data in both parsing methods");
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_return_statement_anonymous_object_creation_expression_multiline()
    {
        var input =
            """"
            return new
            {
                @int = value,
                int_low32 = asInt32,
            };
            """";

        var expected =
            """"
            return
                new
                {
                    @int = value,
                    int_low32 = asInt32,
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_return_statement_object_creation_expression_argument_list_multiline()
    {
        var input =
            """"
            return new UITreeNode.Bunch
            (
                entriesOfInterest: entriesOfInterestJObject
            );
            """";

        var expected =
            """"
            return
                new UITreeNode.Bunch(
                    entriesOfInterest: entriesOfInterestJObject);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_declaration_statement_object_creation_expression_argument_list_multiline()
    {
        var input =
            """"
            var genericRepresentation = new UITreeNode.DictEntryValueGenericRepresentation
            (
                address: valueOjectAddress,
                pythonObjectTypeName: value_pythonTypeName
            );
            """";

        var expected =
            """"
            var genericRepresentation =
                new UITreeNode.DictEntryValueGenericRepresentation(
                    address: valueOjectAddress,
                    pythonObjectTypeName: value_pythonTypeName);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_declaration_equals_value_multiline()
    {
        var input =
            """"
            readonly IImmutableList<SampleMemoryRegion> memoryRegionsOrderedByAddress =
                    memoryRegions
                    .OrderBy(memoryRegion => memoryRegion.baseAddress)
                    .ToImmutableList();
            """";

        var expected =
            """"
            readonly IImmutableList<SampleMemoryRegion> memoryRegionsOrderedByAddress =
                memoryRegions
                .OrderBy(memoryRegion => memoryRegion.baseAddress)
                .ToImmutableList();
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_chain_including_invocation_exceeding_line_length()
    {
        var input =
            """"
            var processIdParam =
            saveProcessSampleCmd.Option("--pid", "[Required] Id of the Windows process to read from.", CommandOptionType.SingleValue).IsRequired(errorMessage: "From which process should I read?");
            """";

        var expected =
            """"
            var processIdParam =
                saveProcessSampleCmd.Option(
                    "--pid",
                    "[Required] Id of the Windows process to read from.",
                    CommandOptionType.SingleValue)
                .IsRequired(errorMessage: "From which process should I read?");
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_method_return_statement_switch_expression()
    {
        var input =
            """"
            private static SyntaxNode FormatNode(SyntaxNode node, int indent)
            {
                return
                    node switch
                    {
                        CompilationUnitSyntax n => FormatCompilationUnit(n, indent),

                        // Declarations
                        FileScopedNamespaceDeclarationSyntax n => FormatFileScopedNamespace(n, indent)
                    };
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_nested_invocation_array_creation_initializer_multi_line()
    {
        var input =
            """"
            return
                SyntaxFactory.InvocationExpression(
                    SyntaxFactory.MemberAccessExpression(
                        SyntaxKind.SimpleMemberAccessExpression,
                        CompileTypeSyntax.TypeSyntaxFromType(
                            typeof(PineValueExtension),
                            declarationSyntaxContext),
                        SyntaxFactory.IdentifierName(nameof(PineValueExtension.ValueFromPathOrEmptyList))))
                .WithArgumentList(
                    SyntaxFactory.ArgumentList(
                        SyntaxFactory.SeparatedList<ArgumentSyntax>(new SyntaxNodeOrToken[]
                        {
                            SyntaxFactory.Argument(compositionExpr),
                            SyntaxFactory.Token(SyntaxKind.CommaToken),
                            SyntaxFactory.Argument(pathCollectionExpr)
                        })));
            """";

        var expected =
            """"
            return
                SyntaxFactory.InvocationExpression(
                    SyntaxFactory.MemberAccessExpression(
                        SyntaxKind.SimpleMemberAccessExpression,
                        CompileTypeSyntax.TypeSyntaxFromType(
                            typeof(PineValueExtension),
                            declarationSyntaxContext),
                        SyntaxFactory.IdentifierName(nameof(PineValueExtension.ValueFromPathOrEmptyList))))
                .WithArgumentList(
                    SyntaxFactory.ArgumentList(
                        SyntaxFactory.SeparatedList<ArgumentSyntax>(
                            new SyntaxNodeOrToken[]
                            {
                                SyntaxFactory.Argument(compositionExpr),
                                SyntaxFactory.Token(SyntaxKind.CommaToken),
                                SyntaxFactory.Argument(pathCollectionExpr)
                            })));
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_extra_empty_line_after_comment_in_switch()
    {
        var input =
            """"
            private static int SpecificityRank(KernelFunctionParameterType t) =>
                t switch
                {
                    // More specific gets a higher rank

                    KernelFunctionParameterType.Integer =>
                    3,

                    KernelFunctionParameterType.SpanGeneric =>
                    2
                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_cast_invocation_argument_lambda_invocation()
    {
        var input =
            """"
            return
                classDeclarations
                .ToFrozenDictionary(
                    cd => FilePathFromClassDeclaration(cd.declSyntax, [.. namespacePrefix, .. cd.namespaces]),
                    cd =>
                    (ReadOnlyMemory<byte>)
                        Encoding.UTF8.GetBytes(
                            BuildCompilationUnitSyntax(
                                cd.declSyntax,
                                staticProgram.DeclarationSyntaxContext,
                                [.. namespacePrefix, .. cd.namespaces]).ToFullString())
                        .AsMemory(),
                    comparer:
                    EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());
            """";

        var expected =
            """"
            return
                classDeclarations
                .ToFrozenDictionary(
                    cd => FilePathFromClassDeclaration(cd.declSyntax, [.. namespacePrefix, .. cd.namespaces]),
                    cd =>
                    (ReadOnlyMemory<byte>)
                    Encoding.UTF8.GetBytes(
                        BuildCompilationUnitSyntax(
                            cd.declSyntax,
                            staticProgram.DeclarationSyntaxContext,
                            [.. namespacePrefix, .. cd.namespaces]).ToFullString())
                    .AsMemory(),
                    comparer:
                    EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_invocation_argument_containing_multiline_string_literal()
    {
        var input =
            """""
            var scenario = TestCase.DefaultAppWithoutPackages(
            [
                """"
                module Test exposing (..)


                alfa =
                    41

                """",
            ]);
            """"";

        var expected =
            """"""
            var scenario =
                TestCase.DefaultAppWithoutPackages(
                    [
                        """"
                        module Test exposing (..)


                        alfa =
                            41

                        """",
                    ]);
            """""";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_invocation_on_return_value()
    {
        var input =
            """"
            var (finalResult, _) =
                ElmCompilerTestHelper.CreateFunctionValueInvocationDelegate(firstApplied.returnValue, parseCache)
                ([
                    StringEncoding.ValueFromString("middle"),
                    IntegerEncoding.EncodeSignedInteger(30)
                ]);
            """";

        var expected =
            """"
            var (finalResult, _) =
                ElmCompilerTestHelper.CreateFunctionValueInvocationDelegate(firstApplied.returnValue, parseCache)(
                    [
                        StringEncoding.ValueFromString("middle"),
                        IntegerEncoding.EncodeSignedInteger(30)
                    ]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_if_block_condition_invocation_lambda_exceeding_line_length()
    {
        var input =
            """"
            {
                if (observedSetInitial.Any(entry => entry.origExpr == current.expr && entry.constraint.Equals(current.envValueClass)))
                    continue;
            }
            """";

        var expected =
            """"
            {
                if (observedSetInitial.Any(
                    entry => entry.origExpr == current.expr && entry.constraint.Equals(current.envValueClass)))
                {
                    continue;
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_if_block_condition_invocation_lambda_exceeding_line_length_twice()
    {
        var input =
            """"
            {
                if (observedSetInitial.Any(entry => entry.origExpr == current.expr && entry.constraint.Equals(current.envValueClass && and_another_condition)))
                    continue;
            }
            """";

        var expected =
            """"
            {
                if (observedSetInitial.Any(
                    entry =>
                    entry.origExpr == current.expr && entry.constraint.Equals(current.envValueClass && and_another_condition)))
                {
                    continue;
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_if_block_condition_invocation_lambda_exceeding_line_length_trice()
    {
        var input =
            """"
            {
                if (observedSetInitial.Any(entry => entry.origExpr == current.expr && entry.constraint.Equals(current.envValueClass && and_another_condition && and_yet_another)))
                    continue;
            }
            """";

        var expected =
            """"
            {
                if (observedSetInitial.Any(
                    entry =>
                    entry.origExpr == current.expr &&
                    entry.constraint.Equals(current.envValueClass && and_another_condition && and_yet_another)))
                {
                    continue;
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_method_chain_with_trailing_comment()
    {
        var input =
            """"
            var shortenedParams =
                allImplicitParam
                .Select(p => (IReadOnlyList<int>)[.. p.Take(2)]) // Take at most 2 elements from each implicit param path
                .Distinct(IntPathEqualityComparer.Instance);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_invocation_argument_list_containing_lambda()
    {
        var input =
            """"
            var reducedExpression =
                ReducePineExpression.TransformPineExpressionWithOptionalReplacement(
                findReplacement:
                expr =>
                {
                    return recursionResult.expr;
                },
                expression).expr;
            """";

        var expected =
            """"
            var reducedExpression =
                ReducePineExpression.TransformPineExpressionWithOptionalReplacement(
                    findReplacement:
                    expr =>
                    {
                        return recursionResult.expr;
                    },
                    expression).expr;
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_objection_creation_argument_list()
    {
        var input =
            """"
            public static StaticProgramParserConfig<IdentifierT> OptionalNullRequiredThrow(
                Func<IEnumerable<IdentifierT>, string> describeContext)
                =>
                new(
                    IdentifyInstanceRequired:
                        (context, value) =>
                        {
                            throw new InvalidOperationException(
                                $"No identifier provided for required instance in context {describeContext(context)} and value {value}.");
                        },

                    IdentifyInstanceOptional:
                        (context, value) => null,

                    IdentifyCrash:
                        (context, origin) =>
                        {
                            throw new InvalidOperationException(
                                $"No identifier provided for crash in context {describeContext(context)}");
                        });
            """";

        var expected =
            """"
            public static StaticProgramParserConfig<IdentifierT> OptionalNullRequiredThrow(
                Func<IEnumerable<IdentifierT>, string> describeContext)
                =>
                new(
                    IdentifyInstanceRequired:
                    (context, value) =>
                    {
                        throw new InvalidOperationException(
                            $"No identifier provided for required instance in context {describeContext(context)} and value {value}.");
                    },

                    IdentifyInstanceOptional:
                    (context, value) => null,

                    IdentifyCrash:
                    (context, origin) =>
                    {
                        throw new InvalidOperationException(
                            $"No identifier provided for crash in context {describeContext(context)}");
                    });
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_comment_after_switch_statement_section()
    {
        var input =
            """"
            private static void CollectPatternNamesRecursive(SyntaxTypes.Pattern pattern, HashSet<string> names)
            {
                switch (pattern)
                {
                    case SyntaxTypes.Pattern.ParenthesizedPattern parenPattern:
                        CollectPatternNamesRecursive(parenPattern.Pattern.Value, names);
                        break;


                        // Other pattern types don't introduce names
                }
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_object_creation_with_collection_initializer_on_new_line()
    {
        var input =
            """"
            var items = new List<PineValueInProcess> {
                PineValueInProcess.Create(PineValue.Blob([1])),
                PineValueInProcess.Create(PineValue.Blob([3]))
            };
            """";

        var expected =
            """"
            var items =
                new List<PineValueInProcess>
                {
                    PineValueInProcess.Create(PineValue.Blob([1])),
                    PineValueInProcess.Create(PineValue.Blob([3]))
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_collection_initializer_with_anonymous_object_creation()
    {
        var input =
            """"
            var testCases = new[]
            {
                new
                {
                    expression = (Expression)
                    Expression.LiteralInstance(PineValue.Blob([1, 4, 7])),
                    environment = PineValue.EmptyList,

                    expected = Result<string, PineValue>.ok(
                        PineValue.Blob([1, 4, 7]))
                }
            };
            """";

        var expected =
            """"
            var testCases =
                new[]
                {
                    new
                    {
                        expression = (Expression)
                        Expression.LiteralInstance(PineValue.Blob([1, 4, 7])),
                        environment = PineValue.EmptyList,

                        expected =
                        Result<string, PineValue>.ok(
                            PineValue.Blob([1, 4, 7]))
                    }
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_object_creation_with_initializer_with_trailing_comment()
    {
        var input =
            """"
            var files = new Dictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>
            {
                { new[] { "test.txt" }, new byte[] { 72, 101, 108, 108, 111 } }   // "Hello"
            };
            """";

        var expected =
            """"
            var files =
                new Dictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>
                {
                    { new[] { "test.txt" }, new byte[] { 72, 101, 108, 108, 111 } } // "Hello"
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_switch_statement_section_in_member_invocation_chain()
    {
        var input =
            """"
            private static CanonicalizationResult<SyntaxTypes.TypeAnnotation> CanonicalizeTypeAnnotation(
                SyntaxTypes.TypeAnnotation type,
                CanonicalizationContext context) =>
                type switch
                {
                    SyntaxTypes.TypeAnnotation.GenericType genericType =>
                        NoErrors<SyntaxTypes.TypeAnnotation>(genericType), // Generic types don't need canonicalization

                    SyntaxTypes.TypeAnnotation.Typed typed =>
                        CanonicalizeTypedAnnotation(typed, context)
                        .MapValue(t => (SyntaxTypes.TypeAnnotation)t)
                };
            """";

        var expected =
            """"
            private static CanonicalizationResult<SyntaxTypes.TypeAnnotation> CanonicalizeTypeAnnotation(
                SyntaxTypes.TypeAnnotation type,
                CanonicalizationContext context) =>
                type switch
                {
                    SyntaxTypes.TypeAnnotation.GenericType genericType =>
                    NoErrors<SyntaxTypes.TypeAnnotation>(genericType), // Generic types don't need canonicalization

                    SyntaxTypes.TypeAnnotation.Typed typed =>
                    CanonicalizeTypedAnnotation(typed, context)
                    .MapValue(t => (SyntaxTypes.TypeAnnotation)t)
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Pretty_print_breaks_parameter_list_exceeding_line_length()
    {
        var input =
            """"
            private static FileScopedNamespaceDeclarationSyntax FormatFileScopedNamespace(FileScopedNamespaceDeclarationSyntax node, FormatContext ctx)
            {
            }
            """";

        var expected =
            """"
            private static FileScopedNamespaceDeclarationSyntax FormatFileScopedNamespace(
                FileScopedNamespaceDeclarationSyntax node,
                FormatContext ctx)
            {
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Inserts_empty_lines_around_pragma()
    {
        var input =
            """"
            namespace Pine.Core.Internal;

            using static Core.KernelFunction;
            #pragma warning disable IDE1006
            public class Typename
            {
            }
            """";

        var expected =
            """"
            namespace Pine.Core.Internal;
            
            using static Core.KernelFunction;
            
            #pragma warning disable IDE1006
            
            public class Typename
            {
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Formats_empty_catch_block_brace_on_new_line()
    {
        var input =
            """"
            try
            {
                fromZipArchive =
                    FileTree.FromSetOfFilesWithCommonFilePath(
                        ZipArchive.EntriesFromZipArchive(blobContent));
            }
            catch { }
            """";

        var expected =
            """"
            try
            {
                fromZipArchive =
                    FileTree.FromSetOfFilesWithCommonFilePath(
                        ZipArchive.EntriesFromZipArchive(blobContent));
            }
            catch
            { }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_filter_after_catch_keyword()
    {
        var input =
            """"
            try { } // Important.
            catch /* Reason. */ when (condition) { }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_comments_after_catch_keywords()
    {
        var input =
            """"
            try
            {
                Use();
            }
            catch /* Reason. */ (Exception)
            {
            }

            try
            {
                Use();
            }
            catch /* Reason. */
            { }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_conditional_containing_trailing_comment()
    {
        var input =
            """"
            var effectiveBaseRef = chainBaseColumn.HasValue
                ? context  // If chain base provided, context is already at that position
                : context.SetIndentToCurrentColumn();
            """";

        var expected =
            """"
            var effectiveBaseRef =
                chainBaseColumn.HasValue
                ?
                context // If chain base provided, context is already at that position
                :
                context.SetIndentToCurrentColumn();
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_array_creation_initializer_multiline_comment_indent()
    {
        var input =
            """"            
            private static readonly FrozenSet<DeclQualifiedName> s_includedDeclarationsDefault =
                new[]
                {
                    new DeclQualifiedName(["Pine2024"], "stringFromValue"),
                    new DeclQualifiedName(["Pine2024"], "valueFromString"),

                    /*
                     * Would benefit more from memoization, not clear which variant is more efficient at the moment.
                     * 
                    new DeclQualifiedName(["Pine2024"], "evaluateExpression"),
                    new DeclQualifiedName(["Pine2024"], "encodeExpressionAsValue"),
                    */
                }
                .ToFrozenSet();
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Normalizes_indent_in_collection_spread_elements_chains()
    {
        var input =
            """"            
            var outerEnvClass =
                PineValueClass.Create(
                    [
                     ..functionRecord.EnvFunctions.ToArray()
                         .Select((envFuncValue, index) =>
                         new KeyValuePair<IReadOnlyList<int>, PineValue>(
                             [0, index],
                             envFuncValue)),

                     ..arguments.Select((argValue, argIndex) =>
                         new KeyValuePair<IReadOnlyList<int>, PineValue>(
                             [1 + argIndex],
                             argValue)),
                     ]);
            """";

        var expected =
            """"
            var outerEnvClass =
                PineValueClass.Create(
                    [
                    ..functionRecord.EnvFunctions.ToArray()
                    .Select(
                        (envFuncValue, index) =>
                        new KeyValuePair<IReadOnlyList<int>, PineValue>(
                            [0, index],
                            envFuncValue)),

                    ..arguments.Select(
                        (argValue, argIndex) =>
                        new KeyValuePair<IReadOnlyList<int>, PineValue>(
                            [1 + argIndex],
                            argValue)),
                    ]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_member_access_chain_invocation_lambda_containing_multiline_comment()
    {
        var input =
            """"            
            var observedSet =
                observedSetInitial
                .Select(entry =>
                {
                    /*
                    * 2025-09-14:
                    * */

                    var constraint =
                        FilterClassRemovingAllNonExpressions(entry.constraint, parseCache);

                    return (entry.origExpr, entry.inlinedExpr, constraint);
                })
                .DistinctBy(entry => (entry.origExpr, entry.constraint))
                .ToArray();
            """";

        var expected =
            """"
            var observedSet =
                observedSetInitial
                .Select(
                    entry =>
                    {
                        /*
                        * 2025-09-14:
                        * */

                        var constraint =
                            FilterClassRemovingAllNonExpressions(entry.constraint, parseCache);

                        return (entry.origExpr, entry.inlinedExpr, constraint);
                    })
                .DistinctBy(entry => (entry.origExpr, entry.constraint))
                .ToArray();
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_member_access_chain_exceeding_line_length()
    {
        var input =
            """"
            var baseAddressBase16 =
                System.Text.RegularExpressions.Regex.Match(fileSubpathAndContent.filePath.Single(), @"0x(.+)testing").Groups[1].Value;
            """";

        var expected =
            """"
            var baseAddressBase16 =
                System.Text.RegularExpressions.Regex.Match(fileSubpathAndContent.filePath.Single(), @"0x(.+)testing").Groups[1]
                .Value;
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_pragma_directive_at_start_of_line()
    {
        var input =
            """"
            public abstract record Maybe<JustT>
            {
                /// <summary>
                /// Explicit constructor for the 'Nothing' case.
                /// </summary>
            #pragma warning disable IDE1006 // Default analyzer fails to consider naming clash.
                public static Maybe<JustT> nothing() => new Nothing();

                /// <summary>
                /// Explicit constructor for the 'Just' case.
                /// </summary>
                public static Maybe<JustT> just(JustT just) => new Just(just);

            #pragma warning restore IDE1006
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_region_directive_indented()
    {
        var input =
            """"
            class Test
            {
                #region Helper Methods

                void Method()
                {
                    #region Nested Region
                    // Some code here
                    #endregion
                }

                #endregion
            }
            class Test
            {
                #region Helper Methods

                void Method()
                {
                    #region Nested Region
                    // Some code here
                    #endregion
                }

                #endregion
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Formats_collection_spread_token_on_same_line()
    {
        var input =
            """"
            return inferredType switch
            {
                TypeInference.InferredType.RecordType recordType =>
                    new TypeInference.InferredType.RecordType(
                        [..
                        recordType.Fields.Select(
                            field => (field.FieldName, ExpandAliasType(field.FieldType, aliasTypes) ?? field.FieldType))
                        ]),

                _ =>
                inferredType
            };
            """";

        var expected =
            """"
            return
                inferredType switch
                {
                    TypeInference.InferredType.RecordType recordType =>
                    new TypeInference.InferredType.RecordType(
                        [
                            ..recordType.Fields.Select(
                                field => (field.FieldName, ExpandAliasType(field.FieldType, aliasTypes) ?? field.FieldType))
                        ]),

                    _ =>
                    inferredType
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_lock_block()
    {
        var input =
            """"
            lock (_pineVMLock)
            {
                return pineVM.EvaluateExpression(expression, environment);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("lock (_budgetLock) _lastScope = _scope.Value;")]
    [InlineData("lock (_budgetLock)_lastScope = _scope.Value;")]
    [InlineData("lock (_budgetLock)\n    _lastScope = _scope.Value;")]
    [InlineData("lock (_budgetLock) { _lastScope = _scope.Value; }")]
    public void Formats_lock_with_single_line_body_as_block(string input)
    {
        var expected =
            """"
            lock (_budgetLock)
            {
                _lastScope = _scope.Value;
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_lock_with_multiline_return_as_block()
    {
        var input =
            """"
            lock (_budgetLock) return
                new(
                    _stopReason,
                    _lastScope.Phase,
                    _lastScope.Context);
            """";

        var expected =
            """"
            lock (_budgetLock)
            {
                return
                    new(
                        _stopReason,
                        _lastScope.Phase,
                        _lastScope.Context);
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_nested_lock_statements_as_blocks()
    {
        var input =
            """"
            lock (outerLock)
                lock (innerLock)
                    Update();
            """";

        var expected =
            """"
            lock (outerLock)
            {
                lock (innerLock)
                {
                    Update();
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_lock_with_empty_statement_as_block()
    {
        var input = "lock (gate);";

        var expected =
            """"
            lock (gate)
            {
                ;
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_lock_as_block_preserving_comments()
    {
        var input =
            """"
            // Enter the scope
            lock (_budgetLock) // Synchronize access
                // Remember the scope
                _lastScope = _scope.Value; // Updated
            """";

        var expected =
            """"
            // Enter the scope
            lock (_budgetLock) // Synchronize access
            {
                // Remember the scope
                _lastScope = _scope.Value; // Updated
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_lock_in_regular_file_as_block()
    {
        var input =
            """"
            class C
            {
                void EnterScope()
                {
                    var previous = _scope.Value;
                    lock (_budgetLock) _lastScope = _scope.Value;
                    OnProgress?.Invoke(GetSummary());
                }
            }
            """";

        var expected =
            """"
            class C
            {
                void EnterScope()
                {
                    var previous = _scope.Value;

                    lock (_budgetLock)
                    {
                        _lastScope = _scope.Value;
                    }

                    OnProgress?.Invoke(GetSummary());
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Preserves_using_block()
    {
        var input =
            """"
            // Decompress GZip to a TAR stream
            using (var gzip = new GZipStream(compressedStream, CompressionMode.Decompress))
            {
                gzip.CopyTo(decompressedTarStream);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Formats_conditional_with_comment_trailing_colon()
    {
        var input =
            """"
            return
                charValue is 39 ? "\\'" : // single quote must be escaped in Elm char literals
                CharDefaultEscaping(charValue) ??
                char.ConvertFromUtf32(charValue);
            """";

        var expected =
            """"
            return
                charValue is 39
                ?
                "\\'"
                : // single quote must be escaped in Elm char literals
                CharDefaultEscaping(charValue) ??
                char.ConvertFromUtf32(charValue);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Formats_conditional_with_comment_trailing_true_expression()
    {
        var input =
            """"
            var effectiveBaseRef =
                chainBaseColumn.HasValue
                ?
                context // If chain base provided, context is already at that position

                :
                context.SetIndentToCurrentColumn();
            """";

        var expected =
            """"
            var effectiveBaseRef =
                chainBaseColumn.HasValue
                ?
                context // If chain base provided, context is already at that position
                :
                context.SetIndentToCurrentColumn();
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Indents_invocation_chain_in_if_condition_expression()
    {
        var input =
            """"
            if (valueBytes
              .Slice(start: offset, length: prefixBlob.Bytes.Length)
                 .SequenceEqual(prefixBlob.Bytes.Span))
            {
                return true;
            }
            """";

        var expected =
            """"
            if (valueBytes
                .Slice(start: offset, length: prefixBlob.Bytes.Length)
                .SequenceEqual(prefixBlob.Bytes.Span))
            {
                return true;
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserves_labeled_statement_flush_left()
    {
        // Regression test: csharp_indent_labels = flush_left in .editorconfig
        // means goto-labels must remain at column 0, matching dotnet format.
        // Previously the formatter re-indented labeled statements to the
        // enclosing block's indent level.
        var input =
            """"
            class C
            {
                void M()
                {
                    for (int i = 0; i < 10; i++)
                    {
                        if (i is 5)
                            goto nextParam;
                    }

            nextParam:;
                }
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Formats_statements_inside_a_labeled_loop()
    {
        var input =
            """
            class C
            {
                void M()
                {
            entry:while(true){var value =Create();break;}
                }
            }
            """;

        var expected =
            """
            class C
            {
                void M()
                {
            entry:
                    while (true)
                    {
                        var value = Create();
                        break;
                    }
                }
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Preserve_comment_single_space_separation_after_collection_expression_item()
    {
        var input =
            """"
            var recursiveCallEnv =
                Expression.ListInstance(
                    [
                    updatesExpr,
                    Expression.EmptyList, // processed flat fields (initially empty)
                    recordFieldsExpr // remaining flat fields
                    ]);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_comment_sections_in_collection_expression_items()
    {
        var input =
            """"
            var test =
                [
                alfa,


                // Comment

                beta,
                71,


                // Another comment

                gamma,
                73
                ]);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Format_multiline_string_literal_in_object_creation()
    {
        var input =
            """"
            var scenarios = new[]
            {
                new
                {
                    Name = "Literal_Integer",
                    Decls = ImmutableDictionary<DeclQualifiedName, Expression>.Empty,
                    Expected = """
                    decl_a =
                        1
                    """
                }
            };
            """";

        var expected =
            """"
            var scenarios =
                new[]
                {
                    new
                    {
                        Name = "Literal_Integer",
                        Decls = ImmutableDictionary<DeclQualifiedName, Expression>.Empty,
                        Expected =
                        """
                        decl_a =
                            1
                        """
                    }
                };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_multiline_string_literal_in_array_creation_items()
    {
        var input =
            """""
            var testCases = new[]
            {
                """"
                module Test exposing (..)


                type MyType
                    = ConstructorA

                """"
            };
            """"";

        var expected =
            """""
            var testCases =
                new[]
                {
                    """"
                    module Test exposing (..)


                    type MyType
                        = ConstructorA

                    """"
                };
            """"";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_snapshot_assertion_containing_multiline_string_literal()
    {
        var input =
            """"
            ElmSyntaxInterpreterEvalWorkCountersFormatting.FormatCounts(report.InterpreterCounters)
                .ShouldBeWithDiff(
                    """
                    InstructionLoopCount: 2_249
                    DirectFunctionApplicationCount: 360
                    FunctionValueApplicationCount: 48
                    PineBuiltinInvocationCount: 116
                    """);
            """";

        var expected =
            """"
            ElmSyntaxInterpreterEvalWorkCountersFormatting.FormatCounts(report.InterpreterCounters).ShouldBeWithDiff(
                """
                InstructionLoopCount: 2_249
                DirectFunctionApplicationCount: 360
                FunctionValueApplicationCount: 48
                PineBuiltinInvocationCount: 116
                """);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserve_should_be_on_new_line()
    {
        var input =
            """"
            InterpreterTestHelper.EvaluateInModuleOrCrashRendered(
                """
                let
                    partial =
                        Triple 1 2
                in
                partial 3
                """,
                elmModuleText)
                .Should().Be("Triple 1 2 3");
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_foreach_sequence_expression_on_new_line()
    {
        var input =
            """"
            foreach (var referenced in
                EnumerateReferencedDeclarations(
                    funcDecl.Function.Declaration.Value.Expression.Value,
                    declarations))
            {
                if (reachableFunctions.Add(referenced))
                    queue.Enqueue(referenced);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_member_type_instance_of_generic_distribution_over_multiple_lines()
    {
        var input =
            """"
            class Test
            {
                private static readonly ConditionalWeakTable<
                    ImmutableDictionary<DeclQualifiedName, SyntaxTypes.Declaration>,
                    ImmutableDictionary<ModuleName, ImmutableHashSet<string>>>
                    s_topLevelNamesByModuleCache = new();
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);


    }

    [Fact]
    public void Preserve_if_expression_member_access_invocation_on_newline()
    {
        var input =
            """"
            if (HigherOrderParameterAnalysis
                .FindHigherOrderNamesIntroducedByParameter(param, funcBody.Value)
                .Count > 0)
            {
                return true;
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_argument_list_single_line_comments_between_named_arguments()
    {
        var input =
            """"
            // `g` and `h` reference each other via the let; the cycle guard
            // prevents infinite recursion.
            AssertFlowFromBody(
                """
                module Test exposing (..)

                apply f x =
                    let
                        g a = h a
                        h a = g a
                    in
                    g x
                """,
                functionName: "apply",
                // Neither g nor h reference an outer name as a function — only
                // each other. Both are bound by the let. No outer flow reported.
                expectedFlows: []);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("int[] items", "[", "]")]
    [InlineData("int[] items", "{", "}")]
    [InlineData("var items", "new[]\n    {", "}")]
    [InlineData("var items", "new int[]\n    {", "}")]
    [InlineData("var items", "new List<int>\n    {", "}")]
    public void Keeps_literal_rows_when_a_trailing_comment_exceeds_the_line_limit(
        string declaration, string open, string close)
    {
        var label = new string('x', FormatCSharpFile.MaximumLineLength);

        var input =
            $$"""
            {{declaration}} =
                {{open}}
                    1,   -2,   3, // {{label}}
                    // another row
                    4, /* key */  5,
                {{close}};
            """;

        var expected = input.Replace(",   ", ", ").Replace("*/  ", "*/ ");

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Theory]
    [InlineData("[", "]")]
    [InlineData("new char[]\n    {", "}")]
    public void Preserves_long_character_rows_and_the_short_final_row(string open, string close)
    {
        var alphabet = string.Join(", ", "ABCDEFGHIJKLMNOPQRSTUVWXYZ".Select(c => $"'{c}'"));

        var input =
            $$"""
            char[] items =
                {{open}}
                    {{alphabet}},
                    '0', '1',
                {{close}};
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Keeps_literal_rows_aligned_after_block_comments_in_a_collection_field()
    {
        var input =
            """
            class Letters
            {
                char[] keys =
                    [
                        /* upper */ 'A', 'B', 'C',
                        /* lower case */ 'a', 'b',
                    ];
            }
            """;

        var expected =
            """
            class Letters
            {
                char[] keys =
                    [
                        /* upper */
                        'A', 'B', 'C',
                        /* lower case */
                        'a', 'b',
                    ];
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: false);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: false);
    }

    [Fact]
    public void Preserves_comments_at_collection_boundaries()
    {
        const string Input =
            """
            int[] items =
                [ // start
                    1, 2,
                    3, 4, // end

                    // reserved
                ];
            """;

        AssertFormattedSyntax(Input, Input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(Input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace("int[] small = [/* a */ 1, 2 /* b */,];", scriptMode: true);
    }

    [Theory]
    [InlineData("[", "]")]
    [InlineData("new[]\n    {", "}")]
    public void Keeps_commas_out_of_line_comments_in_grouped_literals(string open, string close)
    {
        var input =
            $$"""
            int[] items =
                {{open}}
                    1, 2 // first
                    , 3, 4
                    // last
                    , 5, 6
                {{close}};
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
        var parsed = SyntaxFactory.ParseSyntaxTree(FormatCSharpScriptOrThrow(input));

        parsed.GetDiagnostics().Should().BeEmpty();
        parsed.GetRoot().DescendantTokens().Count(t => t.IsKind(SyntaxKind.CommaToken)).Should().Be(5);
    }

    [Fact]
    public void Keeps_nested_literal_rows_in_an_array_of_arrays()
    {
        var label = new string('x', FormatCSharpFile.MaximumLineLength);

        var input =
            $$"""
            var data =
                new[]
                {
                    new[]
                    {
                        1, 2, // {{label}}
                        3, 4,
                    },
                    new[] { 5, 6 },
                };
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Preserve_collection_items_grouped_and_with_interspersed_single_line_comments()
    {
        var input =
            """"
            encoded.Should().Equal(
            [
                0, 0, 0, 1, // tag = TagBlob
                0, 0, 0, 0, // length = 0
            ]);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_collection_items_grouped_with_multiple_on_line()
    {
        var input =
            """"
            class Test
            {
                public static IReadOnlyList<string> KnownDeclarationNames { get; } =
                    [
                        "add", "sub", "mul",
                        "idiv", "modBy", "remainderBy",
                        "eq", "neq", "compare",
                        "lt", "gt", "le", "ge",
                        "not", "negate",
                        "abs", "clamp",
                        "min", "max",
                        "identity",
                        "always",
                        "append",
                        "apL", "apR",
                    ];
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_foreach_pipeline_member_invocation_indent()
    {
        var input =
            """"
            foreach (var entry in allFindings
                .OrderBy(kvp => kvp.Key))
            {
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserves_dependency_resolver_deconstructing_foreach_pipeline_indent()
    {
        var input =
            """
            void Add(IReadOnlyDictionary<string, string>? dependencies, ElmDependencyScope scope)
            {
                foreach (var (name, text) in (dependencies ?? ImmutableDictionary<string, string>.Empty)
                    .OrderBy(kv => kv.Key, StringComparer.Ordinal))
                {
                    ValidatePackageName(name);
                }
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var entry in")]
    [InlineData("await foreach (var entry in")]
    [InlineData("foreach (var (name, text) in")]
    [InlineData("await foreach (var (name, text) in")]
    [InlineData("foreach ((string name, string text) in")]
    [InlineData("await foreach ((string name, string text) in")]
    public void Indents_foreach_pipeline_continuations_one_level_from_header(string header)
    {
        var input =
            $$"""
            {{header}} dependencies
            .OrderBy(kv => kv.Key)
            .ThenBy(kv => kv.Value))
            {
            }
            """;

        var expected =
            $$"""
            {{header}} dependencies
                .OrderBy(kv => kv.Key)
                .ThenBy(kv => kv.Value))
            {
            }
            """;

        AssertFormattedSyntax(input, expected, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Theory]
    [InlineData("foreach (var entry in")]
    [InlineData("await foreach (var entry in")]
    [InlineData("foreach (var (name, text) in")]
    [InlineData("await foreach (var (name, text) in")]
    public void Aligns_foreach_pipeline_continuations_with_source_on_own_line(string header)
    {
        var input =
            $$"""
            {{header}}
                dependencies
                // Keep sorting deterministic.
                .OrderBy(kv => kv.Key)
                .ThenBy(kv => kv.Value))
            {
            }
            """;

        AssertFormattedSyntax(input, input, scriptMode: true);
        AssertFormattingOnlyChangesWhitespace(input, scriptMode: true);
    }

    [Fact]
    public void Preserve_if_condition_pipeline_member_invocation_indent()
    {
        var input =
            """"
            if (entryPointFilePath.Count >= absSourceDir.Count &&
                entryPointFilePath
                .Take(absSourceDir.Count)
                .SequenceEqual(absSourceDir))
            {
                // The entry point sits in one of the source-directories recognized by this elm.json
                return true;
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_property_getter_implicit_object_creation_on_separate_line()
    {
        var input =
            """"
            public record ElmAppInterfaceConfig(IReadOnlyList<string> CompilationRootFilePath)            
            {
                public static ElmAppInterfaceConfig Default =>
                    new(CompilationRootFilePath: ["src", "Backend", "Main.elm"]);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_case_pattern_switch_label_when_clause_indent_on_separate_line()
    {
        var input =
            """"
            switch (expression)
            {
                case Expression.FunctionOrValue fov
                when fov.Name.Length > 0 && char.IsUpper(fov.Name[0]):
                    return new QualifiedNameRef(fov.ModuleName, fov.Name);

                case Expression.Application app
                when app.Arguments.Count > 0
                && UnwrapParenthesized(app.Arguments[0].Value) is Expression.FunctionOrValue headFov
                && headFov.Name.Length > 0
                && char.IsUpper(headFov.Name[0]):

                    return new QualifiedNameRef(headFov.ModuleName, headFov.Name);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_conditional_expression_single_line_comment_before_WhenFalse()
    {
        var input =
            """"
            var remainder =
                divisor.IsZero
                ?
                dividend
                :
                // BigInteger division truncates toward zero, matching Elm's idiv.
                dividend - divisor * (dividend / divisor);
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_conditional_access_on_new_line()
    {
        var input =
            """"
            internal static PineValue? JsonDecodeParseValue(PineValue source, PineValue offset) =>
                ResolveJsonDecodeParseValue(
                    [PineValueInProcess.Create(source), PineValueInProcess.Create(offset)])
                ?.Evaluate();

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_implicit_object_creation_on_new_line()
    {
        var input =
            """"
            private static readonly Lazy<IReadOnlyDictionary<string, (PineValue leafKey, PineValue envFunctionsValue)>>
                s_dictLeafInfos =
                new(BuildDictLeafInfos);

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Format_tuple_containing_interpolated_string_literal()
    {
        var input =
            """"
            virtualModule =
                (
                    virtualModulePath,
                    $"""
                    module {virtualModuleName} exposing (main)

                    import {string.Join('.', entryPointModuleName)}


                    main =
                        {string.Join('.', entryPointModuleName)}.{entryPointDeclarationName}
                    """);
            """";

        var expected =
            """"            
            virtualModule =
                (virtualModulePath,
                $"""
                module {virtualModuleName} exposing (main)

                import {string.Join('.', entryPointModuleName)}


                main =
                    {string.Join('.', entryPointModuleName)}.{entryPointDeclarationName}
                """);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserve_with_keyword_on_separate_line()
    {
        var input =
            """"
            return
                childEnvBeforeMapping
                with
                {
                    RootEnvClass = new ExpressionEnvClass.UnconstrainedEnv()
                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_parameter_name_with_default_on_new_line()
    {
        var input =
            """"
            public static EvaluateExpressionProfilingTask StartEvaluateExpressionTask(
                IDictionary<EvalCacheEntryKey, PineValue>? evalCache = null,
                IReadOnlyDictionary<PineValue, Func<EvalExprDelegate, PineValue, Result<string, PineValue>>>?
                compiledParseExpressionOverrides = null)
            {
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_comment_between_parameter_type_and_name()
    {
        var input =
            """"
            public static void Method(
                IReadOnlyDictionary<string, string>?
                // Describes the optional values.
                values = null)
            {
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Aligns_raw_string_delimiters_and_content_when_wrapping_concatenation()
    {
        var input =
            """"
            class C
            {
                string Source()
                {
                    var source =
                        TestMethod(
                            """
                            body
                            """) + """

                            footer
                              indented
                            """;

                    return source;
                }
            }
            """";

        var expected =
            """"
            class C
            {
                string Source()
                {
                    var source =
                        TestMethod(
                            """
                            body
                            """) +
                        """

                        footer
                          indented
                        """;

                    return source;
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);

        var originalLiteral =
            SyntaxFactory.ParseCompilationUnit(input)
            .DescendantNodes().OfType<LiteralExpressionSyntax>().Last();

        var formattedLiteral =
            SyntaxFactory.ParseCompilationUnit(FormatCSharpFileOrThrow(input))
            .DescendantNodes().OfType<LiteralExpressionSyntax>().Last();

        formattedLiteral.Token.ValueText.Should().Be(originalLiteral.Token.ValueText);
    }

    [Fact]
    public void Preserve_CRLF_in_interpolated_raw_string_when_reindenting_tuple()
    {
        var input =
            """"
            virtualModule =
                (
                    virtualModulePath,
                    $"""
                    first line
                    second line
                    """);
            """"
            .ReplaceLineEndings("\r\n");

        var formatted = FormatCSharpScriptOrThrow(input);

        var formattedInterpolatedString =
            SyntaxFactory.ParseSyntaxTree(
                formatted,
                options: new CSharpParseOptions().WithKind(SourceCodeKind.Script))
            .GetRoot()
            .DescendantNodes()
            .OfType<InterpolatedStringExpressionSyntax>()
            .Single();

        var expectedInterpolatedString =
            """"
            $"""
                first line
                second line
                """
            """"
            .ReplaceLineEndings("\r\n");

        formattedInterpolatedString.ToString().Should().Be(expectedInterpolatedString);
    }

    [Fact]
    public void Preserve_throw_statement_expression_on_new_line_containing_method_invocations()
    {
        var input =
            """"
            try
            {
                unrelated();
            }
            catch (Exception exception)
            {
                throw
                    new WebBrowserOperationException(
                        "Waiting for the page readiness expression",
                        await GetDiagnosticsAsync(CancellationToken.None).ConfigureAwait(false),
                        exception);
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_2d_array_initializer_items_on_same_line()
    {
        var input =
            """"
            var cellColors =
                new Rgba32[,]
                {
                    {
                        new(230, 25, 75), new(60, 180, 75), new(255, 225, 25), new(0, 130, 200),
                    },
                    {
                        new(245, 130, 48), new(145, 30, 180), new(70, 240, 240), new(240, 50, 230),
                    },
                    {
                        new(210, 245, 60), new(250, 190, 212), new(0, 128, 128), new(220, 190, 255),
                    },
                    {
                        new(170, 110, 40), new(255, 250, 200), new(128, 0, 0), new(0, 0, 128),
                    },
                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_collection_item_implicit_constructor_indent_in_multiline_string_literal_aligned_to_delimiter()
    {
        var input =
            """"
            IReadOnlyList<FormatDocumentTestCase> testCases =
                [
                new(
                    OriginalText:
                    """
                    decl =
                        func
                            [ 
                                argA
                            , argB
                            ]
                    """,
                    NewText:
                    """
                    decl =
                        func
                            [ argA
                            , argB
                            ]
                    """,
                    ExpectedEdits: null
                    )
                ];
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_invocation_argument_nested_argument_indent_in_multiline_string_literal_aligned_to_delimiter()
    {
        var input =
            """"
            var canonicalized =
                Canonicalize(
                    Parse(
                        """
                        module Test exposing (..)

                        helper x =
                            x


                        value x =
                            ( helper x, 0x2A )
                        """));

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_comments_in_argument_list_between_parameter_name_and_argument_expression()
    {
        var input =
            """"
            var compilerResponseValue =
                ElmInteractiveEnvironment.ApplyFunction(
                    declExpandInteractiveEnv,
                    arguments:
                    /*
                     * A comment
                     * */
                    // [pineValueEmptyListInCompiler, PineValue.List(compilerModulesParsedAsPineValues)]
                    [pineValueEmptyListInCompiler, PineValue.EmptyList]
                    )

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_SingleLineRawStringLiteral_on_new_line_in_assert_equal()
    {
        var input =
            """"
            public class TestClass
            {
                void TestMethod()
                {
                    HoverAtLine(state, lineNumber: 4).Should().Be(
                        """ProvideHoverResponse [ "    init : Int" ]""");
                }
            }

            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Format_object_creation_argument_list_too_long_for_single_line_to_multiline()
    {
        var input =
            """"
            class TestClass
            {
                public TypeAliasA ExprEnvUsagesFlat =>
                    expressionUsages
                    .SelectMany(
                        exprUsageRecord =>
                        exprUsageRecord.Value
                        .Select(
                            envUsageRecord =>
                            new KeyValuePair<string, ExpressionEnvUsageRecord>
                            ("a string literal 1234567890 abcd", envUsageRecord.Value)))
                    .ToImmutableDictionary();
            }

            """";

        var expected =
            """"
            class TestClass
            {
                public TypeAliasA ExprEnvUsagesFlat =>
                    expressionUsages
                    .SelectMany(
                        exprUsageRecord =>
                        exprUsageRecord.Value
                        .Select(
                            envUsageRecord =>
                            new KeyValuePair<string, ExpressionEnvUsageRecord>(
                                "a string literal 1234567890 abcd",
                                envUsageRecord.Value)))
                    .ToImmutableDictionary();
            }
            
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Preserve_pragma_warning_separated_line()
    {
        var input =
            """"
            using System;

            namespace Pine.Core.Internal;

            using static Core.KernelFunction;

            #pragma warning disable IDE1006

            /// <summary>
            /// </summary>
            public static class Classname
            {
            }

            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Preserve_comments_in_conditional_expression()
    {
        var input =
            """"
            var genericReprInterface =
                availableSpecialized.Count is 0
                ?
                /*
                 * Since
                 * */
                // BuildFunctionSpecializedCompilationInterface(functionInterfaceBase, expr, envConstraint: null)
                functionInterfaceBase
                :
                /*
                 * If
                 * */
                functionInterfaceBase;

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Format_implicit_object_creation_argument_list_multiline()
    {
        var input =
            """"
            public static ElmAppInterfaceConfig Default => new
            (
                CompilationRootFilePath: ["src", "Backend", "Main.elm"]
            );

            """";

        var expected =
            """"
            public static ElmAppInterfaceConfig Default =>
                new(
                    CompilationRootFilePath: ["src", "Backend", "Main.elm"]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_argument_list_collection_multiline()
    {
        var input =
            """"
            var combinedEnvironment =
            PineValue.List([PineValue.List(functionValueAndRecord.functionRecord.EnvFunctions),
                PineValue.List(combinedArguments)]);

            """";

        var expected =
            """"
            var combinedEnvironment =
                PineValue.List(
                    [
                        PineValue.List(functionValueAndRecord.functionRecord.EnvFunctions),
                        PineValue.List(combinedArguments)
                    ]);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_with_expression_with_argument_list_on_new_line()
    {
        var input =
            """"
            var pineValueJson = FromPineValueWithoutBuildingDictionary(
                intermediate,
                dictionary: dictionary)
                with
            { Dictionary = dictionaryForSerial };

            """";

        var expected =
            """"
            var pineValueJson =
                FromPineValueWithoutBuildingDictionary(
                    intermediate,
                    dictionary: dictionary)
                with
                { Dictionary = dictionaryForSerial };
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Format_normalizing_indent_including_comments_in_initializer_expression()
    {
        var input =
            """"
            var commandResults = ExecutableFile.ExecuteFileWithArguments(
                environmentFilesNotExecutable: elmCodeFiles,
                GetElmExecutableFile,
                command,
                new Dictionary<string, string>
                {
                    //  Avoid
                    /* Also,
                    -- HTTP
                    */
                    {"ELM_HOME", GetElmHomeDirectory()},
                },
                workingDirectoryRelative: workingDirectoryRelative);

            """";

        var expected =
            """"
            var commandResults =
                ExecutableFile.ExecuteFileWithArguments(
                    environmentFilesNotExecutable: elmCodeFiles,
                    GetElmExecutableFile,
                    command,
                    new Dictionary<string, string>
                    {
                        //  Avoid
                        /* Also,
                        -- HTTP
                        */
                        {"ELM_HOME", GetElmHomeDirectory()},
                    },
                    workingDirectoryRelative: workingDirectoryRelative);
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Preserve_empty_catch_block_on_single_line()
    {
        var input =
            """"
            try
            {
                var fromCache = File.ReadAllBytes(cacheFilePath);

                if (blobHasExpectedSHA256(fromCache))
                    return (fromCache, cacheFilePath);
            }
            catch
            { }

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_comments_between_try_catch_finally()
    {
        var input =
            """"
            try
            {
                Directory.Delete(path: containerDirectory, recursive: true);
            }
            // Avoid crash
            /*
             * Another comment
             * */
            catch (UnauthorizedAccessException)
            {
            }
            // Comment gamma
            /*
             * Comment delta
             * */
            // Comment epsilon
            finally
            {
            }

            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_empty_lines_in_collection_initializer_including_comments()
    {
        var input =
            """"
            class Test
            {
                private static readonly IReadOnlyDictionary<DeclQualifiedName, bool> s_bundledDeclarationsSupportStatus =
                    /*
                     * Supported status for a subset of declarations in the bundled Elm compiler/LS.
                     * True means the declaration is currently supported by static program parsing.
                     * */
                    new Dictionary<DeclQualifiedName, bool>
                    {
                        { DeclQualifiedName.Create(["Basics"], "eq"), true },

                        // { DeclQualifiedName.Create(["Basics"], "neq"), true },

                        { DeclQualifiedName.Create(["Basics"], "add"), true },
                        { DeclQualifiedName.Create(["Basics"], "sub"), true },
                        { DeclQualifiedName.Create(["Basics"], "mul"), true },

                        { DeclQualifiedName.Create(["Basics"], "idiv"), true },

                        // { DeclQualifiedName.Create(["Basics"], "pow"), true },

                        { DeclQualifiedName.Create(["Basics"], "and"), true },

                        { DeclQualifiedName.Create(["Basics"], "or"), true },

                        /*
                         * 
                        { DeclQualifiedName.Create(["Basics"], "identity"), true },
                        { DeclQualifiedName.Create(["Basics"], "always"), true },
                        { DeclQualifiedName.Create(["Basics"], "not"), true },
                        */

                        { DeclQualifiedName.Create(["Basics"], "compare"), true },

                        { DeclQualifiedName.Create(["String"], "toLower"), false }, // Using higher-order function 'map' internally
                        { DeclQualifiedName.Create(["String"], "toUpper"), false },

                    }
                    .ToFrozenDictionary();
            }

            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Preserve_adjacent_structured_and_single_line_comments_in_initializer()
    {
        var input =
            """"
            var values =
                new int[]
                {
                    /** First value. */
                    /// <summary>
                    /// First value.
                    /// </summary>
                    // Keep adjacent.
                    1,
                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Preserve_blank_lines_at_initializer_boundaries()
    {
        var input =
            """"
            var values =
                new int[]
                {

                    1

                };
            """";

        AssertFormattedSyntax(input, input, scriptMode: true);
    }

    [Fact]
    public void Places_enum_members_to_separate_line()
    {
        var input =
            """"
            internal enum TypeName { Alfa, Beta }
            """";

        var expected =
            """"
            internal enum TypeName
            {
                Alfa, Beta
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: true);
    }

    [Fact]
    public void Places_nested_enum_with_trailing_comma_on_separate_lines()
    {
        var input =
            """"
            class Container
            {
                enum Values { Alpha, Beta, }
            }
            """";

        var expected =
            """"
            class Container
            {
                enum Values
                {
                    Alpha, Beta,
                }
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Places_empty_enum_braces_on_separate_lines()
    {
        var input =
            """"
            internal enum Empty { }
            """";

        var expected =
            """"
            internal enum Empty
            {
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Normalizes_spaces_in_enum_declaration()
    {
        var input =
            """"
            private enum EncodedExpressionTag  :byte
            {
                Litral,
                List,
                Builtin
            }
            """";

        var expected =
            """"
            private enum EncodedExpressionTag : byte
            {
                Litral,
                List,
                Builtin
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Normalizes_compact_enum_underlying_type_spacing()
    {
        var input =
            """"
            internal enum Flags:  byte { A }
            """";

        var expected =
            """"
            internal enum Flags : byte
            {
                A
            }
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Formats_multiline_in_pipeline_lambda_pattern()
    {
        var input =
            """"
            var knownArguments =
                callBlock.Operations
                .Where(operation => operation.Instruction is
                { Kind: StackInstructionKind.Push_Literal, Literal: not null })
                .Select(operation => (operation.Results, operation.Instruction.Literal));
            """";

        var expected =
            """"
            var knownArguments =
                callBlock.Operations
                .Where(
                    operation => operation.Instruction is
                    { Kind: StackInstructionKind.Push_Literal, Literal: not null })
                .Select(operation => (operation.Results, operation.Instruction.Literal));
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }

    [Fact]
    public void Preserves_multiline_if_statement_condition_containing_pattern()
    {
        var input =
            """"
            if (instruction.Kind is
                StackInstructionKind.Switch_Jump_If_Equal_Const or
                StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const)
            {
            }
            """";

        AssertFormattedSyntax(input, input, scriptMode: false);
    }

    [Fact]
    public void Normalizes_indent_in_multiline_pattern()
    {
        var input =
            """"
            var isProjection =
                kind is
            StackInstructionKind.Skip_Head_Const or
            StackInstructionKind.Head_Generic or
            StackInstructionKind.Length or
            StackInstructionKind.Length_Equal_Const;
            """";

        var expected =
            """"
            var isProjection =
                kind is
                StackInstructionKind.Skip_Head_Const or
                StackInstructionKind.Head_Generic or
                StackInstructionKind.Length or
                StackInstructionKind.Length_Equal_Const;
            """";

        AssertFormattedSyntax(input, expected, scriptMode: false);
    }
}
