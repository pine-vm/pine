using AwesomeAssertions;
using Pine.Core.Tests.Elm.Syntax.Interpreter;
using Xunit;

namespace Pine.Core.Tests.Elm.Syntax.Avh4Format;

using static FormatTestHelper;

public class LiteralListFormattingTests
{
    [Fact]
    public void Kernel_Char_module_is_unchanged_on_both_passes()
    {
        var source = InterpreterTestHelper.LoadKernelModuleSource("Char.elm");

        foreach (var lineEnding in new[] { "\n", "\r\n" })
        {
            var input = source.ReplaceLineEndings(lineEnding);
            var formatted = FormatString(input);

            formatted.Should().Be(input);
            FormatString(formatted).Should().Be(formatted);
        }
    }

    // Keep the original kernel layout covered now that Char.elm builds these sets with range.
    [Fact]
    public void Literal_hexadecimal_digits_keep_their_three_rows()
    {
        AssertModuleTextFormatsToItself(
            """
            module Test exposing (..)


            isHexDigit : Char -> Bool
            isHexDigit char =
                List.member char
                    [ '0', '1', '2', '3', '4', '5', '6', '7', '8', '9'
                    , 'A', 'B', 'C', 'D', 'E', 'F'
                    , 'a', 'b', 'c', 'd', 'e', 'f'
                    ]
            """);
    }

    [Theory]
    [InlineData("'A', 'B', 'C'", "'D', 'E'")]
    [InlineData("1, -2, 3", "-4, 5")]
    [InlineData("0x01, 0x02, 0x03", "0x10, 0x11")]
    [InlineData("1.00, -2.50, 3.75", "4.0, 5.0")]
    [InlineData("\"a\", \"b\", \"c\"", "\"d\", \"e\"")]
    public void Retains_unequal_rows_and_normalizes_commas_and_indentation(string first, string second)
    {
        AssertModuleTextFormatsToExpected(
            $$"""
            module Test exposing (..)


            items =
                [{{first}},
                      {{second}} ]
            """,
            $$"""
            module Test exposing (..)


            items =
                [ {{first}}
                , {{second}}
                ]
            """);
    }

    [Fact]
    public void Comments_stay_with_their_rows_and_on_the_correct_side_of_the_comma()
    {
        AssertModuleTextFormatsToItself(
            """
            module Test exposing (..)


            items =
                [ {- first -} 'a', 'b' -- lowercase
                -- uppercase
                , 'A' {- before -}, {- after -} 'B', 'C'
                , -- digits
                  '0', '1' -- end
                -- no more groups
                ]
            """);
    }

    [Fact]
    public void Keeps_trailing_comments_when_the_comma_moves_to_the_next_row()
    {
        AssertModuleTextFormatsToExpected(
            """
            module Test exposing (..)

            items = [1,2, -- first
                     3,4, -- second
                     5,6]
            """,
            """
            module Test exposing (..)


            items =
                [ 1, 2 -- first
                , 3, 4 -- second
                , 5, 6
                ]
            """);
    }

    [Fact]
    public void Keeps_literal_rows_in_a_nested_list_with_a_multiline_comment()
    {
        AssertModuleTextFormatsToItself(
            """
            module Test exposing (..)


            items =
                [ [ 1, 2
                  {- first row
                     ends here
                  -}
                  , 3, 4
                  ]
                , [ 5, 6 ]
                ]
            """);
    }

    [Fact]
    public void Other_multiline_lists_still_put_each_element_on_its_own_line()
    {
        AssertModuleTextFormatsToExpected(
            """
            module Test exposing (..)


            items =
                [ 1, 2
                , f 3, 4
                ]


            mixed =
                [ 1, 2
                , 3.0, 4.0
                ]
            """,
            """
            module Test exposing (..)


            items =
                [ 1
                , 2
                , f 3
                , 4
                ]


            mixed =
                [ 1
                , 2
                , 3.0
                , 4.0
                ]
            """);
    }
}
