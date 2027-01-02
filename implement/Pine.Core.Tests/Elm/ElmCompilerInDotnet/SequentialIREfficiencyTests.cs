using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Linq;
using System.Runtime.CompilerServices;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class SequentialIREfficiencyTests
{
    [Theory]
    [InlineData("n >= 0", 4)]
    [InlineData("0 <= n", 4)]
    [InlineData("n < 0", 2)]
    [InlineData("0 > n", 2)]
    [InlineData("Pine_builtin.equal [ Pine_builtin.take [ 1, n ], Pine_builtin.take [ 1, -1 ] ]", 2)]
    public void Integer_sign_tests_use_a_constant_prefix(string test, byte sign)
    {
        var module = "module Test exposing (test)\n\ntest : Int -> Bool\ntest n = " + test;
        var environment = ElmCompilerTestHelper.CompileElmModules([module], disableInlining: false).parsedEnv;

        var function =
            environment.Modules.Single(m => m.moduleName is "Test").moduleContent.FunctionDeclarations["test"];

        var cache = new PineVMParseCache();

        var record =
            FunctionRecord.ParseFunctionRecordTagged(function, cache).Extract(error => throw new Exception(error));

        var prefix =
            Retained.ExpressionConversion.FromCanonical(record.InnerFunction)
            .Should().BeOfType<Retained.Expression.PrefixCheck>().Which;

        prefix.Prefix.Should().Be(new Retained.Expression.Literal(PineValue.BlobSingleByte(sign)));
    }

    [Theory]
    [InlineData("a < b", true, 1)]
    [InlineData("a <= b", false, 1)]
    [InlineData("a > b", true, 0)]
    [InlineData("a >= b", false, 0)]
    public void Integer_operators_emit_retained_comparisons(string test, bool strict, int upperParameter)
    {
        var module = "module Test exposing (test)\n\ntest : Int -> Int -> Bool\ntest a b = " + test;
        var environment = ElmCompilerTestHelper.CompileElmModules([module], disableInlining: false).parsedEnv;

        var function =
            environment.Modules.Single(m => m.moduleName is "Test").moduleContent.FunctionDeclarations["test"];

        var cache = new PineVMParseCache();

        var record =
            FunctionRecord.ParseFunctionRecordTagged(function, cache).Extract(error => throw new Exception(error));

        var expected =
            Retained.Expression.IntegerComparison.CallWith(
                BuiltinHelpers.BuildPathToParameter(upperParameter),
                BuiltinHelpers.BuildPathToParameter(1 - upperParameter),
                strict);

        record.InnerFunction.Should().Be(expected);

        Retained.ExpressionConversion.FromCanonical(record.InnerFunction)
            .Should().BeOfType<Retained.Expression.IntegerComparison>().Which.Strict.Should().Be(strict);
    }

    [Fact]
    public void Tail_loop_parameter_updates_use_batched_instructions()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction remaining first second =
                if remaining <= 0 then
                    first

                else
                    testFunction (remaining - 1) second first
            """;

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().MatchRegex(@"s1 <- Eval_Binary s5, s6\n\s*\d+: s7, s3, s2 <- Copy_Slots s3, s2, s7");
    }

    [Fact]
    public void Case_block_with_two_literal_uncons_patterns()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction param =
                case param of
                    71 :: 73 :: other ->
                        other

                    _ ->
                        param
            """;

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0x8820d122-no-constraint (5):
            0: s1 <- Take_Const (2) s0
            1: Jump_If_Equal_Const (List [2] (2 | hash 0xd072f1c4), 2, 3) s1
            2: Return (1) s0
            jumps_arriving_from 1 (1)
            3: s1 <- Skip_Const (2) s0
            4: Return (1) s1
            """);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Single_wrapping_tag_immediately_consumed_in_equality_checks(bool disableInlining)
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction offset source =
                case String.slice offset 13 source of
                    "alfa" ->
                        71

                    "beta" ->
                        73

                    _ ->
                        79
                    
            """;

        /*
         * Pine should optimize this so that the `String` wrapper tag produced by `String.slice` is eliminated:
         * 
         * 1. Based the Pine expression of `String.slice`, prove that every returning branch adds the `String` wrapper.
         * The optimization functionality in Pine must build a model of the expression return type, a constraint which
         * applies independent of the value in `Environment`
         * 
         * 2. Recognize that all consumers of the return value immediately consume the `String` wrapper tag, and that there is no
         * case in which the whole value including the `String` tag escapes.
         * 
         * This means that we can locally eliminate the `String` wrapper tag, which in turn reduces allocations.
         * 
         * To implement that, Pine must use a specialized version of the `String.slice` function/expression which does not add the tag,
         * and then on the other side adapt the values used in the equality checks to be unwrapped values.
         * 
         * The application of this optimization must not depend on inlining: It should apply in both inlined and non-inlined cases.
         * 
         * Since the new Elm compiler embeds applied non-recursive functions as literal values, all information needed to develop the
         * proofs are available in the parent expression `testFunction` without considering the `Environment`.
         * 
         * A tradeoff that we accept here is that this specialization increases number of distinct compiled expressions in non-inlined cases.
         * */

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0xb131efb0-no-constraint (25):
             0: s4 <- Take_Const (1) s0
             1: Jump_If_Equal_Const (Blob [1] (0x02 | hash 0xf0989139), 8, 9) s4
             2: s4 <- Int_Mul_Const (4) s0
             3: s5 <- Int_Mul_Const (-1) s0
             4: s5 <- Build_List_With_Prefix (1, 1) s5
              Blob [2] (0x040d | int 13)
             5: s5 <- Int_Add_Generic s5
             6: s5 <- Int_Mul_Const (4) s5
             7: s4 <- Slice_Skip_Var_Take_Var s1, s4, s5
             8: Jump_Const (10, 18)
            jumps_arriving_from 1 (1)
             9: s4 <- Int_Mul_Const (4) s0
            10: s5 <- Build_List_With_Prefix (1, 1) s1
              Blob [24] (0x0000004c000000690000007400000072000000610000006c | UTF32 "Litral")
            11: s5 <- Build_List_With_Literals (4)
              Blob [16] (0x0000004c000000690000007300000074 | UTF32 "List")
              List [2] (2 | hash 0x476058cb)
              s5
              List [1] (1 | hash 0xcb2c8951)
            12: s5 <- Build_List_With_Prefix (2, 1) s5
              Blob [16] (0x0000004500000076000000610000006c | UTF32 "Eval")
              List [2] (79 | hash 0x28d30c5c)
            13: s4 <- Eval_Binary s4, s5
            14: s6 <- Load_Literal (Blob [2] (0x0434 | int 52))
            15: s5 <- Eval_Binary s6, s5
            16: s5 <- Int_Sub_Binary s5, s4
            17: s4 <- Slice_Skip_Var_Take_Var s1, s4, s5
            jumps_arriving_from 1 (8)
            18: Switch_Jump_If_Equal_Const (2) s4
              case Blob [16] (0x000000610000006c0000006600000061 | UTF32 "alfa"): jump (3, 21)
              case Blob [16] (0x00000062000000650000007400000061 | UTF32 "beta"): jump (5, 23)
            19: s4 <- Load_Literal (Blob [2] (0x044f | int 79))
            20: Return (1) s4
            jumps_arriving_from 1 (18)
            21: s4 <- Load_Literal (Blob [2] (0x0447 | int 71))
            22: Return (1) s4
            jumps_arriving_from 1 (18)
            23: s4 <- Load_Literal (Blob [2] (0x0449 | int 73))
            24: Return (1) s4
            """);
    }

    [Fact]
    public void String_startsWithUpper_using_String_slice_first_char()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction : String -> String
            testFunction name =
                case String.slice 0 1 name of
                    "A" ->
                        "yes"

                    "B" ->
                        "yes"

                    other ->
                        other
            
            """;

        /*
         * In this scenario Pine must eliminate the branch in `String.slice` checking if `start` offset is >= 0 and `end` offset is >= `start`
         * 
         * Pine must statically prove these conditions from the `String.slice` implementation are always true for the given arguments,
         * and emit a specialized version of `String.slice` which does not include the branch.
         * 
         * The application of this optimization must not depend on inlining: It should apply in both inlined and non-inlined cases.
         * 
         * Since the new Elm compiler embeds applied non-recursive functions as literal values, all information needed to develop the
         * proofs are available in the parent expression `testFunction` without considering the `Environment`.
         * 
         * A tradeoff that we accept here is that this specialization increases number of distinct compiled expressions in non-inlined cases.
         * */

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0x51ef52a8-no-constraint (5):
            0: s1 <- Take_Const (4) s0
            1: Switch_Jump_If_Equal_Const (2) s1
              case Blob [4] (0x00000041 | UTF32 "A"): jump (2, 3)
              case Blob [4] (0x00000042 | UTF32 "B"): jump (2, 3)
            2: Return (1) s1
            jumps_arriving_from 1 (1)
            3: s2 <- Load_Literal (Blob [12] (0x000000790000006500000073 | UTF32 "yes"))
            4: Return (1) s2
            """);
    }

    [Fact]
    public void String_slice_single_char_at_offset_proven_to_be_non_negative()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)

            
            testFunction : String -> Int -> Bool
            testFunction source offset =
                if
                    offset >= 0
                then
                    case String.slice offset (offset + 1) source of
                        "A" ->
                            True

                        "B" ->
                            True

                        _ ->
                            False

                else
                    False
            
            """;

        /*
         * In this scenario Pine must eliminate the branch in `String.slice` checking if `start` offset is >= 0 and `end` offset is >= `start`
         * 
         * Pine must statically prove these conditions from the `String.slice` implementation are always true for the given arguments,
         * and emit a specialized version of `String.slice` which does not include the branch.
         * 
         * The condition and branch at the root should make it trivial to prove that the `start` offset is always >= 0.
         * To prove that the `end` offset is always >= `start`, the system must integrate knowledge of the semantics of `Pine_builtin.int_add`.
         * 
         * The application of this optimization must not depend on inlining: It should apply in both inlined and non-inlined cases.
         * 
         * Since the new Elm compiler embeds applied non-recursive functions as literal values, all information needed to develop the
         * proofs are available in the parent expression `testFunction` without considering the `Environment`.
         * 
         * A tradeoff that we accept here is that this specialization increases number of distinct compiled expressions in non-inlined cases.
         * */

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0x47ca7862-no-constraint (11):
             0: s2 <- Take_Const (1) s0
             1: Jump_If_Equal_Const (Blob [1] (0x04 | hash 0x06db1cc6), 3, 4) s2
             2: s2 <- Load_Literal (Blob [1] (0x02 | hash 0xf0989139))
             3: Return (1) s2
            jumps_arriving_from 1 (1)
             4: s2 <- Int_Mul_Const (4) s0
             5: s3 <- Int_Mul_Const (0) s0
             6: s3 <- Int_Add_Const (1) s3
             7: s3 <- Int_Mul_Const (4) s3
             8: s2 <- Slice_Skip_Var_Take_Var s1, s2, s3
             9: s2 <- Equal_Any_Const (List [2] (2 | hash 0xbb441c4d)) s2
            10: Return (1) s2
            """);
    }

    [Fact]
    public void String_left_variable_of_String_dropLeft_compiles_to_fused_slice()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction takeCount skipCount source =
                String.left takeCount (String.dropLeft skipCount source)
            """;

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0x0dbec914-no-constraint (4):
            0: s3 <- Int_Mul_Const (4) s1
            1: s4 <- Int_Mul_Const (4) s0
            2: s3 <- Slice_Skip_Var_Take_Var s2, s3, s4
            3: Return (1) s3
            """);
    }

    [Fact]
    public void String_left_constant_of_String_dropLeft_compiles_to_fused_slice()
    {
        const string ElmModuleText =
            """
            module Test exposing (..)


            testFunction skipCount source =
                String.left 3 (String.dropLeft skipCount source)
            """;

        var parsedEnvironment =
            ElmCompilerTestHelper.CompileElmModules(
                [ElmModuleText],
                disableInlining: false).parsedEnv;

        var functionValue =
            parsedEnvironment.Modules
            .Single(module => module.moduleName is "Test")
            .moduleContent.FunctionDeclarations["testFunction"];

        var parseCache = new PineVMParseCache();

        var functionRecord =
            FunctionRecord.ParseFunctionRecordTagged(functionValue, parseCache)
            .Extract(error => throw new Exception(error));

        var renderedFrame =
            RenderFrame(
                functionRecord.InnerFunction,
                parseCache);

        renderedFrame.Should().Be(
            """
            expr-0x8f52db35-no-constraint (3):
            0: s2 <- Int_Mul_Const (4) s0
            1: s2 <- Slice_Skip_Var_Take_Const (12) s1, s2
            2: Return (1) s2
            """);
    }

    private static string RenderFrame(
        Expression rootExpression,
        PineVMParseCache parseCache,
        [CallerMemberName] string memberName = "")
    {
        var frameInstructions =
            ExpressionCompilation.CompileExpression(
                rootExpression,
                specializations: [],
                parseCache,
                disableReduction: false,
                enableTailRecursionOptimization: true,
                skipInlining: (_, _) => false).Generic;

        return
            SnapshotRecorder.LogString(
                string.Concat(
                    StackInstructionTraceRenderer.RenderStackFrameIdentifier(rootExpression, frameInstructions),
                    " (",
                    frameInstructions.Instructions.Count.ToString(),
                    "):\n",
                    StackInstructionTraceRenderer.RenderStackFrameInstructions(frameInstructions)),
                memberName);
    }
}
