using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Files;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Testing;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.ApplicationTests;

/// <summary>
/// Tests for the <c>expression</c> parser from
/// <c>ElmSyntax.Concrete.Parser.FromString</c> (elm-in-elm\pine-elm-syntax\src\ElmSyntax\Concrete\Parser\FromString.elm).
/// These tests compile the current concrete syntax parser and call
/// <c>ElmSyntax.Concrete.Parser.FromString.parseExpression</c> directly.
/// Each test asserts on the parsed result and on the runtime cost snapshot from
/// <see cref="EvalWorkCountersFormatting.FormatCounts"/>.
/// </summary>
public class ElmParserExpressionTests
{
    /// <summary>
    /// Test wrapper module that imports the concrete syntax expression parser
    /// and exposes thin functions for exercising it from C# tests.
    /// Each wrapper calls <c>ElmSyntax.Concrete.Parser.FromString.parseExpression</c>
    /// directly on the input string.
    /// </summary>
    private const string TestModuleText =
        """"
        module ElmParserExpressionTestModule exposing (..)

        import ElmSyntax.Concrete.Parser.FromString
        import ElmSyntax.Concrete.Expression exposing (Expression(..))
        import ElmSyntax.Concrete.Node exposing (Node(..))


        parseExpression : String -> Result String Expression
        parseExpression exprText =
            ElmSyntax.Concrete.Parser.FromString.parseExpression exprText


        parseIntLiteral : String -> Int
        parseIntLiteral input =
            case parseExpression input of
                Ok (IntegerLiteral n) ->
                    n

                _ ->
                    -1


        parseStringLiteral : String -> String
        parseStringLiteral input =
            case parseExpression input of
                Ok (StringLiteral s _) ->
                    s

                _ ->
                    ""


        parseCharLiteral : String -> String
        parseCharLiteral input =
            case parseExpression input of
                Ok (CharLiteral c) ->
                    String.fromChar (Char.fromCode c)
        
                _ ->
                    ""

        """"
        ;

    private static readonly Lazy<ElmInteractiveEnvironment.ParsedInteractiveEnvironment> s_env =
        new(
            () =>
            {
                var bundledTree =
                    BundledFiles.CompilerSourceContainerFilesDefault.Value;

                var kernelModulesTree =
                    BundledFiles.ElmKernelModulesDefault.Value;

                var elmSyntaxSrcTree =
                    bundledTree
                    .GetNodeAtPath(["pine-elm-syntax", "src"])
                    ?? throw new Exception("Did not find pine-elm-syntax/src");

                // Merge the elm-syntax source files into the kernel modules tree.
                var mergedTree = kernelModulesTree;

                foreach (var (path, file) in elmSyntaxSrcTree.EnumerateFilesTransitive())
                {
                    mergedTree = mergedTree.SetNodeAtPathSorted(path, FileTree.File(file));
                }

                // Add our test module
                var treeWithTest =
                    mergedTree.SetNodeAtPathSorted(
                        ["ElmParserExpressionTestModule.elm"],
                        FileTree.File(Encoding.UTF8.GetBytes(TestModuleText)));

                var rootFilePaths =
                    treeWithTest.EnumerateFilesTransitive()
                    .Where(
                        b =>
                        b.path[^1].Equals("ElmParserExpressionTestModule.elm", StringComparison.OrdinalIgnoreCase))
                    .Select(b => (IReadOnlyList<string>)b.path)
                    .ToList();

                var compiledEnv =
                    ElmCompilerTestHelper.CompileInteractiveEnvironmentFromFiles(
                        treeWithTest,
                        rootFilePaths: rootFilePaths)
                    .Map(r => r.compiledEnvValue)
                    .Extract(err => throw new Exception("Failed compiling: " + err));

                return
                    ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiledEnv)
                    .Extract(err => throw new Exception("Failed parsing: " + err));
            });

    private static PineValue GetTestFunction(string name) =>
        s_env.Value.Modules
        .First(m => m.moduleName is "ElmParserExpressionTestModule")
        .moduleContent.FunctionDeclarations[name];

    private readonly Core.Runtime.IntermediateVM.PineVM _vm =
        ElmCompilerTestHelper.PineVMForProfiling(_ => { });

    /// <summary>
    /// Shared <see cref="CompareInterpreterWithIntermediateVM"/> instance built from the same
    /// source corpus used by the rest of this class. Wraps the existing VM-only test pattern
    /// in the framework that additionally evaluates each root expression through the
    /// <see cref="ElmSyntaxInterpreter"/>, so tests can assert both the VM-side
    /// <see cref="EvalWorkCounters"/> and the interpreter-side
    /// <see cref="ElmSyntaxInterpreterEvalWorkCounters"/> snapshot from a single
    /// <c>Eval(...)</c> call.
    /// </summary>
    private static readonly Lazy<CompareInterpreterWithIntermediateVM> s_compareFramework =
        new(BuildCompareFramework);

    private static CompareInterpreterWithIntermediateVM BuildCompareFramework()
    {
        var bundledTree =
            BundledFiles.CompilerSourceContainerFilesDefault.Value;

        var kernelModulesTree =
            BundledFiles.ElmKernelModulesDefault.Value;

        var elmSyntaxSrcTree =
            bundledTree
            .GetNodeAtPath(["pine-elm-syntax", "src"])
            ?? throw new Exception("Did not find pine-elm-syntax/src");

        var mergedTree = kernelModulesTree;

        foreach (var (path, file) in elmSyntaxSrcTree.EnumerateFilesTransitive())
        {
            mergedTree = mergedTree.SetNodeAtPathSorted(path, FileTree.File(file));
        }

        var treeWithTest =
            mergedTree.SetNodeAtPathSorted(
                ["ElmParserExpressionTestModule.elm"],
                FileTree.File(Encoding.UTF8.GetBytes(TestModuleText)));

        var rootFilePaths =
            treeWithTest.EnumerateFilesTransitive()
            .Where(
                b =>
                b.path[^1].Equals("ElmParserExpressionTestModule.elm", StringComparison.OrdinalIgnoreCase))
            .Select(b => (IReadOnlyList<string>)b.path)
            .ToList();

        return
            CompareInterpreterWithIntermediateVM.Prepare(
                appCodeTree: treeWithTest,
                rootFilePaths: rootFilePaths,
                entryPoints:
                [
                DeclQualifiedName.Create(
                    ["ElmParserExpressionTestModule"],
                    "parseCharLiteral"),
                DeclQualifiedName.Create(
                    ["ElmParserExpressionTestModule"],
                    "parseExpression"),
                ]);
    }

    private static ElmValue ElmString(string s) =>
        ElmValue.StringInstance(s);

    [Fact]
    public void Expression_int_literal()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseIntLiteral"),
                ElmString("123"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """  "123"  """.Trim());

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 13
            BuildListCount: 15
            BuildListItemCount: 80
            LoopIterationCount: 3
            InstructionCount: 424
            PhysicalDispatchCount: 224
            SlotCopyCount: 50
            FrameCount: 14
            FrameSlotCount: 410
            LogicalFrameSlotCount: 721
            ArgumentSlotCount: 52
            PhysicalListBuildCount: 15
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_string_literal()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseStringLiteral"),
                ElmString("\"hello world\""),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """  "hello world"  """.Trim());

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 12
            BuildListCount: 21
            BuildListItemCount: 103
            LoopIterationCount: 11
            InstructionCount: 500
            PhysicalDispatchCount: 270
            SlotCopyCount: 70
            FrameCount: 13
            FrameSlotCount: 400
            LogicalFrameSlotCount: 741
            ArgumentSlotCount: 53
            PhysicalListBuildCount: 21
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_char_literal()
    {
        var report = s_compareFramework.Value.Eval("""parseCharLiteral "'&'" """);

        report.Value.Should().Be(ElmString("&"));

        EvalWorkCountersFormatting.FormatCounts(report.VmCounters).ShouldBeWithDiff(
            """
            InvocationCount: 13
            BuildListCount: 21
            BuildListItemCount: 100
            LoopIterationCount: 1
            InstructionCount: 512
            PhysicalDispatchCount: 286
            SlotCopyCount: 69
            FrameCount: 14
            FrameSlotCount: 418
            LogicalFrameSlotCount: 768
            ArgumentSlotCount: 59
            PhysicalListBuildCount: 21
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);

        // Snapshot of the Elm syntax interpreter's metrics for the same root expression.
        // The interpreter's counts (especially DirectFunctionApplicationCount) are far higher
        // than the VM's InvocationCount because the interpreter dispatches every named
        // reference, whereas the VM has already inlined and lowered most of those into
        // direct bytecode. The gap is itself a useful signal: it identifies how much work
        // the Elm-source level still entails before optimization, which can guide further
        // optimization opportunities.
        ElmSyntaxInterpreterEvalWorkCountersFormatting.FormatCounts(report.InterpreterCounters).ShouldBeWithDiff(
            """
            InstructionLoopCount: 2_182
            DirectFunctionApplicationCount: 338
            FunctionValueApplicationCount: 1
            PineBuiltinInvocationCount: 143
            """);
    }

    [Fact]
    public void Expression_empty_list()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("[]"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """Ok (ListExpr Empty)""");

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 13
            BuildListCount: 13
            BuildListItemCount: 74
            LoopIterationCount: 0
            InstructionCount: 363
            PhysicalDispatchCount: 193
            SlotCopyCount: 47
            FrameCount: 14
            FrameSlotCount: 388
            LogicalFrameSlotCount: 706
            ArgumentSlotCount: 51
            PhysicalListBuildCount: 13
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_list_one_item()
    {
        var report = s_compareFramework.Value.Eval("""parseExpression "[1]" """);

        var rendered = ElmValue.RenderAsElmExpression(report.Value);

        rendered.expressionString.Should().Be(
            """Ok (ListExpr (NonEmpty (Node { end = { column = 3, row = 1 }, start = { column = 2, row = 1 } } (IntegerLiteral "1")) []))""");

        EvalWorkCountersFormatting.FormatCounts(report.VmCounters).ShouldBeWithDiff(
            """
            InvocationCount: 26
            BuildListCount: 32
            BuildListItemCount: 174
            LoopIterationCount: 1
            InstructionCount: 801
            PhysicalDispatchCount: 422
            SlotCopyCount: 104
            FrameCount: 27
            FrameSlotCount: 722
            LogicalFrameSlotCount: 1_306
            ArgumentSlotCount: 108
            PhysicalListBuildCount: 32
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);

        // The independent interpreter measures canonical source, not optimized compiler expressions.
        ElmSyntaxInterpreterEvalWorkCountersFormatting.FormatCounts(report.InterpreterCounters).ShouldBeWithDiff(
            """
            InstructionLoopCount: 4_115
            DirectFunctionApplicationCount: 629
            FunctionValueApplicationCount: 1
            PineBuiltinInvocationCount: 267
            """);
    }

    [Fact]
    public void Expression_list_ten_items()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("[1,2,3,4,5,6,7,8,9,10]"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """
            Ok (ListExpr (NonEmpty (Node { end = { column = 3, row = 1 }, start = { column = 2, row = 1 } } (IntegerLiteral "1")) [ ({ column = 3, row = 1 }, Node { end = { column = 5, row = 1 }, start = { column = 4, row = 1 } } (IntegerLiteral "2")), ({ column = 5, row = 1 }, Node { end = { column = 7, row = 1 }, start = { column = 6, row = 1 } } (IntegerLiteral "3")), ({ column = 7, row = 1 }, Node { end = { column = 9, row = 1 }, start = { column = 8, row = 1 } } (IntegerLiteral "4")), ({ column = 9, row = 1 }, Node { end = { column = 11, row = 1 }, start = { column = 10, row = 1 } } (IntegerLiteral "5")), ({ column = 11, row = 1 }, Node { end = { column = 13, row = 1 }, start = { column = 12, row = 1 } } (IntegerLiteral "6")), ({ column = 13, row = 1 }, Node { end = { column = 15, row = 1 }, start = { column = 14, row = 1 } } (IntegerLiteral "7")), ({ column = 15, row = 1 }, Node { end = { column = 17, row = 1 }, start = { column = 16, row = 1 } } (IntegerLiteral "8")), ({ column = 17, row = 1 }, Node { end = { column = 19, row = 1 }, start = { column = 18, row = 1 } } (IntegerLiteral "9")), ({ column = 19, row = 1 }, Node { end = { column = 22, row = 1 }, start = { column = 20, row = 1 } } (IntegerLiteral "10")) ]))
            """.Trim());

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 144
            BuildListCount: 194
            BuildListItemCount: 1_056
            LoopIterationCount: 11
            InstructionCount: 4_695
            PhysicalDispatchCount: 2_430
            SlotCopyCount: 607
            FrameCount: 145
            FrameSlotCount: 3_775
            LogicalFrameSlotCount: 6_763
            ArgumentSlotCount: 641
            PhysicalListBuildCount: 194
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_application_with_various_argument_kinds()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("alfa 79 \"hello world\" beta [41] (\\gamma -> delta gamma)"),
                _vm);

        var valueAsExpression =
            ElmValue.RenderAsElmExpression(value);

        valueAsExpression.expressionString.Should().Be(
            """Ok (Application (Node { end = { column = 5, row = 1 }, start = { column = 1, row = 1 } } (Identifier [] "alfa")) [ Node { end = { column = 8, row = 1 }, start = { column = 6, row = 1 } } (IntegerLiteral "79"), Node { end = { column = 22, row = 1 }, start = { column = 9, row = 1 } } (StringLiteral "hello world" (Just "hello world")), Node { end = { column = 27, row = 1 }, start = { column = 23, row = 1 } } (Identifier [] "beta"), Node { end = { column = 32, row = 1 }, start = { column = 28, row = 1 } } (ListExpr (NonEmpty (Node { end = { column = 31, row = 1 }, start = { column = 29, row = 1 } } (IntegerLiteral "41")) [])), Node { end = { column = 56, row = 1 }, start = { column = 33, row = 1 } } (Parenthesized (Node { end = { column = 55, row = 1 }, start = { column = 34, row = 1 } } (LambdaExpression { arguments = [ Node { end = { column = 40, row = 1 }, start = { column = 35, row = 1 } } (VarPattern "gamma") ], arrowLocation = { column = 41, row = 1 }, backslashLocation = { column = 34, row = 1 }, expression = Node { end = { column = 55, row = 1 }, start = { column = 44, row = 1 } } (Application (Node { end = { column = 49, row = 1 }, start = { column = 44, row = 1 } } (Identifier [] "delta")) [ Node { end = { column = 55, row = 1 }, start = { column = 50, row = 1 } } (Identifier [] "gamma") ]) }))) ])""");

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 112
            BuildListCount: 159
            BuildListItemCount: 858
            LoopIterationCount: 41
            InstructionCount: 3_577
            PhysicalDispatchCount: 1_906
            SlotCopyCount: 416
            FrameCount: 113
            FrameSlotCount: 3_199
            LogicalFrameSlotCount: 5_843
            ArgumentSlotCount: 482
            PhysicalListBuildCount: 159
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_flat_list_forty_items()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString(
                    "[1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,100,101,102,103,104,105,106,107,108,109]"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """"
            Ok (ListExpr (NonEmpty (Node { end = { column = 3, row = 1 }, start = { column = 2, row = 1 } } (IntegerLiteral "1")) [ ({ column = 3, row = 1 }, Node { end = { column = 5, row = 1 }, start = { column = 4, row = 1 } } (IntegerLiteral "2")), ({ column = 5, row = 1 }, Node { end = { column = 7, row = 1 }, start = { column = 6, row = 1 } } (IntegerLiteral "3")), ({ column = 7, row = 1 }, Node { end = { column = 9, row = 1 }, start = { column = 8, row = 1 } } (IntegerLiteral "4")), ({ column = 9, row = 1 }, Node { end = { column = 11, row = 1 }, start = { column = 10, row = 1 } } (IntegerLiteral "5")), ({ column = 11, row = 1 }, Node { end = { column = 13, row = 1 }, start = { column = 12, row = 1 } } (IntegerLiteral "6")), ({ column = 13, row = 1 }, Node { end = { column = 15, row = 1 }, start = { column = 14, row = 1 } } (IntegerLiteral "7")), ({ column = 15, row = 1 }, Node { end = { column = 17, row = 1 }, start = { column = 16, row = 1 } } (IntegerLiteral "8")), ({ column = 17, row = 1 }, Node { end = { column = 19, row = 1 }, start = { column = 18, row = 1 } } (IntegerLiteral "9")), ({ column = 19, row = 1 }, Node { end = { column = 22, row = 1 }, start = { column = 20, row = 1 } } (IntegerLiteral "10")), ({ column = 22, row = 1 }, Node { end = { column = 25, row = 1 }, start = { column = 23, row = 1 } } (IntegerLiteral "11")), ({ column = 25, row = 1 }, Node { end = { column = 28, row = 1 }, start = { column = 26, row = 1 } } (IntegerLiteral "12")), ({ column = 28, row = 1 }, Node { end = { column = 31, row = 1 }, start = { column = 29, row = 1 } } (IntegerLiteral "13")), ({ column = 31, row = 1 }, Node { end = { column = 34, row = 1 }, start = { column = 32, row = 1 } } (IntegerLiteral "14")), ({ column = 34, row = 1 }, Node { end = { column = 37, row = 1 }, start = { column = 35, row = 1 } } (IntegerLiteral "15")), ({ column = 37, row = 1 }, Node { end = { column = 40, row = 1 }, start = { column = 38, row = 1 } } (IntegerLiteral "16")), ({ column = 40, row = 1 }, Node { end = { column = 43, row = 1 }, start = { column = 41, row = 1 } } (IntegerLiteral "17")), ({ column = 43, row = 1 }, Node { end = { column = 46, row = 1 }, start = { column = 44, row = 1 } } (IntegerLiteral "18")), ({ column = 46, row = 1 }, Node { end = { column = 49, row = 1 }, start = { column = 47, row = 1 } } (IntegerLiteral "19")), ({ column = 49, row = 1 }, Node { end = { column = 52, row = 1 }, start = { column = 50, row = 1 } } (IntegerLiteral "20")), ({ column = 52, row = 1 }, Node { end = { column = 55, row = 1 }, start = { column = 53, row = 1 } } (IntegerLiteral "21")), ({ column = 55, row = 1 }, Node { end = { column = 58, row = 1 }, start = { column = 56, row = 1 } } (IntegerLiteral "22")), ({ column = 58, row = 1 }, Node { end = { column = 61, row = 1 }, start = { column = 59, row = 1 } } (IntegerLiteral "23")), ({ column = 61, row = 1 }, Node { end = { column = 64, row = 1 }, start = { column = 62, row = 1 } } (IntegerLiteral "24")), ({ column = 64, row = 1 }, Node { end = { column = 67, row = 1 }, start = { column = 65, row = 1 } } (IntegerLiteral "25")), ({ column = 67, row = 1 }, Node { end = { column = 70, row = 1 }, start = { column = 68, row = 1 } } (IntegerLiteral "26")), ({ column = 70, row = 1 }, Node { end = { column = 73, row = 1 }, start = { column = 71, row = 1 } } (IntegerLiteral "27")), ({ column = 73, row = 1 }, Node { end = { column = 76, row = 1 }, start = { column = 74, row = 1 } } (IntegerLiteral "28")), ({ column = 76, row = 1 }, Node { end = { column = 79, row = 1 }, start = { column = 77, row = 1 } } (IntegerLiteral "29")), ({ column = 79, row = 1 }, Node { end = { column = 82, row = 1 }, start = { column = 80, row = 1 } } (IntegerLiteral "30")), ({ column = 82, row = 1 }, Node { end = { column = 86, row = 1 }, start = { column = 83, row = 1 } } (IntegerLiteral "100")), ({ column = 86, row = 1 }, Node { end = { column = 90, row = 1 }, start = { column = 87, row = 1 } } (IntegerLiteral "101")), ({ column = 90, row = 1 }, Node { end = { column = 94, row = 1 }, start = { column = 91, row = 1 } } (IntegerLiteral "102")), ({ column = 94, row = 1 }, Node { end = { column = 98, row = 1 }, start = { column = 95, row = 1 } } (IntegerLiteral "103")), ({ column = 98, row = 1 }, Node { end = { column = 102, row = 1 }, start = { column = 99, row = 1 } } (IntegerLiteral "104")), ({ column = 102, row = 1 }, Node { end = { column = 106, row = 1 }, start = { column = 103, row = 1 } } (IntegerLiteral "105")), ({ column = 106, row = 1 }, Node { end = { column = 110, row = 1 }, start = { column = 107, row = 1 } } (IntegerLiteral "106")), ({ column = 110, row = 1 }, Node { end = { column = 114, row = 1 }, start = { column = 111, row = 1 } } (IntegerLiteral "107")), ({ column = 114, row = 1 }, Node { end = { column = 118, row = 1 }, start = { column = 115, row = 1 } } (IntegerLiteral "108")), ({ column = 118, row = 1 }, Node { end = { column = 122, row = 1 }, start = { column = 119, row = 1 } } (IntegerLiteral "109")) ]))
            """".Trim());

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 564
            BuildListCount: 734
            BuildListItemCount: 3_996
            LoopIterationCount: 81
            InstructionCount: 17_905
            PhysicalDispatchCount: 9_180
            SlotCopyCount: 2_257
            FrameCount: 565
            FrameSlotCount: 15_685
            LogicalFrameSlotCount: 27_913
            ArgumentSlotCount: 2_471
            PhysicalListBuildCount: 734
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Expression_nested_list_four_by_ten()
    {
        var (value, report) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString(
                    """
                    [ [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10 ]
                    , [ 11, 12, 13, 14, 15, 16, 17, 18, 19, 20 ]
                    , [ 21, 22, 23, 24, 25, 26, 27, 28, 29, 30 ]
                    , [ 100, 101, 102, 103, 104, 105, 106, 107, 108, 109 ]
                    ]
                    """.Trim()),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString.Should().Be(
            """"
            Ok (ListExpr (NonEmpty (Node { end = { column = 36, row = 1 }, start = { column = 3, row = 1 } } (ListExpr (NonEmpty (Node { end = { column = 6, row = 1 }, start = { column = 5, row = 1 } } (IntegerLiteral "1")) [ ({ column = 6, row = 1 }, Node { end = { column = 9, row = 1 }, start = { column = 8, row = 1 } } (IntegerLiteral "2")), ({ column = 9, row = 1 }, Node { end = { column = 12, row = 1 }, start = { column = 11, row = 1 } } (IntegerLiteral "3")), ({ column = 12, row = 1 }, Node { end = { column = 15, row = 1 }, start = { column = 14, row = 1 } } (IntegerLiteral "4")), ({ column = 15, row = 1 }, Node { end = { column = 18, row = 1 }, start = { column = 17, row = 1 } } (IntegerLiteral "5")), ({ column = 18, row = 1 }, Node { end = { column = 21, row = 1 }, start = { column = 20, row = 1 } } (IntegerLiteral "6")), ({ column = 21, row = 1 }, Node { end = { column = 24, row = 1 }, start = { column = 23, row = 1 } } (IntegerLiteral "7")), ({ column = 24, row = 1 }, Node { end = { column = 27, row = 1 }, start = { column = 26, row = 1 } } (IntegerLiteral "8")), ({ column = 27, row = 1 }, Node { end = { column = 30, row = 1 }, start = { column = 29, row = 1 } } (IntegerLiteral "9")), ({ column = 30, row = 1 }, Node { end = { column = 34, row = 1 }, start = { column = 32, row = 1 } } (IntegerLiteral "10")) ]))) [ ({ column = 1, row = 2 }, Node { end = { column = 45, row = 2 }, start = { column = 3, row = 2 } } (ListExpr (NonEmpty (Node { end = { column = 7, row = 2 }, start = { column = 5, row = 2 } } (IntegerLiteral "11")) [ ({ column = 7, row = 2 }, Node { end = { column = 11, row = 2 }, start = { column = 9, row = 2 } } (IntegerLiteral "12")), ({ column = 11, row = 2 }, Node { end = { column = 15, row = 2 }, start = { column = 13, row = 2 } } (IntegerLiteral "13")), ({ column = 15, row = 2 }, Node { end = { column = 19, row = 2 }, start = { column = 17, row = 2 } } (IntegerLiteral "14")), ({ column = 19, row = 2 }, Node { end = { column = 23, row = 2 }, start = { column = 21, row = 2 } } (IntegerLiteral "15")), ({ column = 23, row = 2 }, Node { end = { column = 27, row = 2 }, start = { column = 25, row = 2 } } (IntegerLiteral "16")), ({ column = 27, row = 2 }, Node { end = { column = 31, row = 2 }, start = { column = 29, row = 2 } } (IntegerLiteral "17")), ({ column = 31, row = 2 }, Node { end = { column = 35, row = 2 }, start = { column = 33, row = 2 } } (IntegerLiteral "18")), ({ column = 35, row = 2 }, Node { end = { column = 39, row = 2 }, start = { column = 37, row = 2 } } (IntegerLiteral "19")), ({ column = 39, row = 2 }, Node { end = { column = 43, row = 2 }, start = { column = 41, row = 2 } } (IntegerLiteral "20")) ]))), ({ column = 1, row = 3 }, Node { end = { column = 45, row = 3 }, start = { column = 3, row = 3 } } (ListExpr (NonEmpty (Node { end = { column = 7, row = 3 }, start = { column = 5, row = 3 } } (IntegerLiteral "21")) [ ({ column = 7, row = 3 }, Node { end = { column = 11, row = 3 }, start = { column = 9, row = 3 } } (IntegerLiteral "22")), ({ column = 11, row = 3 }, Node { end = { column = 15, row = 3 }, start = { column = 13, row = 3 } } (IntegerLiteral "23")), ({ column = 15, row = 3 }, Node { end = { column = 19, row = 3 }, start = { column = 17, row = 3 } } (IntegerLiteral "24")), ({ column = 19, row = 3 }, Node { end = { column = 23, row = 3 }, start = { column = 21, row = 3 } } (IntegerLiteral "25")), ({ column = 23, row = 3 }, Node { end = { column = 27, row = 3 }, start = { column = 25, row = 3 } } (IntegerLiteral "26")), ({ column = 27, row = 3 }, Node { end = { column = 31, row = 3 }, start = { column = 29, row = 3 } } (IntegerLiteral "27")), ({ column = 31, row = 3 }, Node { end = { column = 35, row = 3 }, start = { column = 33, row = 3 } } (IntegerLiteral "28")), ({ column = 35, row = 3 }, Node { end = { column = 39, row = 3 }, start = { column = 37, row = 3 } } (IntegerLiteral "29")), ({ column = 39, row = 3 }, Node { end = { column = 43, row = 3 }, start = { column = 41, row = 3 } } (IntegerLiteral "30")) ]))), ({ column = 1, row = 4 }, Node { end = { column = 55, row = 4 }, start = { column = 3, row = 4 } } (ListExpr (NonEmpty (Node { end = { column = 8, row = 4 }, start = { column = 5, row = 4 } } (IntegerLiteral "100")) [ ({ column = 8, row = 4 }, Node { end = { column = 13, row = 4 }, start = { column = 10, row = 4 } } (IntegerLiteral "101")), ({ column = 13, row = 4 }, Node { end = { column = 18, row = 4 }, start = { column = 15, row = 4 } } (IntegerLiteral "102")), ({ column = 18, row = 4 }, Node { end = { column = 23, row = 4 }, start = { column = 20, row = 4 } } (IntegerLiteral "103")), ({ column = 23, row = 4 }, Node { end = { column = 28, row = 4 }, start = { column = 25, row = 4 } } (IntegerLiteral "104")), ({ column = 28, row = 4 }, Node { end = { column = 33, row = 4 }, start = { column = 30, row = 4 } } (IntegerLiteral "105")), ({ column = 33, row = 4 }, Node { end = { column = 38, row = 4 }, start = { column = 35, row = 4 } } (IntegerLiteral "106")), ({ column = 38, row = 4 }, Node { end = { column = 43, row = 4 }, start = { column = 40, row = 4 } } (IntegerLiteral "107")), ({ column = 43, row = 4 }, Node { end = { column = 48, row = 4 }, start = { column = 45, row = 4 } } (IntegerLiteral "108")), ({ column = 48, row = 4 }, Node { end = { column = 53, row = 4 }, start = { column = 50, row = 4 } } (IntegerLiteral "109")) ]))) ]))
            """".Trim());

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 620
            BuildListCount: 802
            BuildListItemCount: 4_372
            LoopIterationCount: 144
            InstructionCount: 20_187
            PhysicalDispatchCount: 10_510
            SlotCopyCount: 2_570
            FrameCount: 621
            FrameSlotCount: 17_201
            LogicalFrameSlotCount: 30_697
            ArgumentSlotCount: 2_703
            PhysicalListBuildCount: 802
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 0
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 0
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    /// <summary>
    /// Parses the bare expression <c>"1 + 2"</c> to cover the parser's
    /// precedence-climbing path for a left-associative operator.
    /// </summary>
    [Fact]
    public void Expression_int_plus_int()
    {
        var (value, _) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("1 + 2"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString
            .Should().Be(
            """Ok (OperatorApplication (Node { end = { column = 4, row = 1 }, start = { column = 3, row = 1 } } "+") Left (Node { end = { column = 2, row = 1 }, start = { column = 1, row = 1 } } (IntegerLiteral "1")) (Node { end = { column = 6, row = 1 }, start = { column = 5, row = 1 } } (IntegerLiteral "2")))""");
    }

    /// <summary>
    /// Covers the precedence-climbing path for the left-associative
    /// <c>|&gt;</c> operator.
    /// </summary>
    [Fact]
    public void Expression_value_pipeRight_value()
    {
        var (value, _) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("a |> b"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString
            .Should().Be(
            """Ok (OperatorApplication (Node { end = { column = 5, row = 1 }, start = { column = 3, row = 1 } } "|>") Left (Node { end = { column = 2, row = 1 }, start = { column = 1, row = 1 } } (Identifier [] "a")) (Node { end = { column = 7, row = 1 }, start = { column = 6, row = 1 } } (Identifier [] "b")))""");
    }

    /// <summary>
    /// Covers the precedence-climbing path for the non-associative
    /// <c>==</c> operator.
    /// </summary>
    [Fact]
    public void Expression_value_eq_value()
    {
        var (value, _) =
            CoreLibraryModule.CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("parseExpression"),
                ElmString("a == b"),
                _vm);

        var rendered = ElmValue.RenderAsElmExpression(value);

        rendered.expressionString
            .Should().Be(
            """Ok (OperatorApplication (Node { end = { column = 5, row = 1 }, start = { column = 3, row = 1 } } "==") Non (Node { end = { column = 2, row = 1 }, start = { column = 1, row = 1 } } (Identifier [] "a")) (Node { end = { column = 7, row = 1 }, start = { column = 6, row = 1 } } (Identifier [] "b")))""");
    }
}
