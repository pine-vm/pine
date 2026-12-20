using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet.CoreLibraryModule;
using System;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class StaticListMembershipTests
{
    [Fact]
    public void JavaScript_character_escape_compiles_its_whitespace_list_to_one_membership_instruction()
    {
        string[] path = ["elm-make-ecmascript", "src", "ElmMake", "JavaScriptLiterals.elm"];

        var source =
            BundledFiles.CompilerSourceContainerFilesDefault.Value.GetNodeAtPath(path)
            ?? throw new InvalidOperationException("Missing bundled JavaScriptLiterals.elm.");

        var compiled =
            ElmCompiler.CompileInteractiveEnvironment(
                FileTree.EmptyTree.SetNodeAtPathSorted(path, source),
                [DeclQualifiedName.Create(["ElmMake", "JavaScriptLiterals"], "characterPattern")])
            .Extract(error => throw new InvalidOperationException(error));

        var environment =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiled.compiledEnvValue)
            .Extract(error => throw new InvalidOperationException(error));

        var function = environment.Modules.Single().moduleContent.FunctionDeclarations["characterPattern"];
        var membership = MembershipInstructions(function).Should().ContainSingle().Which;
        membership.Kind.Should().Be(StackInstructionKind.Jump_If_Equal_Any_Const);
        var members = membership.Literal!.Evaluate();

        var expected =
            new[] { 0x1680, 0x2028, 0x2029, 0x202F, 0x205F, 0x3000 }.Concat(Enumerable.Range(0x2000, 11));

        ((PineValue.ListValue)members).Items.ToArray().Should().BeEquivalentTo(
            expected.Select(value => IntegerEncoding.EncodeSignedInteger(value)));

        CoreLibraryTestHelper.ApplyUnary(function, ElmValue.Integer(0x200A)).Should().Be(
            ElmValue.StringInstance("'\\u200A'"));

        CoreLibraryTestHelper.ApplyUnary(function, ElmValue.Integer(0x200B)).Should().Be(
            ElmValue.StringInstance("'\u200B'"));

        CoreLibraryTestHelper.ApplyUnary(function, ElmValue.Integer(65)).Should().Be(ElmValue.StringInstance("'A'"));
    }

    [Fact]
    public void Static_list_membership_requires_the_bundled_function_a_small_list_and_structural_equality()
    {
        var (environment, _) =
            ElmCompilerTestHelper.CompileElmModules(
                [
                """
                module Test exposing (..)

                import Dict exposing (Dict)
                import Other

                small : Int -> Bool
                small value =
                    List.member value (List.range 0 30)

                large : Int -> Bool
                large value =
                    List.member value (List.range 0 31)

                staticKeys : List ( String, Bool )
                staticKeys =
                    [ ( "x", False ), ( "y", True ) ]

                tupleMember : ( String, Bool ) -> Bool
                tupleMember value =
                    List.member value staticKeys

                unsafe : List (List (Dict Int Int)) -> Bool
                unsafe value =
                    List.member value [ [], [ [] ] ]

                custom : Int -> Bool
                custom value =
                    Other.member value [ 1, 2 ]
                """,
                """
                module Other exposing (member)

                member : Int -> List Int -> Bool
                member _ _ =
                    False
                """
                ],
                disableInlining: false);

        var functions =
            environment.Modules.Single(module => module.moduleName is "Test").moduleContent.FunctionDeclarations;

        MembershipInstructions(functions["small"]).Should().ContainSingle("the 31-value integer range")
            .Which.Literal!.GetLength().Should().Be(31);

        MembershipInstructions(functions["tupleMember"]).Should().ContainSingle("the named tuple list");
        MembershipInstructions(functions["large"]).Should().BeEmpty();
        MembershipInstructions(functions["unsafe"]).Should().BeEmpty();
        MembershipInstructions(functions["custom"]).Should().BeEmpty();

        CoreLibraryTestHelper.ApplyUnary(functions["large"], ElmValue.Integer(31)).Should().Be(ElmValue.TrueValue);

        CoreLibraryTestHelper.ApplyUnary(functions["unsafe"], ElmValue.ListInstance([])).Should().Be(
            ElmValue.TrueValue);

        CoreLibraryTestHelper.ApplyUnary(functions["custom"], ElmValue.Integer(1)).Should().Be(ElmValue.FalseValue);
    }

    private static StackInstruction[] MembershipInstructions(PineValue function)
    {
        var cache = new PineVMParseCache();

        var body =
            FunctionRecord.ParseFunctionRecordTagged(function, cache)
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var frame =
            ExpressionCompilation.CompileExpression(
                body,
                specializations: [],
                cache,
                disableReduction: false,
                skipInlining: (_, _) => false,
                enableTailRecursionOptimization: true)
            .Generic;

        return
            frame.Instructions.Where(
                instruction =>
                instruction.Kind is StackInstructionKind.Equal_Any_Const or StackInstructionKind.Jump_If_Equal_Any_Const)
            .ToArray();
    }
}
