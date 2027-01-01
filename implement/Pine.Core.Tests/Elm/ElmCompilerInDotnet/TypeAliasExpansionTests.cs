using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using System.Collections.Generic;
using Xunit;

using Type = Pine.Core.Elm.ElmCompilerInDotnet.TypeInference.InferredType;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class TypeAliasExpansionTests
{
    private static readonly Dictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> s_aliases =
        new()
        {
            [DeclQualifiedName.Create(["Example"], "Id")] = new([], Type.Int()),
            [DeclQualifiedName.Create(["Example"], "Box")] =
            new(["item"], new Type.ListType(new Type.TypeVariable("item")))
        };

    [Fact]
    public void Unrelated_aliases_preserve_the_original_type_tree()
    {
        var type =
            new Type.FunctionType(
                new Type.TupleType([Type.Int(), new Type.ListType(Type.String())]),
                new Type.RecordType([("x", new Type.ChoiceType(["Other"], "Id", []))]));

        TypeInference.ExpandTypeAliases(type, s_aliases, ["Example"]).Should().BeSameAs(type);
        TypeInference.ExpandTypeAliases(type, s_aliases).Should().BeSameAs(type);
    }

    [Fact]
    public void Nested_local_aliases_and_qualified_alias_arguments_are_expanded()
    {
        var type =
            new Type.OpenRecordType(
                "r",
                [("items", new Type.ChoiceType(["Example"], "Box", [new Type.ChoiceType([], "Id", [])]))]);

        TypeInference.ExpandTypeAliases(type, s_aliases, ["Example"]).Should().Be(
            new Type.OpenRecordType("r", [("items", new Type.ListType(Type.Int()))]));

        TypeInference.ExpandTypeAliases(new Type.ChoiceType(["Example"], "Id", []), s_aliases)
            .Should().Be(Type.Int());
    }

    [Fact]
    public void The_list_constructor_is_normalized_even_without_an_alias()
    {
        var type = new Type.ChoiceType(["List"], "List", [Type.Bool()]);

        TypeInference.ExpandTypeAliases(type, s_aliases).Should().Be(new Type.ListType(Type.Bool()));
    }
}
