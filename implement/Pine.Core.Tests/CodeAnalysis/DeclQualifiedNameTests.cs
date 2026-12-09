using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using System;
using Xunit;

namespace Pine.Core.Tests.CodeAnalysis;

public class DeclQualifiedNameTests
{
    [Fact]
    public void Create_and_FromString_reuse_instances_and_share_hashes()
    {
        var created = DeclQualifiedName.Create(["Elm", "Syntax", "Expression"], "parseExpr");
        var createdAgain = DeclQualifiedName.Create(["Elm", "Syntax", "Expression"], "parseExpr");
        var fromString = DeclQualifiedName.FromString("Elm.Syntax.Expression.parseExpr");

        createdAgain.Should().BeSameAs(created);
        fromString.Should().BeSameAs(created);
        fromString.GetHashCode().Should().Be(created.GetHashCode());
        fromString.FullName.Should().Be("Elm.Syntax.Expression.parseExpr");
        fromString.Namespaces.Should().Equal(["Elm", "Syntax", "Expression"]);
        fromString.DeclName.Should().Be("parseExpr");

        var sibling = DeclQualifiedName.Create(["Elm", "Syntax", "Expression"], "otherExpr");
        ReferenceEquals(sibling.Namespaces, created.Namespaces).Should().BeTrue();
    }

    [Fact]
    public void FromString_handles_unqualified_and_edge_case_dot_strings()
    {
        var unqualified = DeclQualifiedName.FromString("map");
        unqualified.Namespaces.Should().BeEmpty();
        unqualified.DeclName.Should().Be("map");
        unqualified.FullName.Should().Be("map");
        DeclQualifiedName.Create([], "map").Should().BeSameAs(unqualified);

        var empty = DeclQualifiedName.FromString("");
        empty.Namespaces.Should().BeEmpty();
        empty.DeclName.Should().Be("");
        empty.FullName.Should().Be("");

        var dotOnly = DeclQualifiedName.FromString(".");
        dotOnly.Namespaces.Should().Equal([""]);
        dotOnly.DeclName.Should().Be("");
        dotOnly.FullName.Should().Be(".");

        var doubleDot = DeclQualifiedName.FromString("A..B");
        doubleDot.Namespaces.Should().Equal(["A", ""]);
        doubleDot.DeclName.Should().Be("B");
        doubleDot.FullName.Should().Be("A..B");
        DeclQualifiedName.Create(["A", ""], "B").Should().BeSameAs(doubleDot);
    }

    [Fact]
    public void CompareTo_matches_ordinal_FullName_comparison_without_materializing_FullName()
    {
        var names =
            new[]
            {
                DeclQualifiedName.Create([], "a"),
                DeclQualifiedName.Create(["A"], "B"),
                DeclQualifiedName.Create(["A-1"], "B"),
                DeclQualifiedName.Create(["A_1"], "B"),
                DeclQualifiedName.Create(["A", "B"], "C"),
                DeclQualifiedName.Create(["A"], "B.C"),
                DeclQualifiedName.Create(["Basics"], "add"),
                DeclQualifiedName.Create(["Basics"], "sub"),
            };

        foreach (var left in names)
        {
            foreach (var right in names)
            {
                var actual = Math.Sign(left.CompareTo(right));
                var expected = Math.Sign(string.Compare(left.FullName, right.FullName, StringComparison.Ordinal));
                actual.Should().Be(expected, $"{left.FullName} vs {right.FullName}");
            }
        }
    }

    [Fact]
    public void With_expression_does_not_carry_stale_hash_or_FullName()
    {
        var original = DeclQualifiedName.Create(["ModuleA"], "foo");
        _ = original.FullName;
        _ = original.GetHashCode();

        var modified = original with { DeclName = "bar" };
        var fresh = DeclQualifiedName.Create(["ModuleA"], "bar");

        modified.FullName.Should().Be("ModuleA.bar");
        modified.Should().Be(fresh);
        modified.GetHashCode().Should().Be(fresh.GetHashCode());
        modified.Should().NotBe(original);
    }
}
