using Pine.Core.CodeAnalysis;
using System;
using System.Collections.Generic;
using System.Linq;

using AST = Pine.Core.Elm.Syntax.Abstract;

namespace Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

internal sealed class CaseCoverage
{
    internal enum Coverage
    {
        Complete, Incomplete, Unknown
    }

    private enum Kind
    {
        Unit, Tuple, EmptyList, Cons, Named, Integer, String, OtherLiteral
    }

    private readonly record struct Head(Kind Kind, int Arity, DeclQualifiedName? Name = null);

    private readonly record struct Family(DeclQualifiedName Name, int Size);

    private readonly Dictionary<DeclQualifiedName, Family> _constructors = [];

    internal CaseCoverage(IReadOnlyDictionary<DeclQualifiedName, AST.Declaration> declarations)
    {
        foreach (var (name, declaration) in declarations)
        {
            if (declaration is AST.Declaration.ChoiceTypeDeclaration choice)
            {
                var family = new Family(name, choice.TypeDeclaration.Constructors.Count);

                foreach (var constructor in choice.TypeDeclaration.Constructors)
                    _constructors.TryAdd(DeclQualifiedName.Create(name.Namespaces, constructor.Name), family);
            }
        }

        AddBuiltinFamily("Bool", ["True", "False"]);
        AddBuiltinFamily("Order", ["LT", "EQ", "GT"]);
    }

    private void AddBuiltinFamily(string name, string[] tags)
    {
        var family = new Family(DeclQualifiedName.Create(["Basics"], name), tags.Length);

        foreach (var tag in tags)
            _constructors.TryAdd(DeclQualifiedName.Create(["Basics"], tag), family);
    }

    internal Coverage Analyze(IEnumerable<Pattern> patterns) =>
        Check([.. patterns.Select(pattern => new[] { pattern })], 1);

    private Coverage Check(IReadOnlyList<Pattern[]> rows, int columns)
    {
        if (rows.Count is 0)
            return Coverage.Incomplete;

        if (columns is 0 || rows.Any(row => row.All(pattern => HeadOf(pattern) is null)))
            return Coverage.Complete;

        var heads = rows.Select(row => HeadOf(row[0])).OfType<Head>().Distinct().ToArray();
        var otherHead = heads.Length is 0 ? true : HasOtherHead(heads);

        // For an uncovered constructor, or an unlisted literal, only default rows can match.
        if (otherHead is true)
            return Check([.. rows.Where(row => HeadOf(row[0]) is null).Select(row => row[1..])], columns - 1);

        // Partial inference may not know the complete constructor family.
        var coverage = otherHead is null ? Coverage.Unknown : Coverage.Complete;

        foreach (var head in heads)
        {
            if (head.Kind is Kind.Integer or Kind.String or Kind.OtherLiteral)
                continue;

            var specialized = new List<Pattern[]>();

            foreach (var row in rows)
            {
                var pattern = row[0];
                var rowHead = HeadOf(pattern);

                if (rowHead is null)
                    specialized.Add([.. Enumerable.Repeat<Pattern>(s_any, head.Arity), .. row.Skip(1)]);

                else if (rowHead == head)
                    specialized.Add([.. Arguments(pattern), .. row.Skip(1)]);
            }

            switch (Check(specialized, columns - 1 + head.Arity))
            {
                case Coverage.Incomplete:
                    return Coverage.Incomplete;

                case Coverage.Unknown:
                    coverage = Coverage.Unknown;
                    break;

                case Coverage.Complete:
                    break;
            }
        }

        return coverage;
    }

    private bool? HasOtherHead(Head[] heads)
    {
        var first = heads[0];

        return first.Kind switch
        {
            Kind.EmptyList or Kind.Cons when heads.All(head => head.Kind is Kind.EmptyList or Kind.Cons) =>
            heads.Length < 2,

            Kind.Integer or Kind.String when heads.Length is 1 => true,
            Kind.Unit or Kind.Tuple when heads.Length is 1 => false,

            Kind.Named when first.Name is { } name && _constructors.TryGetValue(name, out var family) &&
                heads.All(
                    head => head.Name is { } constructor && _constructors.GetValueOrDefault(constructor) == family) =>
            heads.Length < family.Size,

            _ =>
            null
        };
    }

    private static readonly Pattern.AllPattern s_any = new();

    private static Head? HeadOf(Pattern pattern) =>
        pattern switch
        {
            Pattern.AllPattern or Pattern.VarPattern => null,
            Pattern.AsPattern alias => HeadOf(alias.Pattern),
            Pattern.UnitPattern => new(Kind.Unit, 0),
            Pattern.TuplePattern tuple => new(Kind.Tuple, tuple.Elements.Count),
            Pattern.ListPattern { Elements.Count: 0 } => new(Kind.EmptyList, 0),
            Pattern.ListPattern or Pattern.UnConsPattern => new(Kind.Cons, 2),
            Pattern.NamedPattern named => new(Kind.Named, named.Arguments.Count, named.Name),
            Pattern.IntPattern => new(Kind.Integer, 0),
            Pattern.StringPattern => new(Kind.String, 0),
            Pattern.CharPattern or Pattern.FloatPattern => new(Kind.OtherLiteral, 0),

            _ =>
            throw new NotImplementedException($"{nameof(HeadOf)} does not handle pattern: {pattern.GetType().Name}")
        };

    private static IEnumerable<Pattern> Arguments(Pattern pattern) =>
        pattern switch
        {
            Pattern.AsPattern alias => Arguments(alias.Pattern),
            Pattern.TuplePattern tuple => tuple.Elements,

            Pattern.ListPattern { Elements.Count: > 0 } list =>
            [list.Elements[0], new Pattern.ListPattern(new(list.Elements.Skip(1)))],

            Pattern.UnConsPattern cons => [cons.Head, cons.Tail],
            Pattern.NamedPattern named => named.Arguments,

            Pattern.AllPattern or Pattern.VarPattern or Pattern.UnitPattern or Pattern.ListPattern or
            Pattern.IntPattern or Pattern.StringPattern or Pattern.CharPattern or Pattern.FloatPattern =>
            [],

            _ =>
            throw new NotImplementedException($"{nameof(Arguments)} does not handle pattern: {pattern.GetType().Name}")
        };
}
