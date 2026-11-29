using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.DotNet;

internal static class PineCSharpSourceSimplification
{
    public static string Format(
        string source,
        IReadOnlySet<string> retainedLocals,
        string? literalsTypeName = null,
        IReadOnlySet<string>? literalReferences = null)
    {
        var tree = SyntaxFactory.ParseSyntaxTree(source);
        var root = new MethodRewriter(retainedLocals, literalReferences).Visit(tree.GetRoot())!;
        root = new ReferenceRewriter().Visit(root)!;
        var unit = (CompilationUnitSyntax)root;

        if (literalsTypeName is not null &&
            unit.DescendantNodes().OfType<MemberAccessExpressionSyntax>()
            .Any(member => member.Expression.ToString() == "global::" + literalsTypeName))
        {
            var nodes = unit.DescendantNodes().ToArray();

            var declared =
                nodes.OfType<MethodDeclarationSyntax>().Select(method => method.Identifier.ValueText)
                .Concat(nodes.OfType<BaseTypeDeclarationSyntax>().Select(type => type.Identifier.ValueText))
                .Concat(nodes.OfType<ParameterSyntax>().Select(parameter => parameter.Identifier.ValueText))
                .Concat(nodes.OfType<VariableDeclaratorSyntax>().Select(variable => variable.Identifier.ValueText))
                .Concat(
                    nodes.OfType<SingleVariableDesignationSyntax>().Select(variable => variable.Identifier.ValueText))
                .Concat(
                    unit.Usings.Where(item => item.Alias is not null)
                    .Select(item => item.Alias!.Name.Identifier.ValueText)).ToHashSet();

            var moduleName = literalsTypeName.Split('.')[^1];

            if (!literalsTypeName.Contains('.'))
                declared.Add(moduleName);

            foreach (var space in nodes.OfType<BaseNamespaceDeclarationSyntax>())
                declared.Add(space.Name.ToString().Split('.')[0]);

            var alias = moduleName;

            while (declared.Contains(alias))
                alias += "Module";

            unit = (CompilationUnitSyntax)new LiteralReferenceRewriter(literalsTypeName, alias).Visit(unit)!;
            unit = unit.WithLeadingTrivia(default(SyntaxTriviaList));

            unit =
                unit.AddUsings(
                    SyntaxFactory.UsingDirective(SyntaxFactory.ParseName("global::" + literalsTypeName))
                    .WithAlias(SyntaxFactory.NameEquals(alias)).NormalizeWhitespace()
                    .WithTrailingTrivia(SyntaxFactory.LineFeed));
        }

        var used =
            unit.DescendantNodes().OfType<IdentifierNameSyntax>()
            .Where(identifier => !identifier.Ancestors().OfType<UsingDirectiveSyntax>().Any())
            .Select(identifier => identifier.Identifier.ValueText).ToHashSet();

        root =
            unit.WithUsings(
                SyntaxFactory.List(
                    unit.Usings.Where(
                        item =>
                        item.Alias is not { } alias || used.Contains(alias.Name.Identifier.ValueText))));

        root = new UnusedAliasRewriter(used).Visit(root)!;
        root = root.WithLeadingTrivia(tree.GetRoot().GetLeadingTrivia());

        return
            FormatCSharpFile.FormatSyntaxTree(tree.WithRootAndOptions(root, tree.Options))
            .Extract(error => throw new InvalidOperationException("C# formatting did not converge: " + error))
            .GetRoot().ToFullString();
    }

    private sealed class LiteralReferenceRewriter(string literalsTypeName, string alias) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitMemberAccessExpression(MemberAccessExpressionSyntax node) =>
            node.Expression.ToString() == "global::" + literalsTypeName
            ?
            node.WithExpression(SyntaxFactory.IdentifierName(alias))
            :
            base.VisitMemberAccessExpression(node);
    }

    private sealed class UnusedAliasRewriter(IReadOnlySet<string> used) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitUsingDirective(UsingDirectiveSyntax node) =>
            node.Alias is { } alias && !used.Contains(alias.Name.Identifier.ValueText) ||
            node.Alias is null && node.Name?.ToString() == "global::System.Numerics" && !used.Contains("BigInteger")
            ?
            null
            :
            node;
    }

    private sealed class MethodRewriter(
        IReadOnlySet<string> retainedLocals, IReadOnlySet<string>? literalReferences) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitMethodDeclaration(MethodDeclarationSyntax node)
        {
            if (node.Body is not { } body)
                return node;

            body = SimplifyFlow(body);

            var types =
                body.DescendantNodes().OfType<VariableDeclarationSyntax>()
                .SelectMany(
                    declaration => declaration.Variables.Select(
                        variable =>
                        (Name: variable.Identifier.ValueText, Type: declaration.Type.ToString())))
                .Concat(
                    node.ParameterList.Parameters.Where(parameter => parameter.Type is not null).Select(
                        parameter =>
                        (Name: parameter.Identifier.ValueText, Type: parameter.Type!.ToString())))
                .GroupBy(item => item.Name)
                .Where(group => group.Select(item => item.Type).Distinct().Count() == 1)
                .ToDictionary(group => group.Key, group => group.First().Type);

            body = (BlockSyntax)new CopyRewriter(types).Visit(body)!;

            var declarations =
                body.Statements.OfType<LocalDeclarationStatementSyntax>()
                .Where(
                    statement => statement.Declaration.Type is
                    IdentifierNameSyntax { Identifier.ValueText: "PineValueInProcess" or "BigInteger" } or
                    NullableTypeSyntax { ElementType: IdentifierNameSyntax { Identifier.ValueText: "BigInteger" } } or
                    NullableTypeSyntax { ElementType: PredefinedTypeSyntax { Keyword.RawKind: (int)SyntaxKind.BoolKeyword } } or
                    PredefinedTypeSyntax { Keyword.RawKind: (int)SyntaxKind.BoolKeyword or (int)SyntaxKind.LongKeyword } or
                    TupleTypeSyntax)
                .ToDictionary(statement => statement.Declaration.Variables.Single().Identifier.ValueText);

            var scopes = new Dictionary<string, BlockSyntax>();

            foreach (var identifier in body.DescendantNodes().OfType<IdentifierNameSyntax>())
            {
                var name = identifier.Identifier.ValueText;

                if (!declarations.ContainsKey(name) || !IsValueReference(identifier))
                {
                    continue;
                }

                var scope = identifier.Ancestors().OfType<BlockSyntax>().First();

                if (scopes.TryGetValue(name, out var previous))
                {
                    var ancestors = scope.AncestorsAndSelf().OfType<BlockSyntax>().ToHashSet();
                    scope = previous.AncestorsAndSelf().OfType<BlockSyntax>().First(ancestors.Contains);
                }

                scopes[name] = scope;
            }

            var removed = new HashSet<string>();
            var moved = new Dictionary<BlockSyntax, List<LocalDeclarationStatementSyntax>>();

            var writes =
                body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsWrite)
                .Select(identifier => identifier.Identifier.ValueText).ToHashSet();

            foreach (var (name, declaration) in declarations)
            {
                if (retainedLocals.Contains(name))
                    continue;

                var initial = declaration.Declaration.Variables.Single().Initializer?.Value;

                if (initial is not null &&
                    (initial is not DefaultExpressionSyntax and not LiteralExpressionSyntax && !IsCopy(initial) ||
                    initial.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>()
                    .Any(identifier => writes.Contains(identifier.Identifier.ValueText))))
                {
                    continue;
                }

                if (!scopes.TryGetValue(name, out var scope))
                    removed.Add(name);

                else if (scope != body)
                {
                    removed.Add(name);

                    if (!moved.TryGetValue(scope, out var items))
                        moved.Add(scope, items = []);

                    items.Add(declaration);
                }
            }

            var scopeRewriter = new BlockRewriter(body, removed, moved, retainedLocals);
            var rewritten = (BlockSyntax)scopeRewriter.Visit(body)!;
            rewritten = (BlockSyntax)new DeadCopyRewriter(scopeRewriter.DeadCopies).Visit(rewritten)!;
            rewritten = StructureBranches(SimplifyFlow(rewritten));

            rewritten =
                (BlockSyntax)new ForwardingLocalRewriter(rewritten, types, node.ReturnType, retainedLocals).Visit(
                    rewritten)!;

            while (new BooleanJoinRewriter(rewritten, retainedLocals).Rewrite() is { } folded)
                rewritten = StructureBranches(folded);

            rewritten = StructureLoops(rewritten);
            rewritten = ForwardInvariantCopies(rewritten, node.ParameterList.Parameters, types);
            rewritten = HoistInvariantLoopExits(rewritten, types);

            rewritten = InlineSingleUseLiterals(rewritten, retainedLocals, literalReferences);

            return node.WithBody(rewritten);
        }
    }

    private sealed class ReferenceRewriter : CSharpSyntaxRewriter
    {
        private readonly Dictionary<MethodDeclarationSyntax, HashSet<string>> _locals = [];

        private readonly Dictionary<ClassDeclarationSyntax, string> _owners = [];

        public override SyntaxNode? VisitMemberAccessExpression(MemberAccessExpressionSyntax node)
        {
            var owner = node.Expression.ToString();
            var name = node.Name.Identifier.ValueText;
            var containingClass = node.Ancestors().OfType<ClassDeclarationSyntax>().LastOrDefault();

            if (containingClass is null)
                return base.VisitMemberAccessExpression(node);

            if (!_owners.TryGetValue(containingClass, out var qualifiedClass))
            {
                var namespaceName =
                    node.Ancestors().OfType<BaseNamespaceDeclarationSyntax>()
                    .Select(item => item.Name.ToString()).Reverse().ToArray();

                _owners[containingClass] =
                    qualifiedClass =
                        "global::" +
                        string.Join(".", namespaceName.Append(containingClass.Identifier.ValueText));
            }

            var shadows = false;

            if (node.Ancestors().OfType<MethodDeclarationSyntax>().FirstOrDefault() is { } method)
            {
                if (!_locals.TryGetValue(method, out var locals))
                {
                    _locals[method] =
                        locals =
                            [
                                .. method.ParameterList
                                .Parameters.Select(parameter => parameter.Identifier.ValueText),
                                .. method.DescendantNodes().OfType<VariableDeclaratorSyntax>().Select(
                                    variable => variable.Identifier.ValueText),
                                .. method.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Select(
                                    variable => variable.Identifier.ValueText),
                            ];
                }

                shadows = locals.Contains(name);
            }

            return
                owner == qualifiedClass && !shadows
                ?
                node.Name.WithTriviaFrom(node)
                :
                base.VisitMemberAccessExpression(node);
        }
    }

    private sealed class BlockRewriter(
        BlockSyntax methodBody,
        IReadOnlySet<string> removed,
        IReadOnlyDictionary<BlockSyntax, List<LocalDeclarationStatementSyntax>> moved,
        IReadOnlySet<string> retained) : CSharpSyntaxRewriter
    {
        public HashSet<string> DeadCopies { get; } = [];

        public override SyntaxNode? VisitBlock(BlockSyntax node)
        {
            var rewritten = (BlockSyntax)base.VisitBlock(node)!;
            var statements = rewritten.Statements;

            if (node == methodBody)
            {
                statements =
                    SyntaxFactory.List(
                        statements.Where(
                            statement =>
                            statement is not LocalDeclarationStatementSyntax declaration ||
                            !removed.Contains(declaration.Declaration.Variables.Single().Identifier.ValueText)));
            }

            if (moved.TryGetValue(node, out var declarations))
                statements = statements.InsertRange(0, declarations);

            foreach (var declarationName in statements.OfType<LocalDeclarationStatementSyntax>()
                .Select(item => item.Declaration.Variables.Single().Identifier.ValueText).ToArray())
            {
                var declaration =
                    statements.OfType<LocalDeclarationStatementSyntax>()
                    .Single(item => item.Declaration.Variables.Single().Identifier.ValueText == declarationName);

                var variable = declaration.Declaration.Variables.Single();

                if (variable.Initializer is null || retained.Contains(variable.Identifier.ValueText))
                    continue;

                var initial = variable.Initializer.Value;

                if (initial is not DefaultExpressionSyntax && !IsCopy(initial) &&
                    !(initial is LiteralExpressionSyntax literal && literal.Token.ValueText == "0"))
                {
                    continue;
                }

                var name = variable.Identifier.ValueText;

                var reads =
                    statements.Where(statement => statement != declaration)
                    .SelectMany(statement => statement.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>())
                    .Where(identifier => identifier.Identifier.ValueText == name && !IsWrite(identifier)).ToArray();

                if (reads.Length == 0)
                {
                    DeadCopies.Add(name);

                    statements =
                        SyntaxFactory.List(
                            statements.Where(
                                statement => statement != declaration &&
                                    !(statement is ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax assignment } &&
                                    assignment.Left.ToString() == name && IsCopy(assignment.Right))));

                    continue;
                }

                var first =
                    statements.First(
                        statement => statement != declaration &&
                            statement.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>()
                            .Any(identifier => identifier.Identifier.ValueText == name));

                if (first is ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax definition } &&
                    definition.Left.ToString() == name && !statements.OfType<LabeledStatementSyntax>().Any())
                {
                    var initialized =
                        declaration.WithDeclaration(
                            declaration.Declaration.WithVariables(
                                SyntaxFactory.SingletonSeparatedList(
                                    variable.WithInitializer(SyntaxFactory.EqualsValueClause(definition.Right)))));

                    statements =
                        SyntaxFactory.List(
                            statements.Where(item => item != declaration)
                            .Select(item => item == first ? initialized : item));
                }
            }

            for (var index = statements.Count - 2; index >= 0; --index)
            {
                if (statements[index + 1] is not LabeledStatementSyntax destination)
                    continue;

                var statement = RemoveTrailingGoto(statements[index], destination.Identifier.ValueText);

                statements =
                    statement is null
                    ?
                    statements.RemoveAt(index)
                    :
                    statements.Replace(statements[index], statement);
            }

            return rewritten.WithStatements(statements);
        }
    }

    private sealed class DeadCopyRewriter(IReadOnlySet<string> removed) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitExpressionStatement(ExpressionStatementSyntax node) =>
            node.Expression is AssignmentExpressionSyntax { Left: IdentifierNameSyntax target } assignment &&
            removed.Contains(target.Identifier.ValueText) &&
            IsCopy(assignment.Right)
            ?
            null
            :
            base.VisitExpressionStatement(node);

        public override SyntaxNode? VisitIdentifierName(IdentifierNameSyntax node) =>
            removed.Contains(node.Identifier.ValueText) && IsWrite(node)
            ?
            SyntaxFactory.IdentifierName("_").WithTriviaFrom(node)
            :
            node;
    }

    private static bool IsValueReference(IdentifierNameSyntax identifier) =>
        identifier.Parent is not (QualifiedNameSyntax or AliasQualifiedNameSyntax) &&
        !(identifier.Parent is MemberAccessExpressionSyntax member && member.Name == identifier);

    private static bool IsWrite(IdentifierNameSyntax identifier) =>
        identifier.Ancestors().TakeWhile(node => node is not StatementSyntax).OfType<AssignmentExpressionSyntax>()
        .Any(assignment => assignment.Left.Span.Contains(identifier.Span)) ||
        identifier.Parent is PrefixUnaryExpressionSyntax prefix &&
        prefix.Kind() is SyntaxKind.PreIncrementExpression or SyntaxKind.PreDecrementExpression ||
        identifier.Parent is PostfixUnaryExpressionSyntax postfix &&
        postfix.Kind() is SyntaxKind.PostIncrementExpression or SyntaxKind.PostDecrementExpression ||
        identifier.Parent is ArgumentSyntax argument &&
        argument.RefKindKeyword.Kind() is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword;

    private static bool IsCopy(ExpressionSyntax expression) =>
        expression is IdentifierNameSyntax || expression.IsKind(SyntaxKind.DefaultLiteralExpression) ||
        expression.ToString() == "PineValueInProcess.EmptyList";

    private sealed class ForwardingLocalRewriter(
        BlockSyntax body,
        IReadOnlyDictionary<string, string> types,
        TypeSyntax returnType,
        IReadOnlySet<string> retained) : CSharpSyntaxRewriter
    {
        private ILookup<string, IdentifierNameSyntax>? _references;

        public override SyntaxNode? VisitBlock(BlockSyntax node)
        {
            if (node.Parent is LocalFunctionStatementSyntax or AnonymousFunctionExpressionSyntax)
                return node;

            var rewritten = (BlockSyntax)base.VisitBlock(node)!;
            var statements = rewritten.Statements;

            for (var index = statements.Count - 2; index >= 0; --index)
            {
                if (statements[index] is not LocalDeclarationStatementSyntax
                    {
                        Modifiers.Count: 0,
                        UsingKeyword.RawKind: 0,
                        Declaration: { Type: { } localType, Variables: [{ Initializer.Value: { } value } local] }
                    } ||
                    retained.Contains(local.Identifier.ValueText))
                {
                    continue;
                }

                var name = local.Identifier.ValueText;
                var type = localType.ToString();

                if (type is not ("PineValueInProcess" or "BigInteger" or "BigInteger?" or "bool" or "bool?" or "long"))
                    continue;

                if (Forward(statements[index + 1], name, type, value) is not { } replacement)
                    continue;

                _references ??=
                    body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsValueReference)
                    .ToLookup(identifier => identifier.Identifier.ValueText);

                if (_references[name].Count() != 1)
                    continue;

                statements = statements.Replace(statements[index + 1], replacement).RemoveAt(index);
            }

            return rewritten.WithStatements(statements);
        }

        // Only consume the entire value at the next statement, so computation cannot move past
        // another operand or run conditionally. Keep the original implicit conversion.
        private StatementSyntax? Forward(StatementSyntax next, string name, string type, ExpressionSyntax value)
        {
            if (next is ExpressionStatementSyntax
                {
                    Expression: AssignmentExpressionSyntax { Left: IdentifierNameSyntax target } assignment
                } expression && assignment.IsKind(SyntaxKind.SimpleAssignmentExpression) &&
                ReadsLocal(assignment.Right, name) && types.GetValueOrDefault(target.Identifier.ValueText) == type)
            {
                return expression.WithExpression(assignment.WithRight(value));
            }

            if (next is ReturnStatementSyntax returned && ReadsLocal(returned.Expression, name) &&
                returnType.ToString() == type)
            {
                return returned.WithExpression(value);
            }

            if (type != "bool" || next is not IfStatementSyntax branch ||
                value.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Any() ||
                value is not (InvocationExpressionSyntax or BinaryExpressionSyntax or PrefixUnaryExpressionSyntax))
            {
                return null;
            }

            if (ReadsLocal(branch.Condition, name))
                return branch.WithCondition(value);

            return
                branch.Condition is PrefixUnaryExpressionSyntax negation &&
                negation.IsKind(SyntaxKind.LogicalNotExpression) && ReadsLocal(negation.Operand, name)
                ?
                branch.WithCondition(Negate(value))
                :
                null;
        }

        private static bool ReadsLocal(ExpressionSyntax? expression, string name) =>
            expression is IdentifierNameSyntax identifier && identifier.Identifier.ValueText == name;
    }

    private static BlockSyntax InlineSingleUseLiterals(
        BlockSyntax body, IReadOnlySet<string> retainedLocals, IReadOnlySet<string>? literalReferences)
    {
        var copies = new Dictionary<string, ExpressionSyntax>();
        ILookup<string, IdentifierNameSyntax>? references = null;

        foreach (var group in body.DescendantNodes().OfType<VariableDeclaratorSyntax>()
            .GroupBy(variable => variable.Identifier.ValueText))
        {
            if (retainedLocals.Contains(group.Key) || group.Count() != 1 ||
                group.First() is not
                {
                    Initializer.Value: { } initializer,
                    Parent: VariableDeclarationSyntax
                    {
                        Variables.Count: 1,
                        Type: { } type,
                        Parent: LocalDeclarationStatementSyntax { Modifiers.Count: 0, UsingKeyword.RawKind: 0 }
                    }
                } ||
                !IsInlineableLiteral(type, initializer))
            {
                continue;
            }

            references ??=
                body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsValueReference)
                .ToLookup(identifier => identifier.Identifier.ValueText);

            var uses = references[group.Key];

            if (uses.Count() != 1)
                continue;

            var use = uses.First();

            if (IsWrite(use) ||
                use.Parent is RefExpressionSyntax or ArgumentSyntax { RefKindKeyword.RawKind: not 0 } or
                ArgumentSyntax
                {
                    Parent.Parent: InvocationExpressionSyntax
                    { Expression: IdentifierNameSyntax { Identifier.ValueText: "nameof" } }
                })
            {
                continue;
            }

            copies.Add(group.Key, initializer);
        }

        return copies.Count == 0 ? body : (BlockSyntax)new InvariantCopyRewriter(copies).Visit(body)!;

        bool IsInlineableLiteral(TypeSyntax type, ExpressionSyntax initializer) =>
            type is PredefinedTypeSyntax { Keyword.RawKind: (int)SyntaxKind.BoolKeyword } &&
            initializer.Kind() is SyntaxKind.TrueLiteralExpression or SyntaxKind.FalseLiteralExpression ||
            type is IdentifierNameSyntax { Identifier.ValueText: "PineValueInProcess" } &&
            initializer is MemberAccessExpressionSyntax && literalReferences?.Contains(initializer.ToString()) == true;
    }

    private static BlockSyntax ForwardInvariantCopies(
        BlockSyntax body, SeparatedSyntaxList<ParameterSyntax> parameters, IReadOnlyDictionary<string, string> types)
    {
        var prefix =
            body.Statements.TakeWhile(
                statement => statement is not LabeledStatementSyntax && !ActiveGotos(statement).Any()).ToArray();

        if (prefix.Length == 0)
            return body;

        var writes =
            body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsWrite)
            .ToLookup(identifier => identifier.Identifier.ValueText);

        var firstUse =
            prefix.SelectMany(
                statement => statement.DescendantNodes().OfType<IdentifierNameSyntax>()
                .Select(identifier => (Name: identifier.Identifier.ValueText, Statement: statement)))
            .ToLookup(use => use.Name, use => use.Statement);

        var stable =
            parameters.Where(
                parameter => parameter.Modifiers.Count == 0 && !writes.Contains(parameter.Identifier.ValueText))
            .Select(parameter => parameter.Identifier.ValueText).ToHashSet();

        var pending = new HashSet<string>();
        var copies = new Dictionary<string, ExpressionSyntax>();

        foreach (var statement in prefix)
        {
            if (statement is LocalDeclarationStatementSyntax declaration && declaration.Modifiers.Count == 0 &&
                declaration.Declaration.Variables.Count == 1 &&
                declaration.Declaration.Variables[0] is { Initializer.Value: { } initializer } variable)
            {
                var name = variable.Identifier.ValueText;

                if (!writes.Contains(name))
                {
                    if (initializer is IdentifierNameSyntax source && Source(name, source) is { } replacement)
                        copies.Add(name, replacement);

                    else
                        stable.Add(name);
                }
                else if (IsCopy(initializer) || initializer is DefaultExpressionSyntax)
                    pending.Add(name);
            }

            if (statement is ExpressionStatementSyntax
                { Expression: AssignmentExpressionSyntax { Left: IdentifierNameSyntax target, Right: IdentifierNameSyntax input } })
            {
                var name = target.Identifier.ValueText;

                // The first assignment must dominate every read, including paths that enter a loop.
                if (pending.Remove(name) && firstUse[name].FirstOrDefault() == statement &&
                    Source(name, input) is { } replacement &&
                    writes[name].All(
                        write =>
                        write.Parent is AssignmentExpressionSyntax { Right: IdentifierNameSyntax other } assignment &&
                        assignment.IsKind(SyntaxKind.SimpleAssignmentExpression) && assignment.Left == write &&
                        assignment.Parent is ExpressionStatementSyntax { Parent: BlockSyntax } &&
                        Source(name, other)?.ToString() == replacement.ToString()))
                {
                    copies.Add(name, replacement);
                }
            }
        }

        return
            copies.Count == 0
            ?
            body
            :
            (BlockSyntax)new InvariantCopyRewriter(copies).Visit(body)!;

        ExpressionSyntax? Source(string target, IdentifierNameSyntax source) =>
            types.TryGetValue(target, out var type) && type is not "var" &&
            !type.StartsWith("ref ", StringComparison.Ordinal) &&
            types.GetValueOrDefault(source.Identifier.ValueText) == type
            ?
            copies.GetValueOrDefault(source.Identifier.ValueText) ??
            (stable.Contains(source.Identifier.ValueText) ? source : null)
            :
            null;
    }

    private sealed class InvariantCopyRewriter(IReadOnlyDictionary<string, ExpressionSyntax> copies)
        : Substitution(copies)
    {
        public override SyntaxNode? VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node) =>
            node.Declaration.Variables.Count == 1 &&
            Values.ContainsKey(node.Declaration.Variables[0].Identifier.ValueText)
            ?
            null
            :
            base.VisitLocalDeclarationStatement(node);

        public override SyntaxNode? VisitExpressionStatement(ExpressionStatementSyntax node) =>
            node.Expression is AssignmentExpressionSyntax { Left: IdentifierNameSyntax target } &&
            Values.ContainsKey(target.Identifier.ValueText)
            ?
            null
            :
            base.VisitExpressionStatement(node);
    }

    private class Substitution(IReadOnlyDictionary<string, ExpressionSyntax> values) : CSharpSyntaxRewriter
    {
        protected IReadOnlyDictionary<string, ExpressionSyntax> Values { get; } = values;

        public override SyntaxNode? VisitIdentifierName(IdentifierNameSyntax node) =>
            IsValueReference(node) && !IsWrite(node) &&
            Values.TryGetValue(node.Identifier.ValueText, out var value)
            ?
            value.WithTriviaFrom(node)
            :
            node;
    }

    private sealed class CopyRewriter(IReadOnlyDictionary<string, string> types) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitBlock(BlockSyntax node)
        {
            var aliases = new Dictionary<string, ExpressionSyntax>();
            var derived = new Dictionary<(string Type, string Expression), (string Name, HashSet<string> Inputs)>();
            var statements = new List<StatementSyntax>();

            var writtenAnywhere =
                node.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsWrite)
                .Select(identifier => identifier.Identifier.ValueText).ToHashSet();

            foreach (var original in node.Statements)
            {
                if (original is LabeledStatementSyntax)
                {
                    aliases.Clear();
                    derived.Clear();
                }

                var writes =
                    original.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>().Where(IsWrite)
                    .Select(identifier => identifier.Identifier.ValueText).ToHashSet();

                if (original is not ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax })
                    Invalidate(writes);

                if (original.DescendantNodesAndSelf().OfType<InvocationExpressionSyntax>().Any(
                    call => !IsPureCall(call)))
                {
                    derived.Clear();
                }

                var statement = (StatementSyntax)new Substitution(aliases).Visit(original)!;
                statement = (StatementSyntax)base.Visit(statement)!;

                if (statement is LocalDeclarationStatementSyntax declaration)
                {
                    statement =
                        declaration.WithDeclaration(
                            declaration.Declaration.WithVariables(
                                SyntaxFactory.SeparatedList(
                                    declaration.Declaration.Variables.Select(
                                        variable =>
                                        variable.Initializer is not { } initializer
                                        ?
                                        variable
                                        :
                                        variable.WithInitializer(
                                            initializer.WithValue(
                                                Bind(
                                                    variable.Identifier.ValueText,
                                                    declaration.Declaration.Type.ToString(),
                                                    initializer.Value,
                                                    !writtenAnywhere.Contains(variable.Identifier.ValueText))))))));
                }

                if (statement is ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax assignment })
                {
                    Invalidate(writes);

                    if (assignment.IsKind(SyntaxKind.SimpleAssignmentExpression) &&
                        assignment.Left is IdentifierNameSyntax target)
                    {
                        var name = target.Identifier.ValueText;

                        if (assignment.Right is IdentifierNameSyntax source && source.Identifier.ValueText == name &&
                            types.TryGetValue(name, out var type) && !type.StartsWith("ref ", StringComparison.Ordinal))
                        {
                            continue;
                        }

                        var right = Bind(name, types.GetValueOrDefault(name), assignment.Right, true);
                        statement = ((ExpressionStatementSyntax)statement).WithExpression(assignment.WithRight(right));
                    }
                }

                statements.Add(statement);
            }

            return node.WithStatements(SyntaxFactory.List(statements));

            ExpressionSyntax Bind(string name, string? type, ExpressionSyntax expression, bool alias)
            {
                var inputs =
                    expression.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>()
                    .Select(identifier => identifier.Identifier.ValueText).ToHashSet();

                if (inputs.Contains(name))
                    return expression;

                var key = (type ?? "", expression.WithoutTrivia().NormalizeWhitespace().ToString());

                if (type is not null and not "var" && IsDerived(expression))
                {
                    if (derived.TryGetValue(key, out var previous))
                        expression = SyntaxFactory.IdentifierName(previous.Name);

                    else
                        derived[key] = (name, inputs);
                }

                if (alias && expression is IdentifierNameSyntax source && source.Identifier.ValueText != name &&
                    types.TryGetValue(source.Identifier.ValueText, out var sourceType) &&
                    (type == sourceType || type == "var" && !writtenAnywhere.Contains(name)))
                {
                    aliases[name] = expression;
                }

                return expression;
            }

            void Invalidate(IReadOnlySet<string> written)
            {
                foreach (var name in aliases.Keys.ToArray())
                {
                    if (written.Contains(name) ||
                        aliases[name].DescendantNodesAndSelf().OfType<IdentifierNameSyntax>()
                        .Any(identifier => written.Contains(identifier.Identifier.ValueText)))
                    {
                        aliases.Remove(name);
                    }
                }

                foreach (var key in derived.Keys.ToArray())
                {
                    if (written.Contains(derived[key].Name) || derived[key].Inputs.Overlaps(written))
                        derived.Remove(key);
                }
            }
        }

        private bool IsDerived(ExpressionSyntax expression) =>
            expression is not IdentifierNameSyntax and not LiteralExpressionSyntax &&
            (expression is not MemberAccessExpressionSyntax member ||
            member.Name.Identifier.ValueText is "Bytes" or "Items" or "Span" or "Length" or "Value" or "HasValue") &&
            IsPure(expression);

        private bool IsPure(ExpressionSyntax expression) =>
            expression switch
            {
                IdentifierNameSyntax or LiteralExpressionSyntax => true,
                ParenthesizedExpressionSyntax parenthesized => IsPure(parenthesized.Expression),
                CastExpressionSyntax cast => IsPure(cast.Expression),

                MemberAccessExpressionSyntax member =>
                member.Name.Identifier.ValueText is "Bytes" or "Items" or "Span" or "Length" or "Value" or "HasValue" &&
                IsPure(member.Expression) ||
                member.Expression.ToString() == "PineValueInProcess" &&
                member.Name.Identifier.ValueText is "EmptyList" or "KernelTrueValue" or "KernelFalseValue" ||
                member.Name.Identifier.ValueText.StartsWith("Value_", StringComparison.Ordinal),

                InvocationExpressionSyntax call =>
                IsPureCall(call) &&
                ((MemberAccessExpressionSyntax)call.Expression).Expression is { } receiver &&
                (receiver.ToString() is "PineValueInProcess" or "BigInteger" || IsPure(receiver)) &&
                call.ArgumentList.Arguments.All(
                    argument => argument.RefKindKeyword.IsKind(SyntaxKind.None) && IsPure(argument.Expression)),

                ElementAccessExpressionSyntax element =>
                IsPure(element.Expression) &&
                element.ArgumentList.Arguments.All(argument => IsPure(argument.Expression)),

                BinaryExpressionSyntax binary => IsPure(binary.Left) && IsPure(binary.Right),

                PrefixUnaryExpressionSyntax prefix =>
                prefix.Kind() is
                SyntaxKind.UnaryPlusExpression or SyntaxKind.UnaryMinusExpression or
                SyntaxKind.LogicalNotExpression or SyntaxKind.BitwiseNotExpression && IsPure(prefix.Operand),

                ConditionalExpressionSyntax conditional =>
                IsPure(conditional.Condition) &&
                IsPure(conditional.WhenTrue) && IsPure(conditional.WhenFalse),

                ObjectCreationExpressionSyntax creation =>
                creation.Type.ToString() == "BigInteger" &&
                creation.ArgumentList is { } arguments &&
                arguments.Arguments.All(argument => IsPure(argument.Expression)),

                _ =>
                false
            };

        private bool IsPureCall(InvocationExpressionSyntax call)
        {
            if (call.Expression is not MemberAccessExpressionSyntax member)
                return false;

            var receiver = member.Expression.ToString();

            if (receiver == "PineValueInProcess")
                return member.Name.Identifier.ValueText is "AreEqual" or "CreateBool";

            if (receiver == "BigInteger")
                return member.Name.Identifier.ValueText == "Abs";

            return
                member.Name.Identifier.ValueText is "AsInteger" or "GetElementAt" or
                "GetLength" or "LengthEqual" or "Evaluate" or "EvaluateIfBlob" or "EvaluateIfList" or
                "IsBlob" or "IsList" or "Equals" &&
                member.Expression.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>().Any(
                    identifier =>
                    types.TryGetValue(identifier.Identifier.ValueText, out var type) &&
                    type is "PineValueInProcess" or "PineValue" or
                        "PineValue.BlobValue" or "PineValue.ListValue" or "BigInteger" or "BigInteger?");
        }
    }

    private static BlockSyntax SimplifyFlow(BlockSyntax body)
    {
        while (true)
        {
            var previous = body;
            var exits = new Dictionary<string, StatementSyntax>();

            foreach (var label in body.Statements.OfType<LabeledStatementSyntax>())
            {
                if (TryExit(label.Statement) is { } exit)
                    exits[label.Identifier.ValueText] = exit;
            }

            body = (BlockSyntax)new ExitRewriter(exits).Visit(body)!;

            var labels =
                body.Statements.Select((statement, index) => (statement, index))
                .Where(item => item.statement is LabeledStatementSyntax)
                .ToDictionary(
                    item => ((LabeledStatementSyntax)item.statement).Identifier.ValueText,
                    item => item.index);

            var reachable = new HashSet<int>();
            var pending = new Stack<int>();

            if (body.Statements.Count > 0)
                pending.Push(0);

            while (pending.TryPop(out var index))
            {
                if (!reachable.Add(index))
                    continue;

                var statement = body.Statements[index];

                foreach (var jump in ActiveGotos(statement))
                {
                    if (labels.TryGetValue(jump, out var target))
                        pending.Push(target);
                }

                if (FallsThrough(statement) && index + 1 < body.Statements.Count)
                    pending.Push(index + 1);
            }

            var statements = body.Statements.Where((_, index) => reachable.Contains(index)).ToArray();
            var targeted = statements.SelectMany(ActiveGotos).ToHashSet();

            body =
                body.WithStatements(
                    SyntaxFactory.List(
                        statements.SelectMany(
                            statement =>
                            statement is LabeledStatementSyntax label && !targeted.Contains(label.Identifier.ValueText)
                            ?
                            label.Statement is BlockSyntax block ? block.Statements.AsEnumerable() : [label.Statement]
                            :
                            [statement])));

            if (body.IsEquivalentTo(previous))
                return body;
        }
    }

    private static IEnumerable<string> ActiveGotos(StatementSyntax statement)
    {
        if (statement is BlockSyntax block)
        {
            foreach (var item in block.Statements)
            {
                foreach (var jump in ActiveGotos(item))
                    yield return jump;

                if (!FallsThrough(item))
                    break;
            }
        }
        else
        {
            foreach (var jump in statement.DescendantNodesAndSelf().OfType<GotoStatementSyntax>())
            {
                if (jump.Expression is IdentifierNameSyntax identifier)
                    yield return identifier.Identifier.ValueText;
            }
        }
    }

    private static bool FallsThrough(StatementSyntax statement)
    {
        if (statement is ReturnStatementSyntax or ThrowStatementSyntax or GotoStatementSyntax or ContinueStatementSyntax)
            return false;

        if (statement is LabeledStatementSyntax label)
            return FallsThrough(label.Statement);

        if (statement is BlockSyntax block)
            return block.Statements.All(FallsThrough);

        if (statement is IfStatementSyntax branch)
            return FallsThrough(branch.Statement) || branch.Else is null || FallsThrough(branch.Else.Statement);

        if (statement is SwitchStatementSyntax choice)
        {
            return
                !choice.Sections.Any(section => section.Labels.Any(label => label is DefaultSwitchLabelSyntax)) ||
                choice.Sections.Any(section => section.Statements.All(FallsThrough));
        }

        return true;
    }

    private static StatementSyntax? TryExit(StatementSyntax statement)
    {
        if (statement is ReturnStatementSyntax or ThrowStatementSyntax)
            return statement;

        if (statement is not BlockSyntax block)
            return null;

        var values = new Dictionary<string, ExpressionSyntax>();

        foreach (var item in block.Statements)
        {
            if (item is LocalDeclarationStatementSyntax declaration &&
                declaration.Declaration.Variables.All(
                    variable => variable.Initializer?.Value is { } initial &&
                        (IsCopy(initial) || initial is DefaultExpressionSyntax ||
                        declaration.Declaration.Type is IdentifierNameSyntax { Identifier.ValueText: "BigInteger" } &&
                        IsBigIntegerConstant(initial))))
            {
                foreach (var variable in declaration.Declaration.Variables)
                {
                    values[variable.Identifier.ValueText] =
                        variable.Initializer!.Value.IsKind(SyntaxKind.DefaultLiteralExpression)
                        ?
                        SyntaxFactory.DefaultExpression(declaration.Declaration.Type)
                        :
                        variable.Initializer.Value;
                }

                continue;
            }

            if (item is ExpressionStatementSyntax
                { Expression: AssignmentExpressionSyntax { Left: IdentifierNameSyntax target, Right: IdentifierNameSyntax source } })
            {
                values[target.Identifier.ValueText] = values.GetValueOrDefault(source.Identifier.ValueText, source);
                continue;
            }

            if (item is ReturnStatementSyntax or ThrowStatementSyntax)
                return (StatementSyntax)new Substitution(values).Visit(item)!;

            return null;
        }

        return null;
    }

    private sealed class ExitRewriter(IReadOnlyDictionary<string, StatementSyntax> exits) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitGotoStatement(GotoStatementSyntax node) =>
            node.IsKind(SyntaxKind.GotoStatement) && node.Expression is IdentifierNameSyntax target &&
            exits.TryGetValue(target.Identifier.ValueText, out var exit)
            ?
            exit.WithTriviaFrom(node)
            :
            node;
    }

    private static bool IsBigIntegerConstant(ExpressionSyntax expression) =>
        expression is MemberAccessExpressionSyntax
        {
            Expression: IdentifierNameSyntax { Identifier.ValueText: "BigInteger" },
            Name.Identifier.ValueText: "Zero" or "One" or "MinusOne"
        };

    private static BlockSyntax StructureBranches(BlockSyntax body)
    {
        var statements = body.Statements.ToList();

        var jumps =
            body.DescendantNodes().OfType<GotoStatementSyntax>().Select(GotoTarget).OfType<string>()
            .ToLookup(name => name);

        if (jumps.Count == 0)
            return body;

        ILookup<string, IdentifierNameSyntax>? references = null;
        var changed = false;

        for (var index = statements.Count - 1; index >= 0; --index)
        {
            if (statements[index] is not IfStatementSyntax { Else: null } branch)
                continue;

            var taken =
                branch.Statement is BlockSyntax block
                ?
                block.Statements
                :
                SyntaxFactory.SingletonList(branch.Statement);

            if (taken.LastOrDefault() is not GotoStatementSyntax jump || GotoTarget(jump) is not { } target)
                continue;

            var targetIndex = index + 1;

            while (targetIndex < statements.Count && statements[targetIndex] is not LabeledStatementSyntax)
                ++targetIndex;

            if (targetIndex == index + 1 || targetIndex == statements.Count ||
                statements[targetIndex] is not LabeledStatementSyntax alternative ||
                alternative.Identifier.ValueText != target)
            {
                continue;
            }

            var fallThrough = statements.GetRange(index + 1, targetIndex - index - 1);
            var takenWork = taken.RemoveAt(taken.Count - 1);

            if (fallThrough[^1] is GotoStatementSyntax skip)
            {
                if (targetIndex + 1 >= statements.Count ||
                    statements[targetIndex + 1] is not LabeledStatementSyntax join ||
                    GotoTarget(skip) != join.Identifier.ValueText ||
                    jumps[target].Count() != 1 ||
                    !CanMove(takenWork) ||
                    !CanMove([alternative.Statement]))
                {
                    continue;
                }

                fallThrough.RemoveAt(fallThrough.Count - 1);

                if (!CanMove(fallThrough))
                    continue;

                var alternativeBody =
                    alternative.Statement is BlockSyntax alternativeBlock && takenWork.Count == 0
                    ?
                    alternativeBlock
                    :
                    SyntaxFactory.Block(takenWork.Add(alternative.Statement));

                statements[index] =
                    branch.WithStatement(alternativeBody)
                    .WithElse(SyntaxFactory.ElseClause(SyntaxFactory.Block(fallThrough)));

                // Leave the common continuation at its original position, even if another edge also reaches it.
                statements.RemoveRange(index + 1, targetIndex - index);
            }
            else
            {
                if (fallThrough.SelectMany(ActiveGotos).Any() || !CanMove(fallThrough))
                    continue;

                var skippedBody = SyntaxFactory.Block(fallThrough);

                statements[index] =
                    takenWork.Count == 0
                    ?
                    branch.WithCondition(Negate(branch.Condition)).WithStatement(skippedBody)
                    :
                    branch.WithStatement(SyntaxFactory.Block(takenWork))
                    .WithElse(SyntaxFactory.ElseClause(skippedBody));

                statements.RemoveRange(index + 1, targetIndex - index - 1);
            }

            changed = true;
        }

        return changed ? SimplifyFlow(body.WithStatements(SyntaxFactory.List(statements))) : body;

        bool CanMove(IReadOnlyList<StatementSyntax> region)
        {
            var nodes = region.SelectMany(statement => statement.DescendantNodesAndSelf()).ToArray();

            if (nodes.Any(
                node => node is LabeledStatementSyntax or LocalFunctionStatementSyntax or
                    LocalDeclarationStatementSyntax { UsingKeyword.RawKind: not 0 }))
            {
                return false;
            }

            var names =
                nodes.OfType<VariableDeclaratorSyntax>().Select(variable => variable.Identifier.ValueText)
                .Concat(
                    nodes.OfType<SingleVariableDesignationSyntax>().Select(variable => variable.Identifier.ValueText))
                .ToHashSet();

            if (names.Count == 0)
                return true;

            // Adding a block must not hide a local that the continuation or the other arm reads or writes.
            references ??=
                body.DescendantNodes().OfType<IdentifierNameSyntax>().ToLookup(node => node.Identifier.ValueText);

            var inside = nodes.OfType<IdentifierNameSyntax>().ToLookup(node => node.Identifier.ValueText);

            return names.All(name => inside[name].Count() == references[name].Count());
        }

        static string? GotoTarget(GotoStatementSyntax jump) =>
            jump.IsKind(SyntaxKind.GotoStatement) && jump.Expression is IdentifierNameSyntax identifier
            ?
            identifier.Identifier.ValueText
            :
            null;
    }

    private static ExpressionSyntax Negate(ExpressionSyntax condition) =>
        condition is PrefixUnaryExpressionSyntax negation && negation.IsKind(SyntaxKind.LogicalNotExpression)
        ?
        negation.Operand
        :
        SyntaxFactory.PrefixUnaryExpression(SyntaxKind.LogicalNotExpression, LogicalOperand(condition));

    private static ExpressionSyntax LogicalOperand(ExpressionSyntax expression) =>
        expression is IdentifierNameSyntax or InvocationExpressionSyntax or ParenthesizedExpressionSyntax or
            MemberAccessExpressionSyntax or LiteralExpressionSyntax or PrefixUnaryExpressionSyntax
        ?
        expression
        :
        SyntaxFactory.ParenthesizedExpression(expression);

    private sealed class BooleanJoinRewriter(BlockSyntax body, IReadOnlySet<string> retained) : CSharpSyntaxRewriter
    {
        private ILookup<string, VariableDeclaratorSyntax>? _locals;

        private ILookup<string, IdentifierNameSyntax>? _references;

        private readonly HashSet<string> _folded = [];

        public BlockSyntax? Rewrite()
        {
            var rewritten = (BlockSyntax)Visit(body)!;

            if (_folded.Count == 0)
                return null;

            return
                rewritten.RemoveNodes(
                    rewritten.DescendantNodes().OfType<LocalDeclarationStatementSyntax>().Where(
                        declaration => declaration.Declaration.Variables.Count == 1 &&
                            _folded.Contains(declaration.Declaration.Variables[0].Identifier.ValueText)),
                    SyntaxRemoveOptions.KeepNoTrivia);
        }

        public override SyntaxNode? VisitBlock(BlockSyntax node)
        {
            var rewritten = (BlockSyntax)base.VisitBlock(node)!;
            var statements = rewritten.Statements;

            for (var index = statements.Count - 2; index >= 0; --index)
            {
                if (statements[index] is not IfStatementSyntax { Else: { } other } producer ||
                    statements[index + 1] is not IfStatementSyntax consumer ||
                    !TryAssignedValue(producer.Statement, out var name, out var whenTrue) ||
                    !TryAssignedValue(other.Statement, out var otherName, out var whenFalse) ||
                    name != otherName || retained.Contains(name))
                {
                    continue;
                }

                var test = consumer.Condition;
                var negated = test.IsKind(SyntaxKind.LogicalNotExpression);

                if (negated)
                    test = ((PrefixUnaryExpressionSyntax)test).Operand;

                if (test is not IdentifierNameSyntax reference || reference.Identifier.ValueText != name)
                    continue;

                // The two writes and the immediately following condition must be the entire lifetime of the join.
                _locals ??=
                    body.DescendantNodes().OfType<VariableDeclaratorSyntax>().ToLookup(v => v.Identifier.ValueText);

                if (_locals[name].Count() != 1 || !IsTrivialBoolean(_locals[name].First()) || References(name) != 3)
                    continue;

                if (producer.Condition.DescendantNodes().OfType<VariableDesignationSyntax>().Any() ||
                    whenTrue.DescendantNodes().OfType<VariableDesignationSyntax>().Any() ||
                    whenFalse.DescendantNodes().OfType<VariableDesignationSyntax>().Any())
                {
                    continue;
                }

                var condition = producer.Condition;

                // Make the constant arm the false arm before picking the short-circuiting operator.
                if (whenFalse.Kind() is not (SyntaxKind.TrueLiteralExpression or SyntaxKind.FalseLiteralExpression))
                {
                    if (whenTrue.Kind() is not (SyntaxKind.TrueLiteralExpression or SyntaxKind.FalseLiteralExpression))
                        continue;

                    condition = Negate(condition);
                    (whenTrue, whenFalse) = (whenFalse, whenTrue);
                }

                var fallback = whenFalse.IsKind(SyntaxKind.TrueLiteralExpression);

                var combined =
                    SyntaxFactory.BinaryExpression(
                        fallback ? SyntaxKind.LogicalOrExpression : SyntaxKind.LogicalAndExpression,
                        LogicalOperand(fallback ? Negate(condition) : condition),
                        LogicalOperand(whenTrue));

                statements =
                    statements.Replace(consumer, consumer.WithCondition(negated ? Negate(combined) : combined))
                    .RemoveAt(index);

                _folded.Add(name);
            }

            return rewritten.WithStatements(statements);
        }

        private int References(string name) =>
            (_references ??= body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsValueReference)
            .ToLookup(identifier => identifier.Identifier.ValueText))[name].Count();

        private static bool TryAssignedValue(StatementSyntax arm, out string name, out ExpressionSyntax value)
        {
            if (arm is BlockSyntax { Statements: [var statement] })
                arm = statement;

            name = "";
            value = null!;

            if (arm is not ExpressionStatementSyntax
                {
                    Expression: AssignmentExpressionSyntax { Left: IdentifierNameSyntax target } assignment
                } ||
                !assignment.IsKind(SyntaxKind.SimpleAssignmentExpression))
            {
                return false;
            }

            name = target.Identifier.ValueText;
            value = assignment.Right;
            return true;
        }

        private static bool IsTrivialBoolean(VariableDeclaratorSyntax variable) =>
            IsPlainBoolean(variable) &&
            (variable.Initializer is null ||
            variable.Initializer.Value.Kind() is SyntaxKind.DefaultLiteralExpression or SyntaxKind.TrueLiteralExpression or
                SyntaxKind.FalseLiteralExpression);

        private static bool IsPlainBoolean(VariableDeclaratorSyntax variable) =>
            variable.Parent is VariableDeclarationSyntax
            {
                Variables.Count: 1,
                Type: PredefinedTypeSyntax { Keyword.RawKind: (int)SyntaxKind.BoolKeyword },
                Parent: LocalDeclarationStatementSyntax { Modifiers.Count: 0, UsingKeyword.RawKind: 0 }
            };
    }

    private static BlockSyntax StructureLoops(BlockSyntax body)
    {
        var statements = body.Statements;

        for (var start = 0; start < statements.Count; start++)
        {
            if (statements[start] is not LabeledStatementSyntax header)
                continue;

            var name = header.Identifier.ValueText;
            var end = -1;

            for (var index = start; index < statements.Count; index++)
            {
                if (ActiveGotos(statements[index]).Contains(name))
                    end = index;
            }

            if (end < start)
                continue;

            var region = statements.Skip(start).Take(end - start + 1).ToArray();

            var interiors =
                region.Skip(1).OfType<LabeledStatementSyntax>()
                .Select(label => label.Identifier.ValueText).ToHashSet();

            var outside = statements.Take(start).Concat(statements.Skip(end + 1)).SelectMany(ActiveGotos).ToHashSet();

            if (outside.Overlaps(interiors) ||
                region.SelectMany(
                    statement => statement.DescendantNodes()
                    .OfType<GotoStatementSyntax>()).Any(
                    jump => jump.Expression?.ToString() == name &&
                        jump.Ancestors().Any(ancestor => ancestor is WhileStatementSyntax or ForStatementSyntax)))
            {
                continue;
            }

            var loopBody =
                SyntaxFactory.Block(
                    region.Select(
                        statement =>
                        (StatementSyntax)new ContinueRewriter(name).Visit(statement)!));

            if (!outside.Contains(name))
            {
                loopBody =
                    loopBody.WithStatements(
                        SyntaxFactory.List(
                            loopBody.Statements.SelectMany(
                                statement =>
                                statement is LabeledStatementSyntax label && label.Identifier.ValueText == name &&
                                label.Statement is BlockSyntax block
                                ?
                                block.Statements.AsEnumerable()
                                :
                                [statement])));
            }
            else
            {
                loopBody =
                    loopBody.WithStatements(loopBody.Statements.Replace(loopBody.Statements[0], header.Statement));
            }

            if (loopBody.Statements.LastOrDefault() is ContinueStatementSyntax)
                loopBody = loopBody.WithStatements(loopBody.Statements.RemoveAt(loopBody.Statements.Count - 1));

            StatementSyntax loop =
                SyntaxFactory.WhileStatement(
                    SyntaxFactory.LiteralExpression(SyntaxKind.TrueLiteralExpression),
                    loopBody);

            if (outside.Contains(name))
                loop = SyntaxFactory.LabeledStatement(header.Identifier, loop);

            statements = SyntaxFactory.List(statements.Take(start).Append(loop).Concat(statements.Skip(end + 1)));
        }

        return body.WithStatements(statements);
    }

    private static BlockSyntax HoistInvariantLoopExits(BlockSyntax body, IReadOnlyDictionary<string, string> types)
    {
        return body.WithStatements(SyntaxFactory.List(body.Statements.SelectMany(Hoist)));

        IEnumerable<StatementSyntax> Hoist(StatementSyntax statement)
        {
            if (statement is not WhileStatementSyntax { Statement: BlockSyntax loopBody } loop ||
                !loop.Condition.IsKind(SyntaxKind.TrueLiteralExpression) ||
                loopBody.Statements.FirstOrDefault() is not IfStatementSyntax { Else: null } guard ||
                TryExit(guard.Statement) is null ||
                guard.Condition is not BinaryExpressionSyntax comparison ||
                comparison.Kind() is not (
                    SyntaxKind.LessThanExpression or SyntaxKind.LessThanOrEqualExpression or
                    SyntaxKind.GreaterThanExpression or SyntaxKind.GreaterThanOrEqualExpression or
                    SyntaxKind.EqualsExpression or SyntaxKind.NotEqualsExpression) ||
                !StableOperand(comparison.Left) || !StableOperand(comparison.Right))
            {
                yield return statement;
                yield break;
            }

            yield return guard;
            yield return loop.WithStatement(loopBody.WithStatements(loopBody.Statements.RemoveAt(0)));

            bool StableOperand(ExpressionSyntax operand) =>
                IsBigIntegerConstant(operand) ||
                operand is IdentifierNameSyntax identifier &&
                types.GetValueOrDefault(identifier.Identifier.ValueText) == "BigInteger" &&
                !loopBody.DescendantNodes().OfType<IdentifierNameSyntax>().Any(
                    reference => reference.Identifier.ValueText == identifier.Identifier.ValueText && IsWrite(reference));
        }
    }

    private sealed class ContinueRewriter(string target) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? VisitGotoStatement(GotoStatementSyntax node) =>
            node.Expression?.ToString() == target ? SyntaxFactory.ContinueStatement().WithTriviaFrom(node) : node;
    }

    private static StatementSyntax? RemoveTrailingGoto(StatementSyntax statement, string destination)
    {
        if (statement is GotoStatementSyntax { Expression: IdentifierNameSyntax identifier })
            return identifier.Identifier.ValueText == destination ? null : statement;

        if (statement is BlockSyntax block && block.Statements.Count > 0)
        {
            var last = block.Statements[^1];
            var replacement = RemoveTrailingGoto(last, destination);

            return
                block.WithStatements(
                    replacement is null
                    ?
                    block.Statements.RemoveAt(block.Statements.Count - 1)
                    :
                    block.Statements.Replace(last, replacement));
        }

        if (statement is LabeledStatementSyntax label)
        {
            return
                label.WithStatement(RemoveTrailingGoto(label.Statement, destination) ?? SyntaxFactory.EmptyStatement());
        }

        if (statement is IfStatementSyntax branch)
        {
            var rewritten =
                branch.WithStatement(
                    RemoveTrailingGoto(branch.Statement, destination) ?? SyntaxFactory.EmptyStatement());

            return
                branch.Else is { } otherwise
                ?
                rewritten.WithElse(
                    otherwise.WithStatement(
                        RemoveTrailingGoto(otherwise.Statement, destination) ?? SyntaxFactory.EmptyStatement()))
                :
                rewritten;
        }

        return statement;
    }
}
