using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.DotNet;

internal static partial class PineCSharpSourceSimplification
{
    private static BlockSyntax SimplifyLocals(
        BlockSyntax body,
        SeparatedSyntaxList<ParameterSyntax> parameters,
        IReadOnlySet<string> retained,
        IReadOnlySet<string>? literalReferences)
    {
        var variables = body.DescendantNodes().OfType<VariableDeclaratorSyntax>().ToLookup(v => v.Identifier.ValueText);

        var bindings =
            variables.Select(group => group.Key).Concat(parameters.Select(p => p.Identifier.ValueText))
            .ToHashSet(StringComparer.Ordinal);

        var pinned =
            body.DescendantNodes().OfType<SingleVariableDesignationSyntax>().Select(v => v.Identifier.ValueText)
            .ToHashSet(StringComparer.Ordinal);

        var references =
            body.DescendantNodes().OfType<IdentifierNameSyntax>().Where(IsValueReference)
            .ToLookup(identifier => identifier.Identifier.ValueText);

        var updates = new Dictionary<StatementSyntax, StatementSyntax?>();
        var insertions = new Dictionary<StatementSyntax, List<LocalDeclarationStatementSyntax>>();

        foreach (var statement in body.DescendantNodes().OfType<ExpressionStatementSyntax>())
        {
            if (SimpleAssignment(statement) is { Left: IdentifierNameSyntax { Identifier.ValueText: "_" } } discard &&
                !bindings.Contains("_") && !pinned.Contains("_") && CanDiscard(discard.Right))
            {
                updates.Add(statement, null);
            }
        }

        LocalFlow? flow = null;

        foreach (var group in variables)
        {
            var name = group.Key;
            var variable = group.First();

            if (group.Count() != 1 || retained.Contains(name) || pinned.Contains(name) ||
                variable.Parent is
                not VariableDeclarationSyntax
                {
                    Variables.Count: 1,
                    Parent: LocalDeclarationStatementSyntax
                    {
                        Modifiers.Count: 0, UsingKeyword.RawKind: 0, Parent: BlockSyntax originalScope
                    } declaration
                } definition ||
                definition.Type is RefTypeSyntax ||
                definition.Type.IsVar ||
                references[name].Any(
                    reference => reference.Ancestors().TakeWhile(node => node != body).Any(
                        node => node is
                        AnonymousFunctionExpressionSyntax or LocalFunctionStatementSyntax or
                        RefExpressionSyntax or
                        InvocationExpressionSyntax { Expression: IdentifierNameSyntax { Identifier.ValueText: "nameof" } }
                        )))
            {
                continue;
            }

            flow ??= new LocalFlow(body);

            if (!flow.Complete)
                break;

            bool Remains(IdentifierNameSyntax reference) =>
                flow.PointOf(reference)?.Syntax is not ExpressionStatementSyntax statement ||
                !updates.TryGetValue(statement, out var replacement) || replacement is not null;

            var uses = references[name].Where(Remains).ToArray();

            var live = flow.Liveness(name, uses);
            var initializer = variable.Initializer;

            if (initializer is not null && CanDiscard(initializer.Value) && !live.After(flow[declaration]))
                initializer = null;

            foreach (var use in uses)
            {
                if (use.Parent is not AssignmentExpressionSyntax assignment || assignment.Left != use ||
                    assignment.Parent is not ExpressionStatementSyntax write || SimpleAssignment(write) != assignment)
                {
                    continue;
                }

                if (!live.After(flow[write]) && CanDiscard(assignment.Right))
                    updates.TryAdd(write, null);
            }

            uses = [.. uses.Where(Remains)];

            if (uses.Length == 0 && initializer is null)
            {
                updates.Add(declaration, null);
                continue;
            }

            var updated =
                declaration.WithDeclaration(
                    definition.WithVariables(
                        SyntaxFactory.SingletonSeparatedList(
                            initializer is null
                            ?
                            variable.WithInitializer(null).WithTrailingTrivia(variable.GetTrailingTrivia())
                            :
                            variable)));

            if (uses.Length > 0 && (initializer is null || IsStableConstant(initializer.Value)))
            {
                var scope = uses[0].Ancestors().OfType<BlockSyntax>().First();

                foreach (var use in uses.Skip(1))
                {
                    var ancestors = use.Ancestors().OfType<BlockSyntax>().ToHashSet();
                    scope = scope.AncestorsAndSelf().OfType<BlockSyntax>().First(ancestors.Contains);
                }

                // A jump can bypass the new declaration, and a loop can carry the old value into the new scope.
                if (scope != originalScope &&
                    (initializer is not null && scope.DescendantNodes().OfType<LabeledStatementSyntax>().Any() ||
                    live.Before(flow[scope]) && uses.Any(IsWrite)))
                {
                    scope = originalScope;
                }

                var firstUse = uses[0];
                var firstStatement = firstUse.Ancestors().OfType<StatementSyntax>().First(s => s.Parent == scope);

                if (initializer is null && firstStatement is ExpressionStatementSyntax write &&
                    SimpleAssignment(write) is { } assignment && assignment.Left == firstUse &&
                    !uses.Any(use => assignment.Right.Span.Contains(use.Span)))
                {
                    updates.Add(declaration, null);

                    updates[write] =
                        updated.WithDeclaration(
                            definition.WithVariables(
                                SyntaxFactory.SingletonSeparatedList(
                                    variable.WithInitializer(SyntaxFactory.EqualsValueClause(assignment.Right)))));

                    continue;
                }

                if (scope != originalScope)
                {
                    updates.Add(declaration, null);

                    if (!insertions.TryGetValue(firstStatement, out var before))
                        insertions.Add(firstStatement, before = []);

                    before.Add(updated);
                    continue;
                }
            }

            if (initializer != variable.Initializer)
                updates.Add(declaration, updated);
        }

        return updates.Count == 0 ? body : (BlockSyntax)new LocalRewriter(updates, insertions).Visit(body)!;

        bool IsStableConstant(ExpressionSyntax expression) =>
            expression switch
            {
                LiteralExpressionSyntax or DefaultExpressionSyntax => true,
                ParenthesizedExpressionSyntax parenthesized => IsStableConstant(parenthesized.Expression),

                PrefixUnaryExpressionSyntax unary =>
                unary.IsKind(SyntaxKind.UnaryMinusExpression) &&
                unary.Operand.IsKind(SyntaxKind.NumericLiteralExpression),

                CastExpressionSyntax cast =>
                cast.Type is IdentifierNameSyntax { Identifier.ValueText: "BigInteger" } &&
                IsStableConstant(cast.Expression),

                MemberAccessExpressionSyntax member =>
                IsBigIntegerConstant(member) ||
                member.Expression is IdentifierNameSyntax { Identifier.ValueText: "PineValueInProcess" } &&
                member.Name.Identifier.ValueText is "EmptyList" or "KernelTrueValue" or "KernelFalseValue" ||
                literalReferences?.Contains(member.ToString()) == true,

                _ =>
                false
            };

        bool CanDiscard(ExpressionSyntax expression) =>
            IsStableConstant(expression) ||
            expression is IdentifierNameSyntax identifier && bindings.Contains(identifier.Identifier.ValueText) ||
            expression is ParenthesizedExpressionSyntax parentheses && CanDiscard(parentheses.Expression);
    }

    private static AssignmentExpressionSyntax? SimpleAssignment(StatementSyntax statement) =>
        statement is ExpressionStatementSyntax { Expression: AssignmentExpressionSyntax assignment } &&
        assignment.IsKind(SyntaxKind.SimpleAssignmentExpression)
        ?
        assignment
        :
        null;

    private sealed class LocalRewriter(
        IReadOnlyDictionary<StatementSyntax, StatementSyntax?> updates,
        IReadOnlyDictionary<StatementSyntax, List<LocalDeclarationStatementSyntax>> insertions) : CSharpSyntaxRewriter
    {
        public override SyntaxNode? Visit(SyntaxNode? node)
        {
            if (node is StatementSyntax statement && updates.TryGetValue(statement, out var update))
                return update;

            return base.Visit(node);
        }

        public override SyntaxNode? VisitBlock(BlockSyntax node) =>
            node.WithStatements(
                SyntaxFactory.List(
                    node.Statements.SelectMany(
                        statement =>
                        (insertions.TryGetValue(statement, out var before) ? before.Cast<StatementSyntax>() : [])
                        .Concat(Visit(statement) is StatementSyntax updated ? [updated] : []))));

        public override SyntaxNode? VisitLabeledStatement(LabeledStatementSyntax node) =>
            node.WithStatement((StatementSyntax?)Visit(node.Statement) ?? SyntaxFactory.EmptyStatement());

        public override SyntaxNode? VisitIfStatement(IfStatementSyntax node) =>
            node.WithStatement((StatementSyntax?)Visit(node.Statement) ?? SyntaxFactory.Block())
            .WithElse(
                node.Else is { } otherwise
                ?
                otherwise.WithStatement((StatementSyntax?)Visit(otherwise.Statement) ?? SyntaxFactory.Block())
                :
                null);

        public override SyntaxNode? VisitWhileStatement(WhileStatementSyntax node) =>
            node.WithStatement((StatementSyntax?)Visit(node.Statement) ?? SyntaxFactory.Block());
    }

    // Flow points separate a control statement's condition from its arms and make lexical block
    // entries explicit. Backward propagation stops only at a definite write, not a potential write.
    private sealed class LocalFlow
    {
        public sealed class Point(SyntaxNode syntax)
        {
            public SyntaxNode Syntax { get; } = syntax;

            public List<Point> Next { get; } = [];

            public List<Point> Previous { get; } = [];
        }

        public sealed record LiveValues(HashSet<Point> Points)
        {
            public bool Before(Point point) => Points.Contains(point);

            public bool After(Point point) => point.Next.Any(Before);
        }

        private readonly Dictionary<SyntaxNode, Point> _points = [];

        private readonly Dictionary<string, Point> _labels = new(StringComparer.Ordinal);

        private readonly List<(Point Source, string Target)> _jumps = [];

        public bool Complete { get; private set; } = true;

        public Point this[SyntaxNode node] => _points[node];

        public LocalFlow(BlockSyntax body)
        {
            Build(body, next: null, breakTo: null, continueTo: null, cases: []);

            foreach (var (source, target) in _jumps)
            {
                if (_labels.TryGetValue(target, out var label))
                    Connect(source, label);

                else
                    Complete = false;
            }
        }

        public Point? PointOf(SyntaxNode reference) =>
            reference.AncestorsAndSelf().Select(node => _points.GetValueOrDefault(node)).FirstOrDefault(
                point => point is not null);

        public LiveValues Liveness(string name, IEnumerable<IdentifierNameSyntax> references)
        {
            var live = new HashSet<Point>();
            var pending = new Stack<Point>();

            foreach (var reference in references)
            {
                if (PointOf(reference) is { } point &&
                    !(point.Syntax is ExpressionStatementSyntax statement &&
                    SimpleAssignment(statement)?.Left == reference))
                {
                    pending.Push(point);
                }
            }

            while (pending.TryPop(out var point))
            {
                if (!live.Add(point))
                    continue;

                foreach (var ancestor in point.Previous)
                {
                    if (!(ancestor.Syntax is LocalDeclarationStatementSyntax declaration &&
                        declaration.Declaration.Variables.Any(v => v.Identifier.ValueText == name)) &&
                        !(ancestor.Syntax is ExpressionStatementSyntax statement &&
                        SimpleAssignment(statement)?.Left is IdentifierNameSyntax target &&
                        target.Identifier.ValueText == name))
                    {
                        pending.Push(ancestor);
                    }
                }
            }

            return new(live);
        }

        private Point Add(SyntaxNode node)
        {
            var point = new Point(node);
            _points.Add(node, point);
            return point;
        }

        private static void Connect(Point point, Point? next)
        {
            if (next is null)
                return;

            point.Next.Add(next);
            next.Previous.Add(point);
        }

        private Point Build(
            StatementSyntax statement, Point? next, Point? breakTo, Point? continueTo, IReadOnlyList<Point> cases)
        {
            Point Sequence(
                SyntaxList<StatementSyntax> statements,
                Point? end,
                Point? onBreak,
                IReadOnlyList<Point> entries)
            {
                for (var index = statements.Count - 1; index >= 0; index--)
                    end = Build(statements[index], end, onBreak, continueTo, entries);

                return end ?? Add(SyntaxFactory.EmptyStatement());
            }

            switch (statement)
            {
                case BlockSyntax block:
                    var entry = Add(block);
                    Connect(entry, Sequence(block.Statements, next, breakTo, cases));
                    return entry;

                case LabeledStatementSyntax label:
                    var labeled = Add(label);
                    _labels.Add(label.Identifier.ValueText, labeled);
                    Connect(labeled, Build(label.Statement, next, breakTo, continueTo, cases));
                    return labeled;

                case IfStatementSyntax branch:
                    var condition = Add(branch.Condition);
                    Connect(condition, Build(branch.Statement, next, breakTo, continueTo, cases));

                    Connect(
                        condition,
                        branch.Else is { } alternative
                        ?
                        Build(alternative.Statement, next, breakTo, continueTo, cases)
                        :
                        next);

                    return condition;

                case WhileStatementSyntax loop:
                    var test = Add(loop.Condition);
                    Connect(test, Build(loop.Statement, test, next, test, cases));

                    if (!loop.Condition.IsKind(SyntaxKind.TrueLiteralExpression))
                        Connect(test, next);

                    return test;

                case SwitchStatementSyntax choice:
                    var selector = Add(choice.Expression);
                    var entries = choice.Sections.Select(Add).ToArray();

                    for (var index = 0; index < entries.Length; index++)
                    {
                        var section = choice.Sections[index];
                        Connect(selector, entries[index]);
                        Connect(entries[index], Sequence(section.Statements, next, next, entries));
                    }

                    if (!choice.Sections.SelectMany(section => section.Labels).Any(
                        label => label is DefaultSwitchLabelSyntax))
                    {
                        Connect(selector, next);
                    }

                    return selector;

                case GotoStatementSyntax jump:
                    var source = Add(jump);

                    if (jump.IsKind(SyntaxKind.GotoStatement) && jump.Expression is IdentifierNameSyntax target)
                        _jumps.Add((source, target.Identifier.ValueText));

                    else
                    {
                        foreach (var destination in cases)
                            Connect(source, destination);
                    }

                    return source;

                case BreakStatementSyntax:
                    var stop = Add(statement);
                    Connect(stop, breakTo);
                    return stop;

                case ContinueStatementSyntax:
                    var repeat = Add(statement);
                    Connect(repeat, continueTo);
                    return repeat;

                case ReturnStatementSyntax or ThrowStatementSyntax:
                    return Add(statement);

                case LocalDeclarationStatementSyntax or ExpressionStatementSyntax or EmptyStatementSyntax:
                    var point = Add(statement);
                    Connect(point, next);
                    return point;

                default:

                    // This pass only models the emitter's statement subset.
                    Complete = false;
                    return Add(statement);
            }
        }
    }
}
