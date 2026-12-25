using System;
using System.Collections.Generic;
using System.Linq;

using static Pine.Core.Elm.Syntax.ElmSyntaxPath;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Enumerates range-free paths in prepared syntax. Only valid for preparation without
    /// operator lowering or closed-expression reduction; those transformations change node identities.
    /// Case dispatch grouping preserves branch order and is transparent to these paths.
    /// </summary>
    public static IEnumerable<(PreparedExpression Expression, ExpressionPath Path)> EnumerateExpressionPaths(
        PreparedExpression expression) =>
        WalkExpressionPaths(expression, static path => path);

    private static IEnumerable<(PreparedExpression Expression, ExpressionPath Path)> WalkExpressionPaths(
        PreparedExpression expression,
        Func<ExpressionPath, ExpressionPath> path)
    {
        yield return (expression, path(ExpressionPath.Whole));

        IEnumerable<(PreparedExpression Expression, Func<ExpressionPath, ExpressionPath> Path)> children;

        switch (expression)
        {
            case PreparedExpression.Negation negation:
                children =
                    [
                    (negation.Expression,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.Negated(child)))
                    ];

                break;

            case PreparedExpression.ListExpr list:
                children =
                    list.Elements.Select(
                        (element, index) => (element, path.Below((ExpressionPath child) => new ExpressionPath.ListElement(index, child))));

                break;

            case PreparedExpression.TupledExpression tuple:
                children =
                    tuple.Elements.Select(
                        (element, index) => (element, path.Below((ExpressionPath child) => new ExpressionPath.TupleElement(index, child))));

                break;

            case PreparedExpression.IfBlock conditional:
                children =
                    [
                    (conditional.Condition,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.IfCondition(child))),
                    (conditional.ThenBlock,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.IfThen(child))),
                    (conditional.ElseBlock,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.IfElse(child)))
                    ];

                break;

            case PreparedExpression.Application application:
                children =
                    application.Arguments
                    .Select(
                        (argument, index) =>
                        (argument,
                        path.Below((ExpressionPath child) => new ExpressionPath.ApplicationArgument(index, child))))
                    .Prepend(
                        (application.Function,
                        path.Below(static (ExpressionPath child) => new ExpressionPath.ApplicationFunction(child))));

                break;

            case PreparedExpression.OperatorApplication operation:
                children =
                    [
                    (operation.Left,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.OperatorLeft(child))),
                    (operation.Right,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.OperatorRight(child)))
                    ];

                break;

            case PreparedExpression.LambdaExpression lambda:
                children =
                    [
                    (lambda.Expression,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.LambdaBody(child)))
                    ];

                break;

            case PreparedExpression.CaseExpression cases:
                children =
                    CaseBodies(cases.Dispatch).Select(
                        (body, index) =>
                        (body,
                        path.Below(
                            (ExpressionPath child) => new ExpressionPath.CaseBranch(index, new BranchPath.BranchBody(child)))))
                    .Prepend(
                        (cases.Expression,
                        path.Below(static (ExpressionPath child) => new ExpressionPath.CaseSubject(child))));

                break;

            case PreparedExpression.LetExpression let:
                children =
                    let.Declarations.Select(
                        (declaration, index) => LetBody(
                            declaration,
                            path.Below((LetBindingPath child) => new ExpressionPath.LetBinding(index, child))))
                    .Append(
                        (let.Expression,
                        path.Below(static (ExpressionPath child) => new ExpressionPath.LetBody(child))));

                break;

            case PreparedExpression.RecordExpr record:
                children = Fields(record.Fields, update: false);
                break;

            case PreparedExpression.RecordUpdateExpression update:
                children = Fields(update.Fields, update: true);
                break;

            case PreparedExpression.RecordAccess access:
                children =
                    [
                    (access.Record,
                    path.Below(static (ExpressionPath child) => new ExpressionPath.AccessedRecord(child)))
                    ];

                break;

            case PreparedExpression.ValueLiteral:
            case PreparedExpression.Identifier:
            case PreparedExpression.PrefixOperator:
            case PreparedExpression.RecordAccessFunction:
            case PreparedExpression.GLSLExpression:
                children = [];
                break;

            default:
                throw new NotImplementedException(
                    nameof(EnumerateExpressionPaths) +
                    " does not handle expression variant: " + expression.GetType().Name);
        }

        foreach (var (child, childPath) in children)
        {
            foreach (var descendant in WalkExpressionPaths(child, childPath))
                yield return descendant;
        }

        IEnumerable<(PreparedExpression, Func<ExpressionPath, ExpressionPath>)> Fields(
            IReadOnlyList<PreparedRecordSetter> fields,
            bool update)
        {
            var occurrences = new Dictionary<string, int>(StringComparer.Ordinal);

            foreach (var field in fields)
            {
                var occurrence = occurrences.GetValueOrDefault(field.FieldName);
                occurrences[field.FieldName] = occurrence + 1;

                yield return
                    (field.Value, path.Below(
                        (ExpressionPath child) =>
                        update
                        ?
                        (ExpressionPath)new ExpressionPath.UpdatedField(
                            field.FieldName, occurrence, new SetterPath.SetterValue(child))
                        :
                        new ExpressionPath.RecordSetter(field.FieldName, occurrence, new SetterPath.SetterValue(child))));
            }
        }
    }

    private static (PreparedExpression, Func<ExpressionPath, ExpressionPath>) LetBody(
        PreparedLetDeclaration declaration, Func<LetBindingPath, ExpressionPath> path) =>
        declaration switch
        {
            PreparedLetDeclaration.LetFunction function =>
            (function.Function.Declaration.Expression,
            path.Below(
                static (ExpressionPath child) =>
                new LetBindingPath.InLetImplementation(new ImplementationPath.FunctionBody(child)))),

            PreparedLetDeclaration.LetDestructuring destructuring =>
            (destructuring.Expression,
            path.Below(static (ExpressionPath child) => new LetBindingPath.DestructuringBody(child))),

            _ =>
            throw new NotImplementedException(nameof(LetBody) + " does not handle let variant: " + declaration.GetType().Name)
        };

    private static IEnumerable<PreparedExpression> CaseBodies(PreparedCaseDispatch dispatch)
    {
        foreach (var segment in dispatch.Steps)
        {
            switch (segment)
            {
                case PreparedCaseDispatchSegment.ConstantValuePatterns constants:
                    foreach (var item in constants.Cases)
                        yield return item.Expression;

                    break;

                case PreparedCaseDispatchSegment.PatternCase pattern:
                    yield return pattern.Expression;
                    break;

                case PreparedCaseDispatchSegment.DiscardCase discard:
                    yield return discard.Expression;
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(CaseBodies) + " does not handle dispatch variant: " + segment.GetType().Name);
            }
        }
    }
}
