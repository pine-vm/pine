using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using System;
using System.Collections.Generic;

using AST = Pine.Core.Elm.Syntax.Abstract;
using Engine = Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter;

namespace Pine.Core.Elm.Syntax.Interpreter;

/// <summary>Caller-side binding and observer identity projection, without literal or dispatch preparation.</summary>
internal static class PreparedSourceRebinding
{
    public static PreparedSourceDeclaration Apply(
        PreparedSourceDeclaration template,
        Func<DeclQualifiedName, DeclQualifiedName> bindings,
        bool lazySyntax = false,
        bool referenceSlotsOnly = false,
        bool identityBindings = false)
    {
        Func<IReadOnlyList<string>, bool>? mayRewriteNamespace =
            referenceSlotsOnly ? Canonicalize.IsReferenceSlotNamespace : null;

        Func<string, bool>? mayRewriteOperator =
            referenceSlotsOnly ? Canonicalize.IsReferenceSlotFullName : null;

        AST.Pattern Pattern(AST.Pattern pattern) =>
            identityBindings
            ?
            pattern
            :
            Canonicalize.MapPattern(pattern, bindings, mayRewriteNamespace);

        AST.Signature? Signature(AST.Signature? signature) =>
            signature is null || identityBindings
            ?
            signature
            :
            Canonicalize.MapSignature(signature, bindings, mayRewriteNamespace);

        IReadOnlyList<AST.Pattern> MapPatterns(IReadOnlyList<AST.Pattern> patterns)
        {
            if (identityBindings || patterns.Count is 0)
                return patterns;

            AST.Pattern[]? copy = null;

            for (var index = 0; index < patterns.Count; index++)
            {
                var item = patterns[index];
                var next = Pattern(item);

                if (!ReferenceEquals(next, item))
                {
                    if (copy is null)
                    {
                        copy = new AST.Pattern[patterns.Count];

                        for (var prev = 0; prev < index; prev++)
                            copy[prev] = patterns[prev];
                    }

                    copy[index] = next;
                }
                else
                {
                    copy?[index] = item;
                }
            }

            return copy ?? patterns;
        }

        Engine.PreparedExpression[] MapExpressions(IReadOnlyList<Engine.PreparedExpression> expressions)
        {
            if (expressions.Count is 0)
                return [];

            var result = new Engine.PreparedExpression[expressions.Count];

            for (var index = 0; index < expressions.Count; index++)
                result[index] = Expression(expressions[index]);

            return result;
        }

        Engine.PreparedRecordSetter[] MapFields(IReadOnlyList<Engine.PreparedRecordSetter> fields)
        {
            if (fields.Count is 0)
                return [];

            var result = new Engine.PreparedRecordSetter[fields.Count];

            for (var index = 0; index < fields.Count; index++)
            {
                var field = fields[index];
                result[index] = new(field.FieldName, field.FieldNameValue, Expression(field.Value));
            }

            return result;
        }

        Engine.PreparedFunctionStruct Function(Engine.PreparedFunctionStruct function) =>
            new(
                Signature(function.Signature),
                new(
                    function.Declaration.Name,
                    MapPatterns(function.Declaration.Arguments),
                    Expression(function.Declaration.Expression)));

        Engine.PreparedLetDeclaration[] MapLets(IReadOnlyList<Engine.PreparedLetDeclaration> declarations)
        {
            if (declarations.Count is 0)
                return [];

            var result = new Engine.PreparedLetDeclaration[declarations.Count];

            for (var index = 0; index < declarations.Count; index++)
            {
                result[index] =
                    declarations[index] switch
                    {
                        Engine.PreparedLetDeclaration.LetFunction function =>
                        new Engine.PreparedLetDeclaration.LetFunction(Function(function.Function)),

                        Engine.PreparedLetDeclaration.LetDestructuring destructuring =>
                        new Engine.PreparedLetDeclaration.LetDestructuring(
                            Pattern(destructuring.Pattern),
                            Expression(destructuring.Expression)),

                        _ =>
                        throw new NotImplementedException(
                            nameof(MapLets) + " does not handle declaration: " + declarations[index].GetType().Name)
                    };
            }

            return result;
        }

        Engine.PreparedCaseDispatchSegment[] MapCaseSteps(IReadOnlyList<Engine.PreparedCaseDispatchSegment> steps)
        {
            if (steps.Count is 0)
                return [];

            var result = new Engine.PreparedCaseDispatchSegment[steps.Count];

            for (var index = 0; index < steps.Count; index++)
            {
                result[index] =
                    steps[index] switch
                    {
                        Engine.PreparedCaseDispatchSegment.ConstantValuePatterns constants =>
                        MapConstantCases(constants),

                        Engine.PreparedCaseDispatchSegment.PatternCase pattern =>
                        new Engine.PreparedCaseDispatchSegment.PatternCase(
                            Pattern(pattern.Pattern),
                            Expression(pattern.Expression)),

                        Engine.PreparedCaseDispatchSegment.DiscardCase discard =>
                        new Engine.PreparedCaseDispatchSegment.DiscardCase(Expression(discard.Expression)),

                        _ =>
                        throw new NotImplementedException(
                            nameof(MapCaseSteps) + " does not handle dispatch: " + steps[index].GetType().Name)
                    };
            }

            return result;
        }

        Engine.PreparedCaseDispatchSegment.ConstantValuePatterns MapConstantCases(
            Engine.PreparedCaseDispatchSegment.ConstantValuePatterns constants)
        {
            var items = constants.Cases;
            var result = new Engine.PreparedConstantCase[items.Count];

            for (var index = 0; index < items.Count; index++)
            {
                var item = items[index];
                result[index] = new(Pattern(item.Pattern), item.Value, Expression(item.Expression));
            }

            return new(result);
        }

        Engine.PreparedExpression Expression(Engine.PreparedExpression expression) =>
            expression switch
            {
                Engine.PreparedExpression.ValueLiteral literal =>
                new Engine.PreparedExpression.ValueLiteral(literal.Value),

                Engine.PreparedExpression.Negation negation =>
                new Engine.PreparedExpression.Negation(Expression(negation.Expression)),

                Engine.PreparedExpression.ListExpr list =>
                new Engine.PreparedExpression.ListExpr(MapExpressions(list.Elements)),

                Engine.PreparedExpression.Identifier identifier =>
                new Engine.PreparedExpression.Identifier(
                    identityBindings ||
                    (referenceSlotsOnly && !Canonicalize.IsReferenceSlotNamespace(identifier.QualifiedName.Namespaces))
                    ?
                    identifier.QualifiedName
                    :
                    bindings(identifier.QualifiedName)),

                Engine.PreparedExpression.IfBlock conditional =>
                new Engine.PreparedExpression.IfBlock(
                    Expression(conditional.Condition),
                    Expression(conditional.ThenBlock),
                    Expression(conditional.ElseBlock)),

                Engine.PreparedExpression.PrefixOperator prefix =>
                new Engine.PreparedExpression.PrefixOperator(prefix.Operator),

                Engine.PreparedExpression.Application application =>
                new Engine.PreparedExpression.Application(
                    Expression(application.Function),
                    MapExpressions(application.Arguments)),

                Engine.PreparedExpression.OperatorApplication operation =>
                new Engine.PreparedExpression.OperatorApplication(
                    !identityBindings &&
                    (referenceSlotsOnly
                    ?
                    Canonicalize.IsReferenceSlotFullName(operation.Operator)
                    :
                    operation.Operator.Contains('.'))
                    ?
                    bindings(DeclQualifiedName.FromString(operation.Operator)).FullName
                    :
                    operation.Operator,
                    operation.Direction,
                    Expression(operation.Left),
                    Expression(operation.Right)),

                Engine.PreparedExpression.TupledExpression tuple =>
                new Engine.PreparedExpression.TupledExpression(MapExpressions(tuple.Elements)),

                Engine.PreparedExpression.LambdaExpression lambda =>
                new Engine.PreparedExpression.LambdaExpression(
                    MapPatterns(lambda.Arguments),
                    Expression(lambda.Expression)),

                Engine.PreparedExpression.CaseExpression cases =>
                new Engine.PreparedExpression.CaseExpression(
                    Expression(cases.Expression),
                    new(MapCaseSteps(cases.Dispatch.Steps))),

                Engine.PreparedExpression.LetExpression let =>
                new Engine.PreparedExpression.LetExpression(
                    MapLets(let.Declarations),
                    Expression(let.Expression)),

                Engine.PreparedExpression.RecordExpr record =>
                new Engine.PreparedExpression.RecordExpr(MapFields(record.Fields)),

                Engine.PreparedExpression.RecordAccess access =>
                new Engine.PreparedExpression.RecordAccess(
                    Expression(access.Record),
                    access.FieldName,
                    access.FieldNameValue),

                Engine.PreparedExpression.RecordAccessFunction accessFunction =>
                new Engine.PreparedExpression.RecordAccessFunction(
                    accessFunction.FieldName,
                    accessFunction.FieldNameValue),

                Engine.PreparedExpression.RecordUpdateExpression update =>
                new Engine.PreparedExpression.RecordUpdateExpression(
                    update.RecordName,
                    MapFields(update.Fields)),

                Engine.PreparedExpression.GLSLExpression glsl =>
                glsl with { },

                _ =>
                throw new NotImplementedException(
                    nameof(Expression) + " does not handle prepared expression: " + expression.GetType().Name)
            };

        if (lazySyntax && template.Prepared is Engine.PreparedDeclaration.FunctionDeclaration functionDecl)
        {
            var reboundPrepared = new Engine.PreparedDeclaration.FunctionDeclaration(Function(functionDecl.Function));

            return
                new(
                    identityBindings
                    ?
                    () => template.Syntax
                    :
                    () => Canonicalize.MapNames(
                        template.Syntax,
                        (name, _) => bindings(name),
                        mayRewriteNamespace,
                        mayRewriteOperator),
                    reboundPrepared);
        }

        var syntax =
            identityBindings
            ?
            template.Syntax
            :
            Canonicalize.MapNames(
                template.Syntax,
                (name, _) => bindings(name),
                mayRewriteNamespace,
                mayRewriteOperator);

        Engine.PreparedDeclaration prepared =
            template.Prepared switch
            {
                Engine.PreparedDeclaration.FunctionDeclaration function =>
                new Engine.PreparedDeclaration.FunctionDeclaration(Function(function.Function)),

                Engine.PreparedDeclaration.ChoiceTypeDeclaration =>
                new Engine.PreparedDeclaration.ChoiceTypeDeclaration(
                    ((AST.Declaration.ChoiceTypeDeclaration)syntax).TypeDeclaration),

                Engine.PreparedDeclaration.AliasDeclaration =>
                new Engine.PreparedDeclaration.AliasDeclaration(((AST.Declaration.AliasDeclaration)syntax).TypeAlias),

                Engine.PreparedDeclaration.PortDeclaration =>
                new Engine.PreparedDeclaration.PortDeclaration(((AST.Declaration.PortDeclaration)syntax).Signature),

                Engine.PreparedDeclaration.InfixDeclaration =>
                new Engine.PreparedDeclaration.InfixDeclaration(((AST.Declaration.InfixDeclaration)syntax).Infix),

                _ =>
                throw new NotImplementedException(
                    nameof(Apply) + " does not handle prepared declaration: " + template.Prepared.GetType().Name)
            };

        return new(syntax, prepared);
    }
}
