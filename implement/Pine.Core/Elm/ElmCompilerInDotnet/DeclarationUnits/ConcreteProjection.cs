using Pine.Core.Elm.Syntax.Concrete;
using System;
using System.Collections.Generic;
using System.Linq;

using Abstract = Pine.Core.Elm.Syntax.Abstract;
using Range = Pine.Core.Elm.Syntax.Concrete.Range;

using static Pine.Core.Elm.Syntax.ElmSyntaxPath;

namespace Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;

/// <summary>Reifies a reusable result using only the current caller's syntax and resolution path.</summary>
public static class ConcreteProjection
{
    /// <summary>This presentation function is intentionally not memoized with semantic artifacts.</summary>
    public static Node<Declaration> Reify(
        Abstract.Declaration syntax,
        CanonicalDeclaration transformation,
        Node<Declaration> source,
        bool preservePrefixOperators = false)
    {
        var projection =
            new Projection(
                source,
                transformation.Projections.ToDictionary(item => item.Output, item => item.Input),
                preservePrefixOperators);

        return
            projection.RewriteDeclaration(new(source.Range, Abstract.ConvertToConcrete.ToDeclaration(syntax)));
    }

    private sealed class Projection(
        Node<Declaration> source,
        Dictionary<DeclarationPath, DeclarationPath> paths,
        bool preservePrefixOperators)
    {
        private Range Range(DeclarationPath output)
        {
            var input = paths.GetValueOrDefault(output, output);

            return
                SourceLookup.RangeAtPath(source, input) ??
                throw new InvalidOperationException("Canonical syntax projection has no source node at " + input);
        }

        private Range NameRange(DeclarationPath output)
        {
            var input = paths.GetValueOrDefault(output, output);

            return
                SourceLookup.NameRangeAtNodePath(source, input) ??
                throw new InvalidOperationException("Canonical syntax projection has no source name at " + input);
        }

        private Node<T> Node<T>(T value, DeclarationPath path) => new(Range(path), value);

        private Node<string> Name(Node<string> name, DeclarationPath path) => new(NameRange(path), name.Value);

        private object? OriginalNode(DeclarationPath path, bool unwrapParentheses = true) =>
            SourceLookup.NodeAtPath(source, paths.GetValueOrDefault(path, path), unwrapParentheses);

        private T? Original<T>(DeclarationPath path) where T : class
        {
            var original = OriginalNode(path);

            return
                original switch
                {
                    Node<Declaration> node => node.Value as T,
                    Node<Expression> node => node.Value as T,
                    Node<Pattern> node => node.Value as T,
                    Node<TypeAnnotation> node => node.Value as T,
                    Node<Signature> node => node.Value as T,
                    Node<FunctionImplementation> node => node.Value as T,
                    Node<ValueConstructor> node => node.Value as T,
                    Node<RecordField> node => node.Value as T,

                    _ =>
                    original as T
                };
        }

        public Node<Declaration> RewriteDeclaration(Node<Declaration> node)
        {
            var path = DeclarationPath.Whole;

            var value =
                node.Value switch
                {
                    Declaration.FunctionDeclaration function =>
                    (Declaration)new Declaration.FunctionDeclaration(
                        Function(
                            function.Function,
                            static child => new DeclarationPath.InFunction(new FunctionPath.InSignature(child)),
                            static child => new DeclarationPath.InFunction(new FunctionPath.InImplementation(child)),
                            topLevel: true)),

                    Declaration.AliasDeclaration alias =>
                    new Declaration.AliasDeclaration(
                        (Original<Declaration.AliasDeclaration>(path)?.TypeAlias ?? alias.TypeAlias) with
                        {
                            Name = Name(alias.TypeAlias.Name, path),
                            TypeAnnotation =
                            Type(
                                alias.TypeAlias.TypeAnnotation,
                                static child => new DeclarationPath.InAliasAnnotation(child)),
                            Documentation =
                            source.Value is Declaration.AliasDeclaration original
                            ?
                            original.TypeAlias.Documentation
                            :
                            null
                        }),

                    Declaration.ChoiceTypeDeclaration choice =>
                    new Declaration.ChoiceTypeDeclaration(
                        (Original<Declaration.ChoiceTypeDeclaration>(path)?.TypeDeclaration ?? choice.TypeDeclaration) with
                        {
                            Name = Name(choice.TypeDeclaration.Name, path),
                            Constructors =
                            Map(
                                choice.TypeDeclaration.Constructors,
                                (constructor, index) =>
                                {
                                    DeclarationPath Constructor(ConstructorPath child) =>
                                        new DeclarationPath.InChoiceConstructor(index, child);

                                    var whole = Constructor(ConstructorPath.Whole);

                                    return
                                        Node(
                                            (Original<ValueConstructor>(whole) ?? constructor.Value) with
                                            {
                                                Name = Name(constructor.Value.Name, whole),
                                                Arguments =
                                                [
                                                .. constructor.Value.Arguments.Select(
                                                    (argument, argumentIndex) =>
                                                    Type(
                                                        argument,
                                                        child =>
                                                        Constructor(
                                                            new ConstructorPath.ConstructorArgument(
                                                                argumentIndex,
                                                                child))))
                                                ]
                                            },
                                            whole);
                                },
                                Original<Declaration.ChoiceTypeDeclaration>(path)?.TypeDeclaration.Constructors),
                            Documentation =
                            source.Value is Declaration.ChoiceTypeDeclaration original
                            ?
                            original.TypeDeclaration.Documentation
                            :
                            null
                        }),

                    Declaration.PortDeclaration port =>
                    new Declaration.PortDeclaration(
                        Original<Declaration.PortDeclaration>(path)?.PortTokenLocation ?? port.PortTokenLocation,
                        Signature(port.Signature, static child => new DeclarationPath.InPortSignature(child))),

                    Declaration.InfixDeclaration infix =>
                    new Declaration.InfixDeclaration(
                        (Original<Declaration.InfixDeclaration>(path)?.Infix ?? infix.Infix) with
                        {
                            FunctionName =
                            Name(
                                preservePrefixOperators
                                ?
                                Original<Declaration.InfixDeclaration>(path)?.Infix.FunctionName ??
                                infix.Infix.FunctionName
                                :
                                infix.Infix.FunctionName,
                                path)
                        }),

                    _ =>
                    throw new NotImplementedException(
                        nameof(Declaration) + " does not handle declaration: " + node.Value.GetType().Name)
                };

            return Node(value, path);
        }

        private Signature Signature(Signature signature, Func<SignaturePath, DeclarationPath> at)
        {
            var path = at(SignaturePath.Whole);

            return
                (Original<Signature>(path) ?? signature) with
                {
                    Name = Name(signature.Name, path),
                    TypeAnnotation =
                    Type(
                        signature.TypeAnnotation,
                        child => at(new SignaturePath.SignatureAnnotation(child)))
                };
        }

        private FunctionStruct Function(
            FunctionStruct function,
            Func<SignaturePath, DeclarationPath> signatureAt,
            Func<ImplementationPath, DeclarationPath> implementationAt,
            bool topLevel = false)
        {
            var implementation = implementationAt(ImplementationPath.Whole);

            return
                function with
                {
                    Documentation =
                    topLevel && source.Value is Declaration.FunctionDeclaration original
                    ?
                    original.Function.Documentation
                    :
                    null,
                    Signature =
                    function.Signature is null
                    ?
                    null
                    :
                    Node(
                        Signature(function.Signature.Value, signatureAt),
                        signatureAt(SignaturePath.Whole)),
                    Declaration =
                    Node(
                        (Original<FunctionImplementation>(implementation) ?? function.Declaration.Value) with
                        {
                            Name = Name(function.Declaration.Value.Name, implementation),
                            Arguments =
                            [
                            .. function.Declaration.Value.Arguments.Select(
                                (pattern, index) =>
                                RewritePattern(
                                    pattern,
                                    child => implementationAt(new ImplementationPath.Parameter(index, child))))
                            ],
                            Expression =
                            RewriteExpression(
                                function.Declaration.Value.Expression,
                                child => implementationAt(new ImplementationPath.FunctionBody(child)))
                        },
                        implementation)
                };
        }

        private Node<TypeAnnotation> Type(Node<TypeAnnotation> node, Func<TypePath, DeclarationPath> at)
        {
            var path = at(TypePath.Whole);

            var value =
                node.Value switch
                {
                    TypeAnnotation.Typed typed =>
                    new TypeAnnotation.Typed(
                        new(NameRange(path), typed.TypeName.Value),
                        [
                            .. typed.TypeArguments
                            .Select(
                                (argument, index) => Type(argument, child => at(new TypePath.TypeArgument(index, child))))
                        ]),

                    TypeAnnotation.Tupled tuple =>
                    new TypeAnnotation.Tupled(
                        Map(
                            tuple.TypeAnnotations,
                            (child, index) => Type(child, item => at(new TypePath.TupleTypeElement(index, item))),
                            Original<TypeAnnotation.Tupled>(path)?.TypeAnnotations)),

                    TypeAnnotation.FunctionTypeAnnotation function =>
                    (Original<TypeAnnotation.FunctionTypeAnnotation>(path) ?? function) with
                    {
                        ArgumentType = Type(function.ArgumentType, child => at(new TypePath.ArrowInput(child))),
                        ReturnType = Type(function.ReturnType, child => at(new TypePath.ArrowOutput(child)))
                    },

                    TypeAnnotation.Record record =>
                    new TypeAnnotation.Record(RecordType(record.RecordDefinition, path, at, extensible: false)),

                    TypeAnnotation.GenericRecord record =>
                    (Original<TypeAnnotation.GenericRecord>(path) ?? record) with
                    {
                        RecordDefinition =
                        new(
                            Range(path),
                            RecordType(record.RecordDefinition.Value, path, at, extensible: true))
                    },

                    TypeAnnotation.GenericType => node.Value,
                    TypeAnnotation.Unit => node.Value,

                    _ =>
                    throw new NotImplementedException(nameof(Type) + " does not handle type: " + node.Value.GetType().Name)
                };

            return Node(value, path);
        }

        private RecordDefinition RecordType(
            RecordDefinition record,
            DeclarationPath path,
            Func<TypePath, DeclarationPath> at,
            bool extensible)
        {
            var original =
                Original<TypeAnnotation.Record>(path)?.RecordDefinition ??
                Original<TypeAnnotation.GenericRecord>(path)?.RecordDefinition.Value ?? record;

            var values =
                record.Fields.GroupBy(field => field.Value.FieldName.Value)
                .ToDictionary(group => group.Key, group => new Queue<Node<RecordField>>(group));

            var occurrences = new Dictionary<string, int>();

            return
                new(
                    original.Fields.Map(
                        originalField =>
                        {
                            var field = values[originalField.Value.FieldName.Value].Dequeue();
                            var name = field.Value.FieldName.Value;
                            var occurrence = occurrences.GetValueOrDefault(name);
                            occurrences[name] = occurrence + 1;

                            DeclarationPath Field(FieldPath child) =>
                                at(
                                    extensible
                                    ?
                                    new TypePath.ExtensibleRecordField(name, occurrence, child)
                                    :
                                    new TypePath.RecordField(name, occurrence, child));

                            var whole = Field(FieldPath.Whole);

                            return
                                Node(
                                    originalField.Value with
                                    {
                                        FieldName = Name(field.Value.FieldName, whole),
                                        FieldType =
                                        Type(field.Value.FieldType, child => Field(new FieldPath.FieldType(child)))
                                    },
                                    whole);
                        }));
        }

        private Node<Pattern> RewritePattern(Node<Pattern> node, Func<PatternPath, DeclarationPath> at)
        {
            var path = at(PatternPath.Whole);

            var value =
                node.Value switch
                {
                    Pattern.NamedPattern named =>
                    new Pattern.NamedPattern(
                        named.Name,
                        [
                            .. named.Arguments
                            .Select(
                                (argument, index) => RewritePattern(argument, child => at(new PatternPath.PatternArgument(index, child))))
                        ]),

                    Pattern.TuplePattern tuple =>
                    new Pattern.TuplePattern(
                        Map(
                            tuple.Elements,
                            (child, index) => RewritePattern(child, item => at(new PatternPath.TuplePatternElement(index, item))),
                            Original<Pattern.TuplePattern>(path)?.Elements)),

                    Pattern.ListPattern list =>
                    new Pattern.ListPattern(
                        Map(
                            list.Elements,
                            (child, index) => RewritePattern(child, item => at(new PatternPath.ListPatternElement(index, item))),
                            Original<Pattern.ListPattern>(path)?.Elements)),

                    Pattern.UnConsPattern cons =>
                    (Original<Pattern.UnConsPattern>(path) ?? cons) with
                    {
                        Head = RewritePattern(cons.Head, child => at(new PatternPath.ConsHead(child))),
                        Tail = RewritePattern(cons.Tail, child => at(new PatternPath.ConsTail(child)))
                    },

                    Pattern.AsPattern alias =>
                    (Original<Pattern.AsPattern>(path) ?? alias) with
                    {
                        Pattern = RewritePattern(alias.Pattern, child => at(new PatternPath.AliasedPattern(child))),
                        Name = Name(alias.Name, path)
                    },

                    Pattern.ParenthesizedPattern parentheses => RewritePattern(parentheses.Pattern, at).Value,
                    Pattern.AllPattern => node.Value,
                    Pattern.VarPattern => node.Value,
                    Pattern.UnitPattern => node.Value,
                    Pattern.CharPattern => node.Value,
                    Pattern.StringPattern => node.Value,
                    Pattern.IntPattern => node.Value,
                    Pattern.HexPattern => Original<Pattern.HexPattern>(path) ?? node.Value,
                    Pattern.FloatPattern => node.Value,
                    Pattern.RecordPattern => Original<Pattern.RecordPattern>(path) ?? node.Value,

                    _ =>
                    throw new NotImplementedException(
                        nameof(Pattern) + " does not handle pattern: " + node.Value.GetType().Name)
                };

            return Node(value, path);
        }

        private SeparatedSyntaxList<RecordExprField> Fields(
            SeparatedSyntaxList<RecordExprField> fields,
            DeclarationPath path,
            Func<ExpressionPath, DeclarationPath> at,
            bool update)
        {
            var original =
                Original<Expression.RecordExpr>(path)?.Fields ??
                Original<Expression.RecordUpdateExpression>(path)?.Fields ?? fields;

            var values =
                fields.GroupBy(field => field.FieldName.Value)
                .ToDictionary(group => group.Key, group => new Queue<RecordExprField>(group));

            var occurrences = new Dictionary<string, int>();

            return
                original.Map(
                    originalField =>
                    {
                        var field = values[originalField.FieldName.Value].Dequeue();
                        var name = field.FieldName.Value;
                        var occurrence = occurrences.GetValueOrDefault(name);
                        occurrences[name] = occurrence + 1;

                        DeclarationPath Setter(SetterPath child) =>
                            at(
                                update
                                ?
                                new ExpressionPath.UpdatedField(name, occurrence, child)
                                :
                                new ExpressionPath.RecordSetter(name, occurrence, child));

                        return
                            originalField with
                            {
                                FieldName = Name(field.FieldName, Setter(SetterPath.Whole)),
                                ValueExpr =
                                RewriteExpression(field.ValueExpr, child => Setter(new SetterPath.SetterValue(child)))
                            };
                    });
        }

        private Node<Expression> RewriteExpression(Node<Expression> node, Func<ExpressionPath, DeclarationPath> at)
        {
            if (node.Value is Expression.Parenthesized parentheses)
            {
                return RewriteExpression(parentheses.Expression, at);
            }

            var path = at(ExpressionPath.Whole);

            Node<Expression> Child(Node<Expression> child, Func<ExpressionPath, ExpressionPath> edge) =>
                RewriteExpression(child, at.Below(edge));

            var value =
                node.Value switch
                {
                    Expression.Application application =>
                    new Expression.Application(
                        Child(application.Function, static child => new ExpressionPath.ApplicationFunction(child)),
                        [
                            .. application.Arguments.Select(
                                (argument, index) => Child(argument, child => new ExpressionPath.ApplicationArgument(index, child)))
                        ]),

                    Expression.OperatorApplication operation =>
                    operation with
                    {
                        Operator = Name(operation.Operator, path),
                        Left = Child(operation.Left, static child => new ExpressionPath.OperatorLeft(child)),
                        Right = Child(operation.Right, static child => new ExpressionPath.OperatorRight(child))
                    },

                    Expression.IfBlock conditional =>
                    (Original<Expression.IfBlock>(path) ?? conditional) with
                    {
                        Condition = Child(conditional.Condition, static child => new ExpressionPath.IfCondition(child)),
                        ThenBlock = Child(conditional.ThenBlock, static child => new ExpressionPath.IfThen(child)),
                        ElseBlock = Child(conditional.ElseBlock, static child => new ExpressionPath.IfElse(child))
                    },

                    Expression.Negation negation =>
                    new Expression.Negation(
                        Child(negation.Expression, static child => new ExpressionPath.Negated(child))),

                    Expression.ListExpr list =>
                    new Expression.ListExpr(
                        Map(
                            list.Elements,
                            (element, index) => Child(element, child => new ExpressionPath.ListElement(index, child)),
                            Original<Expression.ListExpr>(path)?.Elements)),

                    Expression.TupledExpression tuple =>
                    new Expression.TupledExpression(
                        Map(
                            tuple.Elements,
                            (element, index) => Child(element, child => new ExpressionPath.TupleElement(index, child)),
                            Original<Expression.TupledExpression>(path)?.Elements)),

                    Expression.RecordExpr record =>
                    new Expression.RecordExpr(Fields(record.Fields, path, at, update: false)),

                    Expression.RecordUpdateExpression update =>
                    (Original<Expression.RecordUpdateExpression>(path) ?? update) with
                    {
                        RecordName = Name(update.RecordName, path),
                        Fields = Fields(update.Fields, path, at, update: true)
                    },

                    Expression.RecordAccess access =>
                    (Original<Expression.RecordAccess>(path) ?? access) with
                    {
                        Record = Child(access.Record, static child => new ExpressionPath.AccessedRecord(child))
                    },

                    Expression.LambdaExpression lambda =>
                    new Expression.LambdaExpression(
                        (Original<Expression.LambdaExpression>(path)?.Lambda ?? lambda.Lambda) with
                        {
                            Arguments =
                            [
                            .. lambda.Lambda
                            .Arguments
                            .Select(
                                (pattern, index) =>
                                RewritePattern(pattern, child => at(new ExpressionPath.LambdaParameter(index, child))))
                            ],
                            Expression =
                            Child(lambda.Lambda.Expression, static child => new ExpressionPath.LambdaBody(child))
                        }),

                    Expression.CaseExpression cases =>
                    new Expression.CaseExpression(
                        (Original<Expression.CaseExpression>(path)?.CaseBlock ?? cases.CaseBlock) with
                        {
                            Expression =
                            Child(
                                cases.CaseBlock.Expression,
                                static child => new ExpressionPath.CaseSubject(child)),
                            Cases =
                            [
                            .. cases.CaseBlock.Cases.Select(
                                (branch, index) =>
                                {
                                    DeclarationPath Branch(BranchPath child) =>
                                        at(new ExpressionPath.CaseBranch(index, child));

                                    return
                                        (Original<Case>(Branch(BranchPath.Whole)) ?? branch) with
                                        {
                                            Pattern =
                                            RewritePattern(
                                                branch.Pattern,
                                                child => Branch(new BranchPath.BranchPattern(child))),
                                            Expression =
                                            RewriteExpression(
                                                branch.Expression,
                                                child => Branch(new BranchPath.BranchBody(child)))
                                        };
                                })
                            ]
                        }),

                    Expression.LetExpression let =>
                    new Expression.LetExpression(
                        (Original<Expression.LetExpression>(path)?.Value ?? let.Value) with
                        {
                            Declarations =
                            [
                            .. let.Value.Declarations.Select(
                                (local, index) =>
                                {
                                    DeclarationPath Binding(LetBindingPath child) =>
                                        at(new ExpressionPath.LetBinding(index, child));

                                    var declaration =
                                        local.Value switch
                                        {
                                            Expression.LetDeclaration.LetFunction function =>
                                            (Expression.LetDeclaration)new Expression.LetDeclaration.LetFunction(
                                                Function(
                                                    function.Function,
                                                    child => Binding(new LetBindingPath.InLetSignature(child)),
                                                    child => Binding(new LetBindingPath.InLetImplementation(child)))),

                                            Expression.LetDeclaration.LetDestructuring destructuring =>
                                            destructuring with
                                            {
                                                Pattern =
                                                RewritePattern(
                                                    destructuring.Pattern,
                                                    child => Binding(new LetBindingPath.DestructuringPattern(child))),
                                                Expression =
                                                RewriteExpression(
                                                    destructuring.Expression,
                                                    child => Binding(new LetBindingPath.DestructuringBody(child)))
                                            },

                                            _ =>
                                            throw new NotImplementedException(
                                                nameof(Expression) + " does not handle let: " +
                                                local.Value.GetType().Name)
                                        };

                                    return Node(declaration, Binding(LetBindingPath.Whole));
                                })
                            ],
                            Expression = Child(let.Value.Expression, static child => new ExpressionPath.LetBody(child))
                        }),

                    Expression.Parenthesized =>
                    throw new InvalidOperationException("Synthetic parentheses must be unwrapped before reification."),

                    Expression.UnitExpr => node.Value,

                    Expression.StringLiteral =>
                    Original<Expression.StringLiteral>(path) ??
                    (Expression?)Original<Expression.MultilineStringLiteral>(path) ?? node.Value,

                    Expression.MultilineStringLiteral =>
                    Original<Expression.MultilineStringLiteral>(path) ?? node.Value,

                    Expression.CharLiteral => node.Value,
                    Expression.IntegerLiteral => Original<Expression.IntegerLiteral>(path) ?? node.Value,
                    Expression.FloatLiteral => Original<Expression.FloatLiteral>(path) ?? node.Value,

                    Expression.Identifier =>
                    preservePrefixOperators && Original<Expression.PrefixOperator>(path) is { } prefix
                    ?
                    prefix
                    :
                    node.Value,

                    Expression.PrefixOperator => node.Value,
                    Expression.RecordAccessFunction => node.Value,
                    Expression.GLSLExpression => node.Value,

                    _ =>
                    throw new NotImplementedException(
                        nameof(Expression) + " does not handle expression: " + node.Value.GetType().Name)
                };

            var original = Original<Expression>(path);
            var rewritten = Node(value, path);

            var correspondsToExpression =
                original?.GetType() == value.GetType() ||
                original is Expression.OperatorApplication && value is Expression.Application ||
                original is Expression.PrefixOperator && value is Expression.Identifier ||
                original is Expression.RecordUpdateExpression && value is Expression.LetExpression ||
                original is Expression.MultilineStringLiteral && value is Expression.StringLiteral;

            return
                correspondsToExpression
                ?
                RestoreParentheses(OriginalNode(path, false) as Node<Expression>, rewritten)
                :
                rewritten;
        }

        private static Node<Expression> RestoreParentheses(Node<Expression>? original, Node<Expression> rewritten) =>
            original?.Value is Expression.Parenthesized parentheses
            ?
            new(
                original.Range,
                new Expression.Parenthesized(RestoreParentheses(parentheses.Expression, rewritten)))
            :
            rewritten;

        private static SeparatedSyntaxList<T> Map<T>(
            SeparatedSyntaxList<T> list, Func<T, int, T> map, SeparatedSyntaxList<T>? original = null)
        {
            var values = list.ToArray();
            var index = 0;

            return
                (original ?? list).Map(
                    item =>
                    {
                        var position = index++;
                        return map(values[position], position);
                    });
        }
    }
}
