using System;
using System.Collections.Generic;
using System.Linq;
using System.Runtime.CompilerServices;

using static Pine.Core.Elm.Syntax.ElmSyntaxPath;

namespace Pine.Core.Elm.Syntax.Concrete;

/// <summary>Projects shared structural paths onto the originating concrete syntax.</summary>
public static class SourceLookup
{
    /// <summary>Returns the addressed range, or null if the syntax does not match the path.</summary>
    public static Range? RangeAtPath(Node<Declaration> declaration, DeclarationPath path) =>
        WholeRange(NodeAtPath(declaration, path));

    /// <summary>Projects the name from a node path, using the whole range if the node is itself the reference.</summary>
    public static Range? NameRangeAtNodePath(Node<Declaration> declaration, DeclarationPath path)
    {
        var node = NodeAtPath(declaration, path);

        return
            node switch
            {
                Node<Declaration> { Value: Declaration.FunctionDeclaration item } =>
                item.Function.Declaration.Value.Name.Range,

                Node<Declaration> { Value: Declaration.AliasDeclaration item } => item.TypeAlias.Name.Range,
                Node<Declaration> { Value: Declaration.ChoiceTypeDeclaration item } => item.TypeDeclaration.Name.Range,
                Node<Declaration> { Value: Declaration.PortDeclaration item } => item.Signature.Name.Range,
                Node<Declaration> { Value: Declaration.InfixDeclaration item } => item.Infix.FunctionName.Range,
                Node<FunctionImplementation> item => item.Value.Name.Range,
                Node<Signature> item => item.Value.Name.Range,
                Signature item => item.Name.Range,
                Node<ValueConstructor> item => item.Value.Name.Range,
                Node<Expression> { Value: Expression.OperatorApplication item } => item.Operator.Range,
                Node<Expression> { Value: Expression.RecordUpdateExpression item } => item.RecordName.Range,
                RecordExprField item => item.FieldName.Range,
                Node<RecordField> item => item.Value.FieldName.Range,
                Node<TypeAnnotation> { Value: TypeAnnotation.Typed item } => item.TypeName.Range,
                Node<Pattern> { Value: Pattern.AsPattern item } => item.Name.Range,

                _ =>
                WholeRange(node)
            };
    }

    /// <summary>Resolves an expression-relative path ending at an expression.</summary>
    public static Node<Expression>? ExpressionAtPath(Node<Expression> expression, ExpressionPath path) =>
        ExpressionAt(expression, path, unwrapTarget: true) as Node<Expression>;

    internal static object? NodeAtPath(
        Node<Declaration> declaration,
        DeclarationPath path,
        bool unwrapTarget = true) =>
        path switch
        {
            DeclarationPath.WholeDeclaration => declaration,

            DeclarationPath.InFunction step =>
            declaration.Value is Declaration.FunctionDeclaration function
            ?
            FunctionAt(function.Function, step.Child, unwrapTarget)
            :
            null,

            DeclarationPath.InAliasAnnotation step =>
            declaration.Value is Declaration.AliasDeclaration alias
            ?
            TypeAt(alias.TypeAlias.TypeAnnotation, step.Child)
            :
            null,

            DeclarationPath.InChoiceConstructor step =>
            declaration.Value is Declaration.ChoiceTypeDeclaration choice
            ?
            ConstructorAt(Item(choice.TypeDeclaration.Constructors, step.Index), step.Child)
            :
            null,

            DeclarationPath.InPortSignature step =>
            declaration.Value is Declaration.PortDeclaration port ? SignatureAt(port.Signature, step.Child) : null,

            _ =>
            Unsupported(path)
        };

    private static object? FunctionAt(FunctionStruct function, FunctionPath path, bool unwrapTarget) =>
        path switch
        {
            FunctionPath.InSignature step => OptionalSignatureAt(function.Signature, step.Child),
            FunctionPath.InImplementation step => ImplementationAt(function.Declaration, step.Child, unwrapTarget),

            _ =>
            Unsupported(path)
        };

    private static object? OptionalSignatureAt(Node<Signature>? node, SignaturePath path) =>
        node is null ? null : SignatureAt(node.Value, path, node);

    private static object? SignatureAt(Signature signature, SignaturePath path, Node<Signature>? node = null) =>
        path switch
        {
            SignaturePath.WholeSignature => (object?)node ?? signature,
            SignaturePath.SignatureAnnotation step => TypeAt(signature.TypeAnnotation, step.Child),

            _ =>
            Unsupported(path)
        };

    private static object? ImplementationAt(
        Node<FunctionImplementation> node,
        ImplementationPath path,
        bool unwrapTarget) =>
        path switch
        {
            ImplementationPath.WholeImplementation => node,

            ImplementationPath.Parameter step =>
            PatternAt(Item(node.Value.Arguments, step.Index), step.Child, unwrapTarget),

            ImplementationPath.FunctionBody step => ExpressionAt(node.Value.Expression, step.Child, unwrapTarget),

            _ =>
            Unsupported(path)
        };

    private static object? ConstructorAt(Node<ValueConstructor>? node, ConstructorPath path) =>
        node is null
        ?
        null
        :
        path switch
        {
            ConstructorPath.WholeConstructor => node,
            ConstructorPath.ConstructorArgument step => TypeAt(Item(node.Value.Arguments, step.Index), step.Child),

            _ =>
            Unsupported(path)
        };

    private static object? ExpressionAt(Node<Expression>? node, ExpressionPath path, bool unwrapTarget)
    {
        if (node is null)
            return null;

        var inner = node;

        while (inner.Value is Expression.Parenthesized parenthesized)
            inner = parenthesized.Expression;

        var expression = inner.Value;

        return
            path switch
            {
                ExpressionPath.WholeExpression => unwrapTarget ? inner : node,

                ExpressionPath.ApplicationFunction step =>
                expression is Expression.Application application
                ?
                ExpressionAt(application.Function, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.ApplicationArgument step =>
                expression is Expression.Application application
                ?
                ExpressionAt(Item(application.Arguments, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.OperatorLeft step =>
                expression is Expression.OperatorApplication operation
                ?
                ExpressionAt(operation.Left, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.OperatorRight step =>
                expression is Expression.OperatorApplication operation
                ?
                ExpressionAt(operation.Right, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.IfCondition step =>
                expression is Expression.IfBlock conditional
                ?
                ExpressionAt(conditional.Condition, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.IfThen step =>
                expression is Expression.IfBlock conditional
                ?
                ExpressionAt(conditional.ThenBlock, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.IfElse step =>
                expression is Expression.IfBlock conditional
                ?
                ExpressionAt(conditional.ElseBlock, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.Negated step =>
                expression is Expression.Negation negation
                ?
                ExpressionAt(negation.Expression, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.ListElement step =>
                expression is Expression.ListExpr list
                ?
                ExpressionAt(Item(list.Elements, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.TupleElement step =>
                expression is Expression.TupledExpression tuple
                ?
                ExpressionAt(Item(tuple.Elements, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.AccessedRecord step =>
                expression is Expression.RecordAccess access
                ?
                ExpressionAt(access.Record, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.LambdaParameter step =>
                expression is Expression.LambdaExpression lambda
                ?
                PatternAt(Item(lambda.Lambda.Arguments, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.LambdaBody step =>
                expression is Expression.LambdaExpression lambda
                ?
                ExpressionAt(lambda.Lambda.Expression, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.CaseSubject step =>
                expression is Expression.CaseExpression cases
                ?
                ExpressionAt(cases.CaseBlock.Expression, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.CaseBranch step =>
                expression is Expression.CaseExpression cases
                ?
                BranchAt(Item(cases.CaseBlock.Cases, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.LetBinding step =>
                expression is Expression.LetExpression let
                ?
                LetBindingAt(Item(let.Value.Declarations, step.Index), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.LetBody step =>
                expression is Expression.LetExpression let
                ?
                ExpressionAt(let.Value.Expression, step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.RecordSetter step =>
                expression is Expression.RecordExpr record
                ?
                SetterAt(FindSetter(record.Fields, step.Name, step.Occurrence), step.Child, unwrapTarget)
                :
                null,

                ExpressionPath.UpdatedField step =>
                expression is Expression.RecordUpdateExpression update
                ?
                SetterAt(FindSetter(update.Fields, step.Name, step.Occurrence), step.Child, unwrapTarget)
                :
                null,

                _ =>
                Unsupported(path)
            };
    }

    private static object? LetBindingAt(
        Node<Expression.LetDeclaration>? node,
        LetBindingPath path,
        bool unwrapTarget) =>
        node is null
        ?
        null
        :
        path switch
        {
            LetBindingPath.WholeLetBinding => node,

            LetBindingPath.InLetSignature step =>
            node.Value is Expression.LetDeclaration.LetFunction function
            ?
            OptionalSignatureAt(function.Function.Signature, step.Child)
            :
            null,

            LetBindingPath.InLetImplementation step =>
            node.Value is Expression.LetDeclaration.LetFunction function
            ?
            ImplementationAt(function.Function.Declaration, step.Child, unwrapTarget)
            :
            null,

            LetBindingPath.DestructuringPattern step =>
            node.Value is Expression.LetDeclaration.LetDestructuring destructuring
            ?
            PatternAt(destructuring.Pattern, step.Child, unwrapTarget)
            :
            null,

            LetBindingPath.DestructuringBody step =>
            node.Value is Expression.LetDeclaration.LetDestructuring destructuring
            ?
            ExpressionAt(destructuring.Expression, step.Child, unwrapTarget)
            :
            null,

            _ =>
            Unsupported(path)
        };

    private static object? BranchAt(Case? branch, BranchPath path, bool unwrapTarget) =>
        branch is null
        ?
        null
        :
        path switch
        {
            BranchPath.WholeBranch => branch,
            BranchPath.BranchPattern step => PatternAt(branch.Pattern, step.Child, unwrapTarget),
            BranchPath.BranchBody step => ExpressionAt(branch.Expression, step.Child, unwrapTarget),

            _ =>
            Unsupported(path)
        };

    private static object? SetterAt(RecordExprField? setter, SetterPath path, bool unwrapTarget) =>
        setter is null
        ?
        null
        :
        path switch
        {
            SetterPath.WholeSetter => setter,
            SetterPath.SetterValue step => ExpressionAt(setter.ValueExpr, step.Child, unwrapTarget),

            _ =>
            Unsupported(path)
        };

    private static object? PatternAt(Node<Pattern>? node, PatternPath path, bool unwrapTarget)
    {
        if (node is null)
            return null;

        var inner = node;

        while (inner.Value is Pattern.ParenthesizedPattern parenthesized)
            inner = parenthesized.Pattern;

        var pattern = inner.Value;

        return
            path switch
            {
                PatternPath.WholePattern => unwrapTarget ? inner : node,

                PatternPath.PatternArgument step =>
                pattern is Pattern.NamedPattern named
                ?
                PatternAt(Item(named.Arguments, step.Index), step.Child, unwrapTarget)
                :
                null,

                PatternPath.TuplePatternElement step =>
                pattern is Pattern.TuplePattern tuple
                ?
                PatternAt(Item(tuple.Elements, step.Index), step.Child, unwrapTarget)
                :
                null,

                PatternPath.ListPatternElement step =>
                pattern is Pattern.ListPattern list
                ?
                PatternAt(Item(list.Elements, step.Index), step.Child, unwrapTarget)
                :
                null,

                PatternPath.ConsHead step =>
                pattern is Pattern.UnConsPattern cons ? PatternAt(cons.Head, step.Child, unwrapTarget) : null,

                PatternPath.ConsTail step =>
                pattern is Pattern.UnConsPattern cons ? PatternAt(cons.Tail, step.Child, unwrapTarget) : null,

                PatternPath.AliasedPattern step =>
                pattern is Pattern.AsPattern alias ? PatternAt(alias.Pattern, step.Child, unwrapTarget) : null,

                PatternPath.RecordPatternField step =>
                pattern is Pattern.RecordPattern record ? Item(record.Fields, step.Index) : null,

                _ =>
                Unsupported(path)
            };
    }

    private static object? TypeAt(Node<TypeAnnotation>? node, TypePath path) =>
        node is null
        ?
        null
        :
        path switch
        {
            TypePath.WholeAnnotation => node,

            TypePath.TypeArgument step =>
            node.Value is TypeAnnotation.Typed typed ? TypeAt(Item(typed.TypeArguments, step.Index), step.Child) : null,

            TypePath.TupleTypeElement step =>
            node.Value is TypeAnnotation.Tupled tuple
            ?
            TypeAt(Item(tuple.TypeAnnotations, step.Index), step.Child)
            :
            null,

            TypePath.ArrowInput step =>
            node.Value is TypeAnnotation.FunctionTypeAnnotation arrow ? TypeAt(arrow.ArgumentType, step.Child) : null,

            TypePath.ArrowOutput step =>
            node.Value is TypeAnnotation.FunctionTypeAnnotation arrow ? TypeAt(arrow.ReturnType, step.Child) : null,

            TypePath.RecordField step =>
            node.Value is TypeAnnotation.Record record
            ?
            FieldAt(FindField(record.RecordDefinition, step.Name, step.Occurrence), step.Child)
            :
            null,

            TypePath.ExtensibleRecordField step =>
            node.Value is TypeAnnotation.GenericRecord record
            ?
            FieldAt(FindField(record.RecordDefinition.Value, step.Name, step.Occurrence), step.Child)
            :
            null,

            _ =>
            Unsupported(path)
        };

    private static object? FieldAt(Node<RecordField>? field, FieldPath path) =>
        field is null
        ?
        null
        :
        path switch
        {
            FieldPath.WholeField => field,
            FieldPath.FieldType step => TypeAt(field.Value.FieldType, step.Child),

            _ =>
            Unsupported(path)
        };

    private static T? Item<T>(IEnumerable<T> items, int index) where T : class
    {
        if (index < 0)
            return null;

        if (items is IReadOnlyList<T> list)
            return index < list.Count ? list[index] : null;

        return
            items switch
            {
                SeparatedSyntaxList<T>.Empty => null,

                SeparatedSyntaxList<T>.NonEmpty nonempty =>
                index is 0
                ?
                nonempty.First
                :
                index <= nonempty.Rest.Count ? nonempty.Rest[index - 1].Node : null,

                _ =>
                items.ElementAtOrDefault(index)
            };
    }

    private static RecordExprField? FindSetter(IEnumerable<RecordExprField> fields, string name, int occurrence) =>
        occurrence < 0 ? null : fields.Where(field => field.FieldName.Value == name).ElementAtOrDefault(occurrence);

    private static Node<RecordField>? FindField(RecordDefinition record, string name, int occurrence) =>
        occurrence < 0
        ?
        null
        :
        record.Fields.Where(field => field.Value.FieldName.Value == name).ElementAtOrDefault(occurrence);

    private static Range? WholeRange(object? node) =>
        node switch
        {
            Node<Declaration> item => item.Range,
            Node<Expression> item => item.Range,
            Node<Pattern> item => item.Range,
            Node<TypeAnnotation> item => item.Range,
            Node<Signature> item => item.Range,
            Node<FunctionImplementation> item => item.Range,
            Node<ValueConstructor> item => item.Range,
            Node<Expression.LetDeclaration> item => item.Range,
            Node<RecordField> item => item.Range,
            Node<string> item => item.Range,
            Signature item => new(item.Name.Range.Start, item.TypeAnnotation.Range.End),
            Case item => new(item.Pattern.Range.Start, item.Expression.Range.End),
            RecordExprField item => new(item.FieldName.Range.Start, item.ValueExpr.Range.End),

            _ =>
            null
        };

    private static object Unsupported(object path, [CallerMemberName] string member = "") =>
        throw new NotImplementedException(member + " does not handle path variant: " + path.GetType().Name);
}
