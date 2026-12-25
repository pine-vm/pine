using Pine.Core.Json;
using System;
using System.Text.Json.Serialization;

namespace Pine.Core.Elm.Syntax;

/// <summary>
/// Range-free routes through the declaration and expression subtrees shared by the abstract and concrete trees.
/// Each edge takes the path type of its child. Indices are zero-based and are checked against the originating CST.
/// </summary>
public static class ElmSyntaxPath
{
    /// <summary>A declaration or a child of a specific declaration variant.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record DeclarationPath
    {
        /// <summary>The root declaration.</summary>
        public static DeclarationPath Whole { get; } = new WholeDeclaration();

        /// <summary>The declaration itself.</summary>
        public sealed record WholeDeclaration : DeclarationPath;

        /// <summary>A part of a function declaration.</summary>
        public sealed record InFunction(FunctionPath Child) : DeclarationPath;

        /// <summary>The annotation of a type alias.</summary>
        public sealed record InAliasAnnotation(TypePath Child) : DeclarationPath;

        /// <summary>A constructor of a choice type.</summary>
        public sealed record InChoiceConstructor(int Index, ConstructorPath Child) : DeclarationPath;

        /// <summary>The signature of a port declaration.</summary>
        public sealed record InPortSignature(SignaturePath Child) : DeclarationPath;
    }

    /// <summary>Children of a top-level function.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record FunctionPath
    {
        /// <summary>The optional signature.</summary>
        public sealed record InSignature(SignaturePath Child) : FunctionPath;

        /// <summary>The implementation.</summary>
        public sealed record InImplementation(ImplementationPath Child) : FunctionPath;
    }

    /// <summary>A signature or its type annotation.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record SignaturePath
    {
        /// <summary>The whole signature.</summary>
        public static SignaturePath Whole { get; } = new WholeSignature();

        /// <summary>The signature itself.</summary>
        public sealed record WholeSignature : SignaturePath;

        /// <summary>The signature's annotation.</summary>
        public sealed record SignatureAnnotation(TypePath Child) : SignaturePath;
    }

    /// <summary>A function implementation, a parameter pattern, or its body.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record ImplementationPath
    {
        /// <summary>The whole implementation.</summary>
        public static ImplementationPath Whole { get; } = new WholeImplementation();

        /// <summary>The implementation itself.</summary>
        public sealed record WholeImplementation : ImplementationPath;

        /// <summary>A parameter pattern.</summary>
        public sealed record Parameter(int Index, PatternPath Child) : ImplementationPath;

        /// <summary>The implementation's body.</summary>
        public sealed record FunctionBody(ExpressionPath Child) : ImplementationPath;
    }

    /// <summary>A choice constructor or one of its argument types.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record ConstructorPath
    {
        /// <summary>The whole constructor.</summary>
        public static ConstructorPath Whole { get; } = new WholeConstructor();

        /// <summary>The constructor itself.</summary>
        public sealed record WholeConstructor : ConstructorPath;

        /// <summary>A constructor argument type.</summary>
        public sealed record ConstructorArgument(int Index, TypePath Child) : ConstructorPath;
    }

    /// <summary>An expression or a child in a specific syntactic role.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record ExpressionPath
    {
        /// <summary>The whole expression, independent of concrete parentheses.</summary>
        public static ExpressionPath Whole { get; } = new WholeExpression();

        /// <summary>The expression itself.</summary>
        public sealed record WholeExpression : ExpressionPath;

        /// <summary>The callee of an application.</summary>
        public sealed record ApplicationFunction(ExpressionPath Child) : ExpressionPath;

        /// <summary>An application argument, not counting the callee.</summary>
        public sealed record ApplicationArgument(int Index, ExpressionPath Child) : ExpressionPath;

        /// <summary>The left operand of an operator application.</summary>
        public sealed record OperatorLeft(ExpressionPath Child) : ExpressionPath;

        /// <summary>The right operand of an operator application.</summary>
        public sealed record OperatorRight(ExpressionPath Child) : ExpressionPath;

        /// <summary>The condition of an if expression.</summary>
        public sealed record IfCondition(ExpressionPath Child) : ExpressionPath;

        /// <summary>The then arm of an if expression.</summary>
        public sealed record IfThen(ExpressionPath Child) : ExpressionPath;

        /// <summary>The else arm of an if expression.</summary>
        public sealed record IfElse(ExpressionPath Child) : ExpressionPath;

        /// <summary>The operand of a negation.</summary>
        public sealed record Negated(ExpressionPath Child) : ExpressionPath;

        /// <summary>A list element.</summary>
        public sealed record ListElement(int Index, ExpressionPath Child) : ExpressionPath;

        /// <summary>A tuple element.</summary>
        public sealed record TupleElement(int Index, ExpressionPath Child) : ExpressionPath;

        /// <summary>The record expression in a field access.</summary>
        public sealed record AccessedRecord(ExpressionPath Child) : ExpressionPath;

        /// <summary>A lambda parameter pattern.</summary>
        public sealed record LambdaParameter(int Index, PatternPath Child) : ExpressionPath;

        /// <summary>A lambda's body.</summary>
        public sealed record LambdaBody(ExpressionPath Child) : ExpressionPath;

        /// <summary>The subject of a case expression.</summary>
        public sealed record CaseSubject(ExpressionPath Child) : ExpressionPath;

        /// <summary>A branch of a case expression.</summary>
        public sealed record CaseBranch(int Index, BranchPath Child) : ExpressionPath;

        /// <summary>A binding of a let expression.</summary>
        public sealed record LetBinding(int Index, LetBindingPath Child) : ExpressionPath;

        /// <summary>The body of a let expression.</summary>
        public sealed record LetBody(ExpressionPath Child) : ExpressionPath;

        /// <summary>A record literal setter by name and occurrence among setters of that name.</summary>
        public sealed record RecordSetter(string Name, int Occurrence, SetterPath Child) : ExpressionPath;

        /// <summary>A record update setter by name and occurrence among setters of that name.</summary>
        public sealed record UpdatedField(string Name, int Occurrence, SetterPath Child) : ExpressionPath;
    }

    /// <summary>A let binding or a child of one of its two variants.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record LetBindingPath
    {
        /// <summary>The whole binding.</summary>
        public static LetBindingPath Whole { get; } = new WholeLetBinding();

        /// <summary>The binding itself.</summary>
        public sealed record WholeLetBinding : LetBindingPath;

        /// <summary>A let function's optional signature.</summary>
        public sealed record InLetSignature(SignaturePath Child) : LetBindingPath;

        /// <summary>A let function's implementation.</summary>
        public sealed record InLetImplementation(ImplementationPath Child) : LetBindingPath;

        /// <summary>The pattern of a destructuring binding.</summary>
        public sealed record DestructuringPattern(PatternPath Child) : LetBindingPath;

        /// <summary>The right-hand side of a destructuring binding.</summary>
        public sealed record DestructuringBody(ExpressionPath Child) : LetBindingPath;
    }

    /// <summary>A case branch, its pattern, or its body.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record BranchPath
    {
        /// <summary>The whole branch.</summary>
        public static BranchPath Whole { get; } = new WholeBranch();

        /// <summary>The branch itself.</summary>
        public sealed record WholeBranch : BranchPath;

        /// <summary>The branch pattern.</summary>
        public sealed record BranchPattern(PatternPath Child) : BranchPath;

        /// <summary>The branch body.</summary>
        public sealed record BranchBody(ExpressionPath Child) : BranchPath;
    }

    /// <summary>A record expression's setter or its value.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record SetterPath
    {
        /// <summary>The whole setter.</summary>
        public static SetterPath Whole { get; } = new WholeSetter();

        /// <summary>The setter itself.</summary>
        public sealed record WholeSetter : SetterPath;

        /// <summary>The setter's value expression.</summary>
        public sealed record SetterValue(ExpressionPath Child) : SetterPath;
    }

    /// <summary>A pattern or a child in a specific pattern role.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record PatternPath
    {
        /// <summary>The whole pattern, independent of concrete parentheses.</summary>
        public static PatternPath Whole { get; } = new WholePattern();

        /// <summary>The pattern itself.</summary>
        public sealed record WholePattern : PatternPath;

        /// <summary>A constructor pattern argument.</summary>
        public sealed record PatternArgument(int Index, PatternPath Child) : PatternPath;

        /// <summary>A tuple pattern element.</summary>
        public sealed record TuplePatternElement(int Index, PatternPath Child) : PatternPath;

        /// <summary>A list pattern element.</summary>
        public sealed record ListPatternElement(int Index, PatternPath Child) : PatternPath;

        /// <summary>The head pattern of a cons.</summary>
        public sealed record ConsHead(PatternPath Child) : PatternPath;

        /// <summary>The tail pattern of a cons.</summary>
        public sealed record ConsTail(PatternPath Child) : PatternPath;

        /// <summary>The inner pattern of an as-pattern.</summary>
        public sealed record AliasedPattern(PatternPath Child) : PatternPath;

        /// <summary>The name of a field in a record pattern.</summary>
        public sealed record RecordPatternField(int Index) : PatternPath;
    }

    /// <summary>A type annotation or a child in a specific type role.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record TypePath
    {
        /// <summary>The whole annotation.</summary>
        public static TypePath Whole { get; } = new WholeAnnotation();

        /// <summary>The annotation itself.</summary>
        public sealed record WholeAnnotation : TypePath;

        /// <summary>A type application's argument.</summary>
        public sealed record TypeArgument(int Index, TypePath Child) : TypePath;

        /// <summary>A tuple annotation element.</summary>
        public sealed record TupleTypeElement(int Index, TypePath Child) : TypePath;

        /// <summary>The input of a function type.</summary>
        public sealed record ArrowInput(TypePath Child) : TypePath;

        /// <summary>The output of a function type.</summary>
        public sealed record ArrowOutput(TypePath Child) : TypePath;

        /// <summary>A closed record type's field, by name and occurrence.</summary>
        public sealed record RecordField(string Name, int Occurrence, FieldPath Child) : TypePath;

        /// <summary>An extensible record type's field, by name and occurrence.</summary>
        public sealed record ExtensibleRecordField(string Name, int Occurrence, FieldPath Child) : TypePath;
    }

    /// <summary>A record type field or its annotation.</summary>
    [JsonConverter(typeof(JsonConverterForChoiceType))]
    public abstract record FieldPath
    {
        /// <summary>The whole field.</summary>
        public static FieldPath Whole { get; } = new WholeField();

        /// <summary>The field itself.</summary>
        public sealed record WholeField : FieldPath;

        /// <summary>The field's annotation.</summary>
        public sealed record FieldType(TypePath Child) : FieldPath;
    }

    internal static Func<TChild, TRoot> Below<TPath, TChild, TRoot>(
        this Func<TPath, TRoot> path,
        Func<TChild, TPath> edge) =>
        child => path(edge(child));
}
