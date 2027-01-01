using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>Aggregates semantic type information known for an AST function.</summary>
public record FunctionTypeInfo(
    TypeInference.InferredType ReturnType,
    IReadOnlyList<TypeInference.InferredType> ParameterTypes);

/// <summary>
/// Constraint on a type variable, mirroring Elm's built-in constrained type variables.
/// </summary>
public enum TypeVariableConstraint
{
    /// <summary>No constraint (free type variable). Unifies with any type.</summary>
    None = 0,

    /// <summary>The Elm <c>number</c> constraint: unifies with <c>Int</c> or <c>Float</c>.</summary>
    Number = 1,

    /// <summary>
    /// The Elm <c>comparable</c> constraint: unifies with <c>Int</c>, <c>Float</c>, <c>Char</c>,
    /// <c>String</c>, lists of comparable, and tuples of comparable.
    /// </summary>
    Comparable = 2,

    /// <summary>
    /// The Elm <c>appendable</c> constraint: unifies with <c>String</c> and <c>List a</c>.
    /// </summary>
    Appendable = 3,

    /// <summary>
    /// The Elm <c>compappend</c> constraint: unifies with <c>String</c> and <c>List comparable</c>.
    /// </summary>
    CompAppend = 4,
}

/// <summary>
/// Type inference for Elm expressions.
/// This module determines the types of expressions to enable proper code generation.
/// </summary>
public static partial class TypeInference
{
    /// <summary>
    /// Renders an inferred type using Elm type-annotation syntax, with '?' for undetermined types.
    /// </summary>
    public static string RenderInferredType(
        InferredType type,
        Func<InferredType.ChoiceType, string>? choiceTypeName = null)
    {
        string Render(InferredType item) =>
            item switch
            {
                InferredType.IntType => "Int",
                InferredType.FloatType => "Float",
                InferredType.StringType => "String",
                InferredType.CharType => "Char",
                InferredType.BoolType => "Bool",
                InferredType.NumberType => "number",

                InferredType.TypeVariable variable =>
                variable.Constraint == TypeVariableConstraint.None
                ?
                variable.Name
                :
                ConstraintName(variable.Constraint),

                InferredType.UnknownType => "?",
                InferredType.ListType list => "List " + Argument(list.ElementType),
                InferredType.TupleType tuple => "(" + string.Join(", ", tuple.ElementTypes.Select(Render)) + ")",

                InferredType.RecordType record =>
                "{ " +
                string.Join(", ", record.Fields.Select(field => field.FieldName + " : " + Render(field.FieldType))) +
                " }",

                InferredType.OpenRecordType record =>
                "{ " + record.ExtensionVariable + " | " +
                string.Join(
                    ", ",
                    record.KnownFields.Select(field => field.FieldName + " : " + Render(field.FieldType))) +
                " }",

                InferredType.FunctionType function =>
                (function.ArgumentType is InferredType.FunctionType
                ?
                "(" + Render(function.ArgumentType) + ")"
                :
                Render(function.ArgumentType)) +
                " -> " + Render(function.ReturnType),

                InferredType.ChoiceType choice =>
                (choiceTypeName?.Invoke(choice) ?? string.Join(".", choice.ModuleName.Append(choice.TypeName))) +
                (choice.TypeArguments.Count is 0 ? "" : " " + string.Join(" ", choice.TypeArguments.Select(Argument))),

                _ =>
                throw new NotImplementedException(
                    "RenderInferredType does not handle inferred type variant: " + item.GetType().Name)
            };

        string Argument(InferredType item) =>
            item is
            InferredType.FunctionType or InferredType.ListType or InferredType.ChoiceType { TypeArguments.Count: > 0 }
            ?
            "(" + Render(item) + ")"
            :
            Render(item);

        return Render(type);
    }

    private static DeclQualifiedName DeclQualifiedNameFromSyntax(QualifiedNameRef qualifiedNameRef) =>
        DeclQualifiedName.Create(qualifiedNameRef.ModuleName, qualifiedNameRef.Name);

    private static DeclQualifiedName ResolveDeclQualifiedName(
        IReadOnlyList<string> moduleName,
        string name,
        string? currentModuleName)
    {
        if (moduleName.Count > 0)
        {
            return QualifiedNameHelper.ToDeclQualifiedName(moduleName, name);
        }

        if (currentModuleName is not null)
        {
            return QualifiedNameHelper.FromQualifiedNameString(currentModuleName + "." + name);
        }

        return QualifiedNameHelper.ToDeclQualifiedName([], name);
    }

    /// <summary>
    /// Represents an inferred type for an Elm expression.
    /// </summary>
    public abstract record InferredType
    {
        /// <summary>Integer type.</summary>
        public sealed record IntType
            : InferredType;

        /// <summary>Float type.</summary>
        public sealed record FloatType
            : InferredType;

        /// <summary>String type.</summary>
        public sealed record StringType
            : InferredType;

        /// <summary>Char type.</summary>
        public sealed record CharType
            : InferredType;

        /// <summary>Boolean type.</summary>
        public sealed record BoolType
            : InferredType;

        /// <summary>Number type (polymorphic numeric type that could be Int or Float).</summary>
        public sealed record NumberType
            : InferredType;

        /// <summary>Tuple type with element types.</summary>
        public sealed record TupleType(IReadOnlyList<InferredType> ElementTypes)
            : InferredType;

        /// <summary>
        /// Closed record type with field names and their types (sorted alphabetically by field name).
        /// "Closed" means the full set of field names is known: any record value of this type
        /// has exactly these fields, no more.
        /// </summary>
        public sealed record RecordType(IReadOnlyList<(string FieldName, InferredType FieldType)> Fields)
            : InferredType
        {
            /// <inheritdoc/>
            public bool Equals(RecordType? other)
            {
                if (ReferenceEquals(this, other))
                    return true;

                if (other is null)
                    return false;

                if (Fields.Count != other.Fields.Count)
                    return false;

                for (var i = 0; i < Fields.Count; i++)
                {
                    if (Fields[i].FieldName != other.Fields[i].FieldName)
                        return false;

                    if (!Equals(Fields[i].FieldType, other.Fields[i].FieldType))
                        return false;
                }

                return true;
            }

            /// <inheritdoc/>
            public override int GetHashCode()
            {
                var hash = new HashCode();

                hash.Add(typeof(RecordType));

                foreach (var (name, type) in Fields)
                {
                    hash.Add(name);
                    hash.Add(type);
                }

                return hash.ToHashCode();
            }
        }

        /// <summary>
        /// Open / extensible record type, written in Elm as <c>{ r | f : T, g : U }</c>.
        /// <see cref="ExtensionVariable"/> stands in for "any further fields the record may also have"
        /// (the row variable). <see cref="KnownFields"/> are the fields the record is known to have,
        /// sorted alphabetically by field name.
        ///
        /// Open records arise in two situations:
        /// <list type="bullet">
        /// <item>From a record extension annotation in source, e.g. <c>{ r | name : String } -&gt; String</c>.</item>
        /// <item>From inferring constraints on a value used through record access (<c>x.foo</c>) or
        /// record update (<c>{ x | foo = ... }</c>), where we learn that <c>x</c> must have field <c>foo</c>
        /// but the full record shape is not yet known.</item>
        /// </list>
        /// </summary>
        public sealed record OpenRecordType(
            string ExtensionVariable,
            IReadOnlyList<(string FieldName, InferredType FieldType)> KnownFields)
            : InferredType
        {
            /// <inheritdoc/>
            public bool Equals(OpenRecordType? other)
            {
                if (ReferenceEquals(this, other))
                    return true;

                if (other is null)
                    return false;

                if (ExtensionVariable != other.ExtensionVariable)
                    return false;

                if (KnownFields.Count != other.KnownFields.Count)
                    return false;

                for (var i = 0; i < KnownFields.Count; i++)
                {
                    if (KnownFields[i].FieldName != other.KnownFields[i].FieldName)
                        return false;

                    if (!Equals(KnownFields[i].FieldType, other.KnownFields[i].FieldType))
                        return false;
                }

                return true;
            }

            /// <inheritdoc/>
            public override int GetHashCode()
            {
                var hash = new HashCode();

                hash.Add(typeof(OpenRecordType));
                hash.Add(ExtensionVariable);

                foreach (var (name, type) in KnownFields)
                {
                    hash.Add(name);
                    hash.Add(type);
                }

                return hash.ToHashCode();
            }
        }

        /// <summary>Function type with argument type and return type.</summary>
        public sealed record FunctionType(InferredType ArgumentType, InferredType ReturnType)
            : InferredType;

        /// <summary>List type with element type.</summary>
        public sealed record ListType(InferredType ElementType)
            : InferredType;

        /// <summary>Choice type with module name, type name, and type arguments.</summary>
        public sealed record ChoiceType(IReadOnlyList<string> ModuleName, string TypeName, IReadOnlyList<InferredType> TypeArguments)
            : InferredType;

        /// <summary>
        /// Type variable (e.g. <c>a</c>, <c>b</c> in generic type definitions, or constrained
        /// variables like Elm's <c>number</c>, <c>comparable</c>, <c>appendable</c>, <c>compappend</c>).
        /// The <see cref="Constraint"/> selects which family of concrete types the variable can
        /// unify with. <see cref="TypeVariableConstraint.None"/> means the variable can unify with
        /// any type (a free type variable).
        /// </summary>
        public sealed record TypeVariable(string Name, TypeVariableConstraint Constraint = TypeVariableConstraint.None)
            : InferredType;

        /// <summary>Unknown or unresolved type.</summary>
        public sealed record UnknownType
            : InferredType;

        /// <summary>
        /// Returns the inferred type that represents an integer.
        /// </summary>
        public static InferredType Int() =>
            s_intType;

        /// <summary>
        /// Returns the inferred type that represents a floating-point number.
        /// </summary>
        public static InferredType Float() =>
            s_floatType;

        /// <summary>
        /// Returns the inferred type that represents a string.
        /// </summary>
        public static InferredType String() =>
            s_stringType;

        /// <summary>
        /// Returns the inferred type that represents a character.
        /// </summary>
        public static InferredType Char() =>
            s_charType;

        /// <summary>
        /// Returns the inferred type that represents a boolean.
        /// </summary>
        public static InferredType Bool() =>
            s_boolType;

        /// <summary>
        /// Returns the inferred type that represents a number (polymorphic numeric type).
        /// </summary>
        public static InferredType Number() =>
            s_numberType;

        /// <summary>
        /// Build a function type that represents a mapping from the specified argument type to the specified return type.
        /// </summary>
        public static InferredType Function(InferredType argType, InferredType returnType) =>
            new FunctionType(argType, returnType);
    }

    private static readonly InferredType.IntType s_intType = new();

    private static readonly InferredType.FloatType s_floatType = new();

    private static readonly InferredType.StringType s_stringType = new();

    private static readonly InferredType.CharType s_charType = new();

    private static readonly InferredType.BoolType s_boolType = new();

    private static readonly InferredType.NumberType s_numberType = new();

    private static readonly InferredType.UnknownType s_unknownType = new();

    /// <summary>
    /// Shared <c>appendable</c>-constrained type variable used as the operand/result type for
    /// the <c>++</c> operator. Unifying a parameter with this variable records the
    /// "must be appendable" constraint on the parameter; later unification with a concrete
    /// <c>String</c> or <c>List a</c> specializes it.
    /// </summary>
    private static readonly InferredType.TypeVariable s_appendableTypeVar =
        new("appendable", TypeVariableConstraint.Appendable);

    /// <summary>
    /// Tries to unify two inferred types, returning the more specific type when possible.
    /// Returns an Ok result on success, or an Err describing the conflict on failure.
    /// For example, <c>Int</c> and <c>number</c> unify to <c>Int</c> (Int is more specific than number);
    /// <c>Int</c> and <c>Float</c>, or two closed records with different field sets, fail to unify.
    /// </summary>
    public static Result<string, InferredType> TryUnify(InferredType type1, InferredType type2)
    {
        // If types are equal, return either
        if (type1.Equals(type2))
            return type1;

        // Unknown can unify with anything - return the other type
        if (type1 is InferredType.UnknownType)
            return type2;

        if (type2 is InferredType.UnknownType)
            return type1;

        // Type variables (free or constrained) - delegate to dedicated handler
        if (type1 is InferredType.TypeVariable tv1)
        {
            return TryUnifyTypeVariable(tv1, type2);
        }

        if (type2 is InferredType.TypeVariable tv2)
        {
            return TryUnifyTypeVariable(tv2, type1);
        }

        // NumberType is the polymorphic numeric type - more specific numeric types take precedence
        if (type1 is InferredType.NumberType)
        {
            if (type2 is InferredType.IntType or InferredType.FloatType or InferredType.NumberType)
                return type2;

            return $"Cannot unify number with {DescribeType(type2)}.";
        }

        if (type2 is InferredType.NumberType)
        {
            if (type1 is InferredType.IntType or InferredType.FloatType)
                return type1;

            return $"Cannot unify {DescribeType(type1)} with number.";
        }

        // Int and Float don't unify
        if ((type1 is InferredType.IntType && type2 is InferredType.FloatType) ||
            (type1 is InferredType.FloatType && type2 is InferredType.IntType))
        {
            return $"Cannot unify {DescribeType(type1)} with {DescribeType(type2)}.";
        }

        // For list types, unify element types
        if (type1 is InferredType.ListType list1 && type2 is InferredType.ListType list2)
        {
            return TryUnify(list1.ElementType, list2.ElementType) switch
            {
                Result<string, InferredType>.Ok ok => new InferredType.ListType(ok.Value),
                Result<string, InferredType>.Err err => $"In list element type: {err.Value}",

                _ =>
                "Unexpected unification result.",
            };
        }

        // For tuple types, unify element types
        if (type1 is InferredType.TupleType tuple1 && type2 is InferredType.TupleType tuple2)
        {
            if (tuple1.ElementTypes.Count != tuple2.ElementTypes.Count)
            {
                return
                    $"Cannot unify tuple of arity {tuple1.ElementTypes.Count} with tuple of arity {tuple2.ElementTypes.Count}.";
            }

            var unifiedElements = new List<InferredType>(tuple1.ElementTypes.Count);

            for (var i = 0; i < tuple1.ElementTypes.Count; i++)
            {
                var elemResult = TryUnify(tuple1.ElementTypes[i], tuple2.ElementTypes[i]);

                if (elemResult is Result<string, InferredType>.Err elemErr)
                    return $"In tuple element {i}: {elemErr.Value}";

                if (elemResult is Result<string, InferredType>.Ok elemOk)
                    unifiedElements.Add(elemOk.Value);
            }

            return new InferredType.TupleType(unifiedElements);
        }

        // For function types, unify argument and return types
        if (type1 is InferredType.FunctionType func1 && type2 is InferredType.FunctionType func2)
        {
            var argResult = TryUnify(func1.ArgumentType, func2.ArgumentType);

            if (argResult is Result<string, InferredType>.Err argErr)
                return $"In function argument: {argErr.Value}";

            var retResult = TryUnify(func1.ReturnType, func2.ReturnType);

            if (retResult is Result<string, InferredType>.Err retErr)
                return $"In function return: {retErr.Value}";

            var argOk = ((Result<string, InferredType>.Ok)argResult).Value;
            var retOk = ((Result<string, InferredType>.Ok)retResult).Value;

            return new InferredType.FunctionType(argOk, retOk);
        }

        // Record types - four cases (closed/closed, open/closed, closed/open, open/open)
        if (type1 is InferredType.RecordType closed1)
        {
            if (type2 is InferredType.RecordType closed2)
                return TryUnifyClosedRecords(closed1, closed2);

            if (type2 is InferredType.OpenRecordType open2a)
                return TryUnifyOpenWithClosed(open2a, closed1);
        }

        if (type1 is InferredType.OpenRecordType open1)
        {
            if (type2 is InferredType.RecordType closed2b)
                return TryUnifyOpenWithClosed(open1, closed2b);

            if (type2 is InferredType.OpenRecordType open2b)
                return TryUnifyOpenRecords(open1, open2b);
        }

        // For choice types with the same name, unify type arguments
        if (type1 is InferredType.ChoiceType choice1 && type2 is InferredType.ChoiceType choice2)
        {
            if (choice1.TypeName != choice2.TypeName ||
                !choice1.ModuleName.SequenceEqual(choice2.ModuleName))
            {
                return $"Cannot unify {DescribeType(type1)} with {DescribeType(type2)}.";
            }

            if (choice1.TypeArguments.Count != choice2.TypeArguments.Count)
            {
                return
                    $"Choice type {choice1.TypeName} arity mismatch: {choice1.TypeArguments.Count} vs {choice2.TypeArguments.Count}.";
            }

            var unifiedArgs = new List<InferredType>(choice1.TypeArguments.Count);

            for (var i = 0; i < choice1.TypeArguments.Count; i++)
            {
                var argResult = TryUnify(choice1.TypeArguments[i], choice2.TypeArguments[i]);

                if (argResult is Result<string, InferredType>.Err argErr)
                    return $"In type argument {i} of {choice1.TypeName}: {argErr.Value}";

                if (argResult is Result<string, InferredType>.Ok argOk)
                    unifiedArgs.Add(argOk.Value);
            }

            return new InferredType.ChoiceType(choice1.ModuleName, choice1.TypeName, unifiedArgs);
        }

        return $"Cannot unify {DescribeType(type1)} with {DescribeType(type2)}.";
    }

    /// <summary>
    /// Backward-compatible silent unification: returns the unified type on success,
    /// or <paramref name="type1"/> as a fallback when unification fails. New code should
    /// prefer <see cref="TryUnify"/> so that type conflicts can be reported instead of
    /// silently swallowed.
    /// </summary>
    private static InferredType UnifyTypes(InferredType type1, InferredType type2) =>
        TryUnify(type1, type2) is Result<string, InferredType>.Ok ok
        ?
        ok.Value
        :
        type1;

    private static Result<string, InferredType> TryUnifyTypeVariable(
        InferredType.TypeVariable tv,
        InferredType other)
    {
        // Two type variables: combine constraints, choose a representative name.
        if (other is InferredType.TypeVariable otherVar)
        {
            var combinedConstraint = CombineConstraints(tv.Constraint, otherVar.Constraint);

            if (combinedConstraint is null)
            {
                return
                    $"Cannot unify type variable '{tv.Name}' (constraint {ConstraintName(tv.Constraint)}) with type variable '{otherVar.Name}' (constraint {ConstraintName(otherVar.Constraint)}).";
            }

            // If the variables already have the same name and constraint, return as-is.
            if (tv.Name == otherVar.Name && tv.Constraint == otherVar.Constraint)
                return tv;

            // Prefer the side that already carries the (now combined) constraint, otherwise the first.
            var name =
                otherVar.Constraint == combinedConstraint && tv.Constraint != combinedConstraint
                ?
                otherVar.Name
                :
                tv.Name;

            return new InferredType.TypeVariable(name, combinedConstraint.Value);
        }

        // Concrete type on the other side: must satisfy the variable's constraint.
        if (!ConstraintAcceptsType(tv.Constraint, other))
        {
            return $"Type {DescribeType(other)} does not satisfy constraint '{ConstraintName(tv.Constraint)}'.";
        }

        // For Number constraint against another Number-constrained value, prefer Number type-token.
        return other;
    }

    /// <summary>
    /// Combines two type-variable constraints, returning <c>null</c> if they are incompatible.
    /// </summary>
    /// <remarks>
    /// The lattice is: <c>None</c> &lt; {<c>Number</c>, <c>Comparable</c>, <c>Appendable</c>} &lt; <c>CompAppend</c>,
    /// with the caveat that <c>Number</c> is incompatible with <c>Appendable</c> and with <c>CompAppend</c>
    /// (no Elm type satisfies both). <c>Comparable</c> ∩ <c>Appendable</c> = <c>CompAppend</c>.
    /// </remarks>
    private static TypeVariableConstraint? CombineConstraints(
        TypeVariableConstraint a,
        TypeVariableConstraint b)
    {
        if (a == b)
            return a;

        if (a == TypeVariableConstraint.None)
            return b;

        if (b == TypeVariableConstraint.None)
            return a;

        // Number is incompatible with Appendable / CompAppend (Int and Float are not appendable).
        if ((a == TypeVariableConstraint.Number &&
            (b == TypeVariableConstraint.Appendable || b == TypeVariableConstraint.CompAppend)) ||
            (b == TypeVariableConstraint.Number &&
            (a == TypeVariableConstraint.Appendable || a == TypeVariableConstraint.CompAppend)))
        {
            return null;
        }

        // Number ∧ Comparable → Number (Int and Float are both comparable).
        if ((a == TypeVariableConstraint.Number && b == TypeVariableConstraint.Comparable) ||
            (b == TypeVariableConstraint.Number && a == TypeVariableConstraint.Comparable))
        {
            return TypeVariableConstraint.Number;
        }

        // CompAppend ∧ Comparable → CompAppend; CompAppend ∧ Appendable → CompAppend.
        if ((a == TypeVariableConstraint.CompAppend &&
            (b == TypeVariableConstraint.Comparable || b == TypeVariableConstraint.Appendable)) ||
            (b == TypeVariableConstraint.CompAppend &&
            (a == TypeVariableConstraint.Comparable || a == TypeVariableConstraint.Appendable)))
        {
            return TypeVariableConstraint.CompAppend;
        }

        // Comparable ∧ Appendable → CompAppend.
        if ((a == TypeVariableConstraint.Comparable && b == TypeVariableConstraint.Appendable) ||
            (a == TypeVariableConstraint.Appendable && b == TypeVariableConstraint.Comparable))
        {
            return TypeVariableConstraint.CompAppend;
        }

        return null;
    }

    /// <summary>
    /// Returns whether the given concrete type satisfies the given constraint.
    /// Free type variables (<c>None</c> constraint) accept any type.
    /// </summary>
    private static bool ConstraintAcceptsType(TypeVariableConstraint constraint, InferredType type)
    {
        switch (constraint)
        {
            case TypeVariableConstraint.None:
                return true;

            case TypeVariableConstraint.Number:
                return type is InferredType.IntType or InferredType.FloatType or InferredType.NumberType;

            case TypeVariableConstraint.Comparable:
                if (type is
                    InferredType.IntType or InferredType.FloatType or InferredType.NumberType
                    or InferredType.CharType or InferredType.StringType)
                {
                    return true;
                }

                if (type is InferredType.ListType cmpList)
                    return ConstraintAcceptsType(TypeVariableConstraint.Comparable, cmpList.ElementType);

                if (type is InferredType.TupleType cmpTup)
                    return cmpTup.ElementTypes.All(e => ConstraintAcceptsType(TypeVariableConstraint.Comparable, e));

                return false;

            case TypeVariableConstraint.Appendable:
                return type is InferredType.StringType or InferredType.ListType;

            case TypeVariableConstraint.CompAppend:
                if (type is InferredType.StringType)
                    return true;

                if (type is InferredType.ListType caList)
                    return ConstraintAcceptsType(TypeVariableConstraint.Comparable, caList.ElementType);

                return false;

            default:
                return false;
        }
    }

    private static string ConstraintName(TypeVariableConstraint c) =>
        c switch
        {
            TypeVariableConstraint.Number => "number",
            TypeVariableConstraint.Comparable => "comparable",
            TypeVariableConstraint.Appendable => "appendable",
            TypeVariableConstraint.CompAppend => "compappend",

            _ =>
            "any",
        };

    private static Result<string, InferredType> TryUnifyClosedRecords(
        InferredType.RecordType r1,
        InferredType.RecordType r2)
    {
        if (r1.Fields.Count != r2.Fields.Count)
        {
            return
                $"Cannot unify closed record with fields {{{string.Join(", ", r1.Fields.Select(f => f.FieldName))}}} and closed record with fields {{{string.Join(", ", r2.Fields.Select(f => f.FieldName))}}}: different field sets.";
        }

        var r2ByName = r2.Fields.ToDictionary(f => f.FieldName, f => f.FieldType);
        var unifiedFields = new List<(string FieldName, InferredType FieldType)>(r1.Fields.Count);

        foreach (var (name, type) in r1.Fields)
        {
            if (!r2ByName.TryGetValue(name, out var otherType))
            {
                return $"Cannot unify closed records: field '{name}' is missing in the other record.";
            }

            var fieldResult = TryUnify(type, otherType);

            if (fieldResult is Result<string, InferredType>.Err fieldErr)
                return $"In record field '{name}': {fieldErr.Value}";

            if (fieldResult is Result<string, InferredType>.Ok fieldOk)
                unifiedFields.Add((name, fieldOk.Value));
        }

        unifiedFields.Sort((a, b) => string.CompareOrdinal(a.FieldName, b.FieldName));

        return new InferredType.RecordType(unifiedFields);
    }

    private static Result<string, InferredType> TryUnifyOpenWithClosed(
        InferredType.OpenRecordType open,
        InferredType.RecordType closed)
    {
        var closedByName = closed.Fields.ToDictionary(f => f.FieldName, f => f.FieldType);
        var openByName = open.KnownFields.ToDictionary(f => f.FieldName, f => f.FieldType);

        // Every known field of the open record must exist in the closed record (with unifying type).
        foreach (var (name, openType) in open.KnownFields)
        {
            if (!closedByName.TryGetValue(name, out var closedType))
            {
                return $"Cannot unify open record requiring field '{name}' with closed record that lacks it.";
            }

            var fieldResult = TryUnify(openType, closedType);

            if (fieldResult is Result<string, InferredType>.Err fieldErr)
                return $"In record field '{name}': {fieldErr.Value}";
        }

        // Result is the closed record (with unified field types where they overlapped).
        var unifiedFields = new List<(string FieldName, InferredType FieldType)>(closed.Fields.Count);

        foreach (var (name, type) in closed.Fields)
        {
            if (openByName.TryGetValue(name, out var openType))
            {
                var fieldResult = TryUnify(openType, type);

                if (fieldResult is Result<string, InferredType>.Ok fieldOk)
                    unifiedFields.Add((name, fieldOk.Value));

                else
                    unifiedFields.Add((name, type));
            }
            else
            {
                unifiedFields.Add((name, type));
            }
        }

        unifiedFields.Sort((a, b) => string.CompareOrdinal(a.FieldName, b.FieldName));

        return new InferredType.RecordType(unifiedFields);
    }

    private static Result<string, InferredType> TryUnifyOpenRecords(
        InferredType.OpenRecordType a,
        InferredType.OpenRecordType b)
    {
        var merged = new Dictionary<string, InferredType>();

        foreach (var (name, type) in a.KnownFields)
        {
            merged[name] = type;
        }

        foreach (var (name, type) in b.KnownFields)
        {
            if (merged.TryGetValue(name, out var existing))
            {
                var fieldResult = TryUnify(existing, type);

                if (fieldResult is Result<string, InferredType>.Err fieldErr)
                    return $"In record field '{name}': {fieldErr.Value}";

                if (fieldResult is Result<string, InferredType>.Ok fieldOk)
                    merged[name] = fieldOk.Value;
            }
            else
            {
                merged[name] = type;
            }
        }

        // If both open records share an extension variable, keep it; otherwise pick the first.
        var extVar = a.ExtensionVariable == b.ExtensionVariable ? a.ExtensionVariable : a.ExtensionVariable;

        var fields =
            merged
            .Select(kvp => (kvp.Key, kvp.Value))
            .OrderBy(t => t.Key, StringComparer.Ordinal)
            .ToList();

        return new InferredType.OpenRecordType(extVar, fields);
    }

    /// <summary>
    /// Returns a short, human-readable description of an inferred type, primarily for use in
    /// unification error messages.
    /// </summary>
    private static string DescribeType(InferredType type) =>
        type switch
        {
            InferredType.IntType => "Int",
            InferredType.FloatType => "Float",
            InferredType.StringType => "String",
            InferredType.CharType => "Char",
            InferredType.BoolType => "Bool",
            InferredType.NumberType => "number",
            InferredType.ListType lt => "List " + DescribeType(lt.ElementType),
            InferredType.TupleType tt => "(" + string.Join(", ", tt.ElementTypes.Select(DescribeType)) + ")",

            InferredType.RecordType rt =>
            "{ " + string.Join(", ", rt.Fields.Select(f => f.FieldName + " : " + DescribeType(f.FieldType))) + " }",

            InferredType.OpenRecordType ort =>
            "{ " + ort.ExtensionVariable + " | " +
            string.Join(", ", ort.KnownFields.Select(f => f.FieldName + " : " + DescribeType(f.FieldType))) +
            " }",

            InferredType.FunctionType ft => DescribeType(ft.ArgumentType) + " -> " + DescribeType(ft.ReturnType),

            InferredType.ChoiceType ct =>
            (ct.ModuleName.Count > 0 ? string.Join(".", ct.ModuleName) + "." : "") + ct.TypeName +
            (ct.TypeArguments.Count > 0 ? " " + string.Join(" ", ct.TypeArguments.Select(DescribeType)) : ""),

            InferredType.TypeVariable tv =>
            tv.Constraint == TypeVariableConstraint.None ? tv.Name : ConstraintName(tv.Constraint),

            InferredType.UnknownType => "?",

            _ =>
            type.ToString() ?? "?",
        };

    /// <summary>
    /// Collects substitutions for type variables by matching an expected type against an actual type.
    /// For example, if expected is `TypeVariable("a")` and actual is `StringType`, adds `a -> String` to substitutions.
    /// </summary>
    private static void CollectTypeVariableSubstitutions(
        InferredType expected,
        InferredType actual,
        Dictionary<string, InferredType> substitutions)
    {
        if (expected is InferredType.TypeVariable typeVar)
        {
            // If we haven't seen this type variable yet, or if we can unify with the existing substitution
            if (!substitutions.TryGetValue(typeVar.Name, out var existingType))
            {
                substitutions[typeVar.Name] = actual;
            }
            else
            {
                // Unify with existing substitution
                substitutions[typeVar.Name] = UnifyTypes(existingType, actual);
            }

            return;
        }

        // Recursively match nested types
        switch ((expected, actual))
        {
            case (InferredType.ListType expList, InferredType.ListType actList):
                CollectTypeVariableSubstitutions(expList.ElementType, actList.ElementType, substitutions);
                break;

            case (InferredType.FunctionType expFunc, InferredType.FunctionType actFunc):
                CollectTypeVariableSubstitutions(expFunc.ArgumentType, actFunc.ArgumentType, substitutions);
                CollectTypeVariableSubstitutions(expFunc.ReturnType, actFunc.ReturnType, substitutions);
                break;

            case (InferredType.TupleType expTuple, InferredType.TupleType actTuple)
            when expTuple.ElementTypes.Count == actTuple.ElementTypes.Count:

                for (var i = 0; i < expTuple.ElementTypes.Count; i++)
                {
                    CollectTypeVariableSubstitutions(expTuple.ElementTypes[i], actTuple.ElementTypes[i], substitutions);
                }

                break;

            case (InferredType.ChoiceType expChoice, InferredType.ChoiceType actChoice)
            when expChoice.TypeName == actChoice.TypeName &&
                     expChoice.TypeArguments.Count == actChoice.TypeArguments.Count:

                for (var i = 0; i < expChoice.TypeArguments.Count; i++)
                {
                    CollectTypeVariableSubstitutions(
                        expChoice.TypeArguments[i],
                        actChoice.TypeArguments[i],
                        substitutions);
                }

                break;
        }
    }

    /// <summary>
    /// Applies type variable substitutions to a type, replacing type variables with their concrete types.
    /// </summary>
    private static InferredType ApplyTypeSubstitutions(
        InferredType type,
        IReadOnlyDictionary<string, InferredType> substitutions)
    {
        if (substitutions.Count is 0)
            return type;

        return type switch
        {
            InferredType.TypeVariable typeVar when substitutions.TryGetValue(typeVar.Name, out var subst) =>
            subst,

            InferredType.ListType listType =>
            new InferredType.ListType(ApplyTypeSubstitutions(listType.ElementType, substitutions)),

            InferredType.FunctionType funcType =>
            new InferredType.FunctionType(
                ApplyTypeSubstitutions(funcType.ArgumentType, substitutions),
                ApplyTypeSubstitutions(funcType.ReturnType, substitutions)),

            InferredType.TupleType tupleType =>
            new InferredType.TupleType(
                [.. tupleType.ElementTypes.Select(et => ApplyTypeSubstitutions(et, substitutions))]),

            InferredType.ChoiceType choiceType =>
            new InferredType.ChoiceType(
                choiceType.ModuleName,
                choiceType.TypeName,
                [.. choiceType.TypeArguments.Select(ta => ApplyTypeSubstitutions(ta, substitutions))]),

            InferredType.RecordType recordType =>
            new InferredType.RecordType(
                recordType.Fields
                .Select(f => (f.FieldName, ApplyTypeSubstitutions(f.FieldType, substitutions))).ToList()),

            InferredType.OpenRecordType openRecord =>
            ApplyTypeSubstitutionsToOpenRecord(openRecord, substitutions),

            _ =>
            type
        };
    }

    internal static IReadOnlyList<InferredType> SpecializeTypesFromArguments(
        IReadOnlyList<InferredType> expectedTypes,
        IReadOnlyList<InferredType> actualTypes)
    {
        var substitutions = new Dictionary<string, InferredType>();

        for (var index = 0; index < expectedTypes.Count && index < actualTypes.Count; index++)
        {
            if (actualTypes[index] is not InferredType.UnknownType)
            {
                CollectTypeVariableSubstitutions(
                    expectedTypes[index],
                    actualTypes[index],
                    substitutions);
            }
        }

        return
            [
            .. expectedTypes.Select(
                expectedType => ApplyTypeSubstitutions(expectedType, substitutions))
            ];
    }

    internal static IReadOnlyList<InferredType> SpecializeTypesFromMatch(
        InferredType expectedType,
        InferredType actualType,
        IReadOnlyList<InferredType> typesToSpecialize)
    {
        var substitutions = new Dictionary<string, InferredType>();
        CollectTypeVariableSubstitutions(expectedType, actualType, substitutions);

        return
            [
            .. typesToSpecialize.Select(
                typeToSpecialize =>
                ApplyTypeSubstitutions(typeToSpecialize, substitutions))
            ];
    }

    /// <summary>
    /// Substitutes inside an open record. Substituting on the extension variable itself is
    /// supported in two cases:
    /// <list type="bullet">
    /// <item>If the extension is replaced by a closed record, this open record collapses to a
    /// closed record carrying the union of the open's known fields and the substitute's fields
    /// (with overlapping field types unified).</item>
    /// <item>If the extension is replaced by another open record, the two are merged.</item>
    /// </list>
    /// Any unification conflict during this collapse is silently ignored (the open record's
    /// own field type wins), matching the behavior of the legacy <c>UnifyTypes</c>.
    /// </summary>
    private static InferredType ApplyTypeSubstitutionsToOpenRecord(
        InferredType.OpenRecordType openRecord,
        IReadOnlyDictionary<string, InferredType> substitutions)
    {
        var substitutedFields =
            openRecord.KnownFields
            .Select(f => (f.FieldName, ApplyTypeSubstitutions(f.FieldType, substitutions)))
            .ToList();

        if (!substitutions.TryGetValue(openRecord.ExtensionVariable, out var extSubst))
        {
            return new InferredType.OpenRecordType(openRecord.ExtensionVariable, substitutedFields);
        }

        // Substituting the row variable closes (or extends) the record.
        if (extSubst is InferredType.RecordType closedSubst)
        {
            var merged = new Dictionary<string, InferredType>();

            foreach (var (name, type) in closedSubst.Fields)
                merged[name] = type;

            foreach (var (name, type) in substitutedFields)
            {
                if (merged.TryGetValue(name, out var existing))
                {
                    merged[name] = UnifyTypes(existing, type);
                }
                else
                {
                    merged[name] = type;
                }
            }

            var fields =
                merged
                .Select(kvp => (kvp.Key, kvp.Value))
                .OrderBy(t => t.Key, StringComparer.Ordinal)
                .ToList();

            return new InferredType.RecordType(fields);
        }

        if (extSubst is InferredType.OpenRecordType openSubst)
        {
            var merged = new Dictionary<string, InferredType>();

            foreach (var (name, type) in openSubst.KnownFields)
                merged[name] = type;

            foreach (var (name, type) in substitutedFields)
            {
                if (merged.TryGetValue(name, out var existing))
                {
                    merged[name] = UnifyTypes(existing, type);
                }
                else
                {
                    merged[name] = type;
                }
            }

            var fields =
                merged
                .Select(kvp => (kvp.Key, kvp.Value))
                .OrderBy(t => t.Key, StringComparer.Ordinal)
                .ToList();

            return new InferredType.OpenRecordType(openSubst.ExtensionVariable, fields);
        }

        // Substituting the row variable with anything else (e.g. a non-record) is meaningless
        // for record extension; keep the open record as-is.
        return new InferredType.OpenRecordType(openRecord.ExtensionVariable, substitutedFields);
    }

    /// <summary>
    /// Specializes a numeric function result type based on actual argument types.
    /// When a function has `NumberType` as its return type (polymorphic), we examine
    /// the actual argument types to determine if we can specialize to `Int` or `Float`.
    /// This is used after canonicalization when operator applications become function applications.
    /// </summary>
    private static InferredType SpecializeNumericFunctionResultType(
        IReadOnlyList<InferredType> functionTypeList,
        IReadOnlyList<InferredType> actualArgTypes,
        int appliedArgCount,
        int totalArgCount)
    {
        var resultType = functionTypeList[^1];

        // Only specialize if the result type is polymorphic numeric (NumberType)
        if (resultType is not InferredType.NumberType)
        {
            if (appliedArgCount >= totalArgCount)
            {
                return resultType;
            }
            else
            {
                // Partial application - build a function type from remaining types
                var remainingTypes = functionTypeList.Skip(appliedArgCount).ToList();

                return BuildFunctionTypeFromList(remainingTypes);
            }
        }

        // Check if any of the actual arguments is a concrete Int or Float type
        foreach (var argType in actualArgTypes)
        {
            if (argType is InferredType.IntType)
            {
                return BuildSpecializedResultType(functionTypeList, appliedArgCount, totalArgCount, s_intType);
            }

            if (argType is InferredType.FloatType)
            {
                return BuildSpecializedResultType(functionTypeList, appliedArgCount, totalArgCount, s_floatType);
            }
        }

        // No concrete type found - return the polymorphic result
        if (appliedArgCount >= totalArgCount)
        {
            return resultType;
        }
        else
        {
            var remainingTypes = functionTypeList.Skip(appliedArgCount).ToList();
            return BuildFunctionTypeFromList(remainingTypes);
        }
    }

    /// <summary>
    /// Builds the specialized result type for a numeric function application.
    /// For full application, returns the specialized type directly.
    /// For partial application, builds a function type with NumberType replaced by the specialized type.
    /// </summary>
    private static InferredType BuildSpecializedResultType(
        IReadOnlyList<InferredType> functionTypeList,
        int appliedArgCount,
        int totalArgCount,
        InferredType specializedType)
    {
        if (appliedArgCount >= totalArgCount)
        {
            return specializedType;
        }

        // Partial application - build a function type with specialized types
        var remainingTypes = new List<InferredType>();

        for (var i = appliedArgCount; i < functionTypeList.Count; i++)
        {
            // Replace NumberType with the specialized type in remaining types
            remainingTypes.Add(functionTypeList[i] is InferredType.NumberType ? specializedType : functionTypeList[i]);
        }

        return BuildFunctionTypeFromList(remainingTypes);
    }

    /// <summary>
    /// Builds a constraint for the "other operand" of a <c>++</c> when one operand is a list literal.
    /// Returns <c>List a</c> with a free element type variable so that unification will succeed
    /// against any concrete list type carried by the other operand.
    /// </summary>
    private static InferredType BuildListTypeConstraintFromListExpr(Expression.ListExpr listExpr)
    {
        // We don't reach into the elements here; the goal is only to record the
        // "operand must be a list" constraint. Unifying ListType(unknown) with a more
        // specific ListType(T) yields ListType(T), which is what we want.
        _ = listExpr;
        return new InferredType.ListType(s_unknownType);
    }

    /// <summary>
    /// Describes type constraints for an infix operator.
    /// </summary>
    private record OperatorTypeConstraints(
        InferredType? ResultType = null,
        InferredType? LeftOperandType = null,
        InferredType? RightOperandType = null);

    /// <summary>
    /// Maps operators to their type constraints.
    /// </summary>
    private static readonly Dictionary<string, OperatorTypeConstraints> s_operatorConstraints =
        new()
        {
            // Integer division forces Int type
            ["//"] = new(ResultType: s_intType, LeftOperandType: s_intType, RightOperandType: s_intType),

            // Float division forces Float type
            ["/"] = new(ResultType: s_floatType, LeftOperandType: s_floatType, RightOperandType: s_floatType),

            // Comparison operators force Bool result
            ["=="] = new(ResultType: s_boolType),
            ["/="] = new(ResultType: s_boolType),
            ["<"] = new(ResultType: s_boolType),
            [">"] = new(ResultType: s_boolType),
            ["<="] = new(ResultType: s_boolType),
            [">="] = new(ResultType: s_boolType),

            // Logical operators force Bool on everything
            ["&&"] = new(ResultType: s_boolType, LeftOperandType: s_boolType, RightOperandType: s_boolType),
            ["||"] = new(ResultType: s_boolType, LeftOperandType: s_boolType, RightOperandType: s_boolType),

            // String / list concatenation: both operands must be appendable (String or List a),
            // and the result is the same appendable. Result type is left null so operand-driven
            // specialization in InferOperatorApplicationType can pick String or List a from a
            // concrete operand.
            ["++"] = new(LeftOperandType: s_appendableTypeVar, RightOperandType: s_appendableTypeVar),
        };

    /// <summary>
    /// Converts an Elm type annotation to an inferred type.
    /// </summary>
    public static InferredType TypeAnnotationToInferredType(TypeAnnotation typeAnnotation)
    {
        if (typeAnnotation is TypeAnnotation.Typed typed)
        {
            var moduleName = typed.ModuleName;
            var name = typed.Name;

            if (typed.TypeArguments.Count is 0)
            {
                if (moduleName.Count is 0)
                {
                    switch (name)
                    {
                        case "Int":
                            return s_intType;

                        case "String":
                            return s_stringType;

                        case "Char":
                            return s_charType;

                        case "Bool":
                            return s_boolType;

                        case "Float":
                            return s_floatType;
                    }
                }

                if (moduleName.Count is 1 && moduleName[0] is "Basics")
                {
                    switch (name)
                    {
                        case "Int":
                            return s_intType;

                        case "Bool":
                            return s_boolType;

                        case "Float":
                            return s_floatType;
                    }
                }

                if (moduleName.Count is 1 && moduleName[0] is "String" &&
                    name is "String")
                {
                    return s_stringType;
                }

                if (moduleName.Count is 1 && moduleName[0] is "Char" &&
                    name is "Char")
                {
                    return s_charType;

                }
            }

            // Handle List type specially
            if (name is "List" && (moduleName.Count is 0 || moduleName is ["List"]) && typed.TypeArguments.Count is 1)
            {
                var elementType = TypeAnnotationToInferredType(typed.TypeArguments[0]);
                return new InferredType.ListType(elementType);
            }

            // Handle choice types (including those with type arguments)
            var typeArguments =
                typed.TypeArguments
                .Select(arg => TypeAnnotationToInferredType(arg))
                .ToList();

            return new InferredType.ChoiceType([.. moduleName], name, typeArguments);
        }

        // Handle tuple type annotations
        if (typeAnnotation is TypeAnnotation.Tupled tupled)
        {
            // A single-element "tuple" represents a parenthesized type annotation
            // (e.g. `(Int -> Int)`), not an actual tuple. Unwrap it to the inner type.
            if (tupled.TypeAnnotations.Count is 1)
            {
                return TypeAnnotationToInferredType(tupled.TypeAnnotations[0]);
            }

            var elementTypes = new List<InferredType>();

            foreach (var elementNode in tupled.TypeAnnotations)
            {
                elementTypes.Add(TypeAnnotationToInferredType(elementNode));
            }

            return new InferredType.TupleType(elementTypes);
        }

        // Handle record type annotations
        if (typeAnnotation is TypeAnnotation.Record recordType)
        {
            // Extract field names and types, sorted alphabetically (as Elm records are stored)
            var fields =
                recordType.RecordDefinition.Fields
                .Select(f => (f.FieldName, TypeAnnotationToInferredType(f.FieldType)))
                .OrderBy(f => f.FieldName, StringComparer.Ordinal)
                .ToList();

            return new InferredType.RecordType(fields);
        }

        if (typeAnnotation is TypeAnnotation.GenericRecord genericRecordType)
        {
            var fields =
                genericRecordType.RecordDefinition.Fields
                .Select(f => (f.FieldName, TypeAnnotationToInferredType(f.FieldType)))
                .OrderBy(f => f.FieldName, StringComparer.Ordinal)
                .ToList();

            return new InferredType.OpenRecordType(genericRecordType.GenericName, fields);
        }

        // Handle function type annotations
        if (typeAnnotation is TypeAnnotation.FunctionTypeAnnotation funcType)
        {
            var argType =
                TypeAnnotationToInferredType(funcType.ArgumentType);

            var returnType =
                TypeAnnotationToInferredType(funcType.ReturnType);

            return new InferredType.FunctionType(argType, returnType);
        }

        // Handle generic type (type variable like 'a', 'b', etc.)
        if (typeAnnotation is TypeAnnotation.GenericType genericType)
        {
            return new InferredType.TypeVariable(genericType.Name);
        }

        return s_unknownType;
    }

    /// <summary>
    /// Extracts the return type from a function's type signature.
    /// For a function like `alfa : List a -> Int`, this returns Int.
    /// </summary>
    /// <param name="function">The function structure containing the signature.</param>
    /// <returns>The inferred return type, or UnknownType if not determinable.</returns>
    public static InferredType GetFunctionReturnType(FunctionStruct function)
    {
        if (function.Signature is not { } signature)
        {
            return s_unknownType;
        }

        var typeAnnotation = signature.TypeAnnotation;
        var paramCount = function.Declaration.Arguments.Count;

        // Walk through the function type annotation to find the return type
        var currentType = typeAnnotation;

        for (var i = 0; i < paramCount; i++)
        {
            if (currentType is TypeAnnotation.FunctionTypeAnnotation funcType)
            {
                currentType = funcType.ReturnType;
            }
            else
            {
                // Not enough function arrows for the parameters
                return s_unknownType;
            }
        }

        // currentType is now the return type
        return TypeAnnotationToInferredType(currentType);
    }

    /// <summary>
    /// Extracts the return type from a function declaration.
    /// </summary>
    /// <param name="declaration">The function declaration.</param>
    /// <returns>The inferred return type, or UnknownType if not determinable.</returns>
    public static InferredType GetFunctionReturnType(Declaration.FunctionDeclaration declaration)
    {
        return GetFunctionReturnType(declaration.Function);
    }

    /// <summary>
    /// Extracts the parameter types from a function's type signature.
    /// For a function like `alfa : Int -> String -> Bool`, this returns [Int, String].
    /// </summary>
    /// <param name="function">The function structure containing the signature.</param>
    /// <returns>List of parameter types, or empty list if not determinable.</returns>
    public static IReadOnlyList<InferredType> GetFunctionParameterTypes(FunctionStruct function)
    {
        if (function.Signature is not { } signature)
        {
            return [];
        }

        var typeAnnotation = signature.TypeAnnotation;
        var paramCount = function.Declaration.Arguments.Count;

        var parameterTypes = new List<InferredType>();

        // Walk through the function type annotation to extract parameter types
        var currentType = typeAnnotation;

        for (var i = 0; i < paramCount; i++)
        {
            if (currentType is TypeAnnotation.FunctionTypeAnnotation funcType)
            {
                parameterTypes.Add(TypeAnnotationToInferredType(funcType.ArgumentType));
                currentType = funcType.ReturnType;
            }
            else
            {
                // Not enough function arrows for the parameters
                break;
            }
        }

        return parameterTypes;
    }

    /// <summary>
    /// Extracts the parameter types from a function declaration.
    /// </summary>
    /// <param name="declaration">The function declaration.</param>
    /// <returns>List of parameter types, or empty list if not determinable.</returns>
    public static IReadOnlyList<InferredType> GetFunctionParameterTypes(
        Declaration.FunctionDeclaration declaration)
    {
        return GetFunctionParameterTypes(declaration.Function);
    }

    /// <summary>
    /// Builds an inferred function type from a function's explicit signature when the annotated parameter and return types can be recovered.
    /// </summary>
    public static InferredType? BuildFunctionTypeFromSignatureOrNull(
        FunctionStruct function)
    {
        if (function.Signature is null)
        {
            return null;
        }

        var returnType = GetFunctionReturnType(function);

        if (returnType is InferredType.UnknownType)
        {
            return null;
        }

        var annotatedParameterTypes = GetFunctionParameterTypes(function);

        var parameterTypesByName = ImmutableDictionary.CreateBuilder<string, InferredType>();

        for (var i = 0; i < annotatedParameterTypes.Count && i < function.Declaration.Arguments.Count; i++)
        {
            if (function.Declaration.Arguments[i] is Pattern.VarPattern varPattern)
            {
                parameterTypesByName[varPattern.Name] = annotatedParameterTypes[i];
            }
        }

        return
            BuildFunctionType(
                function.Declaration.Arguments,
                parameterTypesByName.ToImmutable(),
                returnType);
    }

    /// <summary>
    /// Infers the type of an Elm expression based on its structure and operands.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="parameterNames">Map of parameter names to their indices.</param>
    /// <param name="parameterTypes">Map of parameter names to their types from type annotations.</param>
    /// <param name="localBindingTypes">Map of local binding names to their types.</param>
    /// <returns>The inferred type of the expression.</returns>
    public static InferredType InferExpressionType(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> parameterTypes,
        IReadOnlyDictionary<string, InferredType>? localBindingTypes = null) =>
        InferExpressionType(expression, parameterNames, parameterTypes, localBindingTypes, null, null);

    /// <summary>
    /// Infers the type of an Elm expression based on its structure, operands, and context.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="parameterNames">Map of parameter names to their indices.</param>
    /// <param name="parameterTypes">Map of parameter names to their types from type annotations.</param>
    /// <param name="localBindingTypes">Map of local binding names to their types.</param>
    /// <param name="currentModuleName">The current module name for resolving unqualified function references.</param>
    /// <param name="functionTypes">Map of qualified function names to their return and parameter types.</param>
    /// <returns>The inferred type of the expression.</returns>
    public static InferredType InferExpressionType(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> parameterTypes,
        IReadOnlyDictionary<string, InferredType>? localBindingTypes,
        string? currentModuleName,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo>? functionTypes)
    {
        // Integer literal - in Elm, this has type "number" (polymorphic), not forced to Int
        if (expression is Expression.IntegerLiteral)
        {
            return s_numberType;
        }

        // Float literal
        if (expression is Expression.FloatLiteral)
        {
            return s_floatType;
        }

        // Negation preserves numeric type
        if (expression is Expression.Negation negation)
        {
            var innerType =
                InferExpressionType(
                    negation.Expression,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            return
                innerType switch
                {
                    InferredType.IntType => s_intType,
                    InferredType.FloatType => s_floatType,
                    InferredType.NumberType => s_numberType,
                    InferredType.UnknownType => s_numberType,
                    InferredType.TypeVariable => s_numberType,

                    _ =>
                    innerType
                };
        }

        // String literal
        if (expression is Expression.StringLiteral)
        {
            return s_stringType;
        }

        // Char literal
        if (expression is Expression.CharLiteral)
        {
            return s_charType;
        }

        // Boolean values
        if (expression is Expression.Identifier funcOrValue &&
            funcOrValue.QualifiedName.Namespaces.Count is 0 &&
            (funcOrValue.QualifiedName.DeclName is "True" || funcOrValue.QualifiedName.DeclName is "False"))
        {
            return s_boolType;
        }

        // Local binding reference - look up the type from local binding types
        // Check local bindings FIRST because they may shadow parameters or have more precise types
        if (expression is Expression.Identifier localRef &&
            localRef.QualifiedName.Namespaces.Count is 0 &&
            localBindingTypes is not null &&
            localBindingTypes.TryGetValue(localRef.QualifiedName.DeclName, out var localType))
        {
            return localType;
        }

        // Parameter reference - look up the type from annotations
        if (expression is Expression.Identifier paramRef &&
            paramRef.QualifiedName.Namespaces.Count is 0 &&
            parameterTypes.TryGetValue(paramRef.QualifiedName.DeclName, out var paramType))
        {
            return paramType;
        }

        // Function or constructor reference - look up type from function signatures
        // This handles cases like `ChoiceD` which should return `Bool -> Beta`
        if (expression is Expression.Identifier funcOrValueRef &&
            functionTypes is not null)
        {
            var qualifiedFuncName =
                ResolveDeclQualifiedName(
                    funcOrValueRef.QualifiedName.Namespaces,
                    funcOrValueRef.QualifiedName.DeclName,
                    currentModuleName);

            if (functionTypes.TryGetValue(qualifiedFuncName, out var functionTypeInfo))
            {
                return
                    BuildFunctionTypeFromList(
                        [.. functionTypeInfo.ParameterTypes, functionTypeInfo.ReturnType]);
            }
        }

        // Operator application - infer from operands
        if (expression is Expression.OperatorApplication operatorApp)
        {
            return
                InferOperatorApplicationType(
                    operatorApp,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);
        }

        // Tuple expression - infer type from element types
        if (expression is Expression.TupledExpression tupledExpr)
        {
            var elementTypes = new List<InferredType>();

            foreach (var elem in tupledExpr.Elements)
            {
                elementTypes.Add(
                    InferExpressionType(
                        elem,
                        parameterNames,
                        parameterTypes,
                        localBindingTypes,
                        currentModuleName,
                        functionTypes));
            }

            return new InferredType.TupleType(elementTypes);
        }

        // Function application - infer from the function's return type
        if (expression is Expression.Application application &&
            application.Arguments.Count >= 1)
        {
            // Check if the first argument is a FunctionOrValue
            if (application.Function is Expression.Identifier funcRef)
            {
                if (funcRef.QualifiedName.Namespaces.Count is 0 &&
                    (parameterNames.ContainsKey(funcRef.QualifiedName.DeclName) ||
                    localBindingTypes?.ContainsKey(funcRef.QualifiedName.DeclName) is true))
                {
                    return s_unknownType;
                }

                if (funcRef.QualifiedName.Namespaces is ["Pine_builtin"])
                {
                    InferredType? builtinResultType =
                        funcRef.QualifiedName.DeclName switch
                        {
                            "int_add" or "int_mul" =>
                            s_intType,

                            "equal" =>
                            s_boolType,

                            _ =>
                            null
                        };

                    if (builtinResultType is not null)
                        return builtinResultType;
                }

                // Check if this is a qualified Basics module function with known return type
                // Only use core library type info for qualified references (e.g., Basics.modBy)
                // Unqualified references could be shadowed by local parameters, so canonicalization
                // must resolve them first
                if (funcRef.QualifiedName.Namespaces.Count is 1 && funcRef.QualifiedName.Namespaces[0] is "Basics")
                {
                    if (CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(funcRef.QualifiedName.DeclName) is
                        { } basicsFuncInfo &&
                        basicsFuncInfo.FunctionType.Count > 0)
                    {
                        // FunctionType contains [arg1Type, arg2Type, ..., returnType]
                        // We need to compute the result type after applying the given arguments
                        var appliedArgCount = application.Arguments.Count; // Exclude the function itself

                        var functionTypeSignature = basicsFuncInfo.FunctionType;
                        var totalArgCount = functionTypeSignature.Count - 1; // Last element is return type

                        // Infer actual argument types to specialize polymorphic (NumberType) results
                        var actualArgTypes = new List<InferredType>();

                        for (var i = 0; i < appliedArgCount && i < totalArgCount; i++)
                        {
                            var argExpr = application.Arguments[i];

                            actualArgTypes.Add(
                                InferExpressionType(
                                    argExpr,
                                    parameterNames,
                                    parameterTypes,
                                    localBindingTypes,
                                    currentModuleName,
                                    functionTypes));
                        }

                        return
                            SpecializeNumericFunctionResultType(
                                functionTypeSignature,
                                actualArgTypes,
                                appliedArgCount,
                                totalArgCount);
                    }
                }

                var qualifiedName =
                    ResolveDeclQualifiedName(
                        funcRef.QualifiedName.Namespaces,
                        funcRef.QualifiedName.DeclName,
                        currentModuleName);

                // Look up the function type
                // After canonicalization, all references should be fully qualified
                if (functionTypes is not null && functionTypes.TryGetValue(qualifiedName, out var functionTypeInfo))
                {
                    // Build a substitution map from type variables to concrete types
                    var substitution = new Dictionary<string, InferredType>();

                    var resultType =
                        BuildFunctionTypeFromList(
                            [.. functionTypeInfo.ParameterTypes, functionTypeInfo.ReturnType]);

                    foreach (var argExpr in application.Arguments)
                    {
                        if (resultType is not InferredType.FunctionType functionType)
                        {
                            return s_unknownType;
                        }

                        var actualArgType =
                            InferExpressionType(
                                argExpr,
                                parameterNames,
                                parameterTypes,
                                localBindingTypes,
                                currentModuleName,
                                functionTypes);

                        if (actualArgType is not InferredType.UnknownType)
                        {
                            CollectTypeVariableSubstitutions(
                                functionType.ArgumentType,
                                actualArgType,
                                substitution);
                        }

                        resultType = functionType.ReturnType;
                    }

                    return ApplyTypeSubstitutions(resultType, substitution);
                }
            }
            // Check if the first argument is a PrefixOperator (e.g., (+), (-), (*), (//))
            else if (application.Function is Expression.PrefixOperator prefixOp)
            {
                // Map the operator to a function name and get its type info
                if (CoreLibraryModule.CoreBasics.OperatorToFunctionName(prefixOp.Operator) is { } funcName)
                {
                    if (CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(funcName) is { } basicsFuncInfo &&
                        basicsFuncInfo.FunctionType.Count > 0)
                    {
                        // FunctionType contains [arg1Type, arg2Type, ..., returnType]
                        var appliedArgCount = application.Arguments.Count; // Exclude the operator itself

                        var functionTypeSignature = basicsFuncInfo.FunctionType;
                        var totalArgCount = functionTypeSignature.Count - 1;

                        // Infer actual argument types to specialize polymorphic (NumberType) results
                        var actualArgTypes = new List<InferredType>();

                        for (var i = 0; i < appliedArgCount && i < totalArgCount; i++)
                        {
                            var argExpr = application.Arguments[i];

                            actualArgTypes.Add(
                                InferExpressionType(
                                    argExpr,
                                    parameterNames,
                                    parameterTypes,
                                    localBindingTypes,
                                    currentModuleName,
                                    functionTypes));
                        }

                        return
                            SpecializeNumericFunctionResultType(
                                functionTypeSignature,
                                actualArgTypes,
                                appliedArgCount,
                                totalArgCount);
                    }
                }
            }
        }

        // Record expression - infer type from field names and values
        if (expression is Expression.RecordExpr recordExpr)
        {
            var fields = new List<(string FieldName, InferredType FieldType)>();

            foreach (var field in recordExpr.Fields)
            {
                var fieldName = field.FieldName;

                var fieldType =
                    InferExpressionType(
                        field.Value,
                        parameterNames,
                        parameterTypes,
                        localBindingTypes,
                        currentModuleName,
                        functionTypes);

                fields.Add((fieldName, fieldType));
            }
            // Sort fields alphabetically by field name
            fields.Sort((a, b) => string.Compare(a.FieldName, b.FieldName, StringComparison.Ordinal));

            return new InferredType.RecordType(fields);
        }

        // Let expression - infer types for local bindings and then the body
        if (expression is Expression.LetExpression letExpr)
        {
            var extendedLocalBindings =
                InferLetExpressionLocalBindingTypes(
                    letExpr,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            // The type of the let expression is the type of its body
            return
                InferExpressionType(
                    letExpr.Expression,
                    parameterNames,
                    parameterTypes,
                    extendedLocalBindings,
                    currentModuleName,
                    functionTypes);
        }

        // List expression - infer type from element types
        if (expression is Expression.ListExpr listExpr)
        {
            if (listExpr.Elements.Count is 0)
            {
                // Empty list - cannot determine element type
                return s_unknownType;
            }

            // Infer type from first element
            var firstElementType =
                InferExpressionType(
                    listExpr.Elements[0],
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            return new InferredType.ListType(firstElementType);
        }

        // If-block expression - unify types from all branches
        if (expression is Expression.IfBlock ifBlock)
        {
            var thenType =
                InferExpressionType(
                    ifBlock.ThenBlock,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            var elseType =
                InferExpressionType(
                    ifBlock.ElseBlock,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            // Unify types: If one branch is more specific (e.g., Int vs number), use the more specific type
            return UnifyTypes(thenType, elseType);
        }

        // Case expression - unify types from all case arm expressions
        if (expression is Expression.CaseExpression caseExpr)
        {
            if (caseExpr.Cases.Count is 0)
            {
                return s_unknownType;
            }

            var matchedType =
                InferExpressionType(
                    caseExpr.Expression,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            InferredType InferArmType(Case arm)
            {
                var bindings = localBindingTypes?.ToImmutableDictionary() ?? [];

                foreach (var name in SyntaxAnalysis.CollectNamesBoundByPattern(arm.Pattern))
                    bindings = bindings.SetItem(name, s_unknownType);

                bindings =
                    ExtractPatternBindingTypesFromInferredWithChoiceTagTypes(
                        arm.Pattern,
                        matchedType,
                        bindings,
                        functionTypes);

                return
                    InferExpressionType(
                        arm.Expression,
                        parameterNames,
                        parameterTypes,
                        bindings,
                        currentModuleName,
                        functionTypes);
            }

            var unifiedType = InferArmType(caseExpr.Cases[0]);

            // Unify with remaining case arm types
            for (var i = 1; i < caseExpr.Cases.Count; i++)
            {
                var armType = InferArmType(caseExpr.Cases[i]);

                unifiedType = UnifyTypes(unifiedType, armType);
            }

            return unifiedType;
        }

        // Prefix operator used as a standalone expression (e.g., (::), (+), (//)).
        // These are function values: (::) : a -> List a -> List a,
        // (+) : number -> number -> number, etc.
        if (expression is Expression.PrefixOperator prefixOperator)
        {
            return InferPrefixOperatorType(prefixOperator.Operator);
        }

        // Record field access: r.field
        // If we know the record type, look up the field; otherwise return unknown.
        // (Constraint propagation back to the record's parameter is done in
        // ScanExpressionForParameterTypes via an OpenRecordType.)
        if (expression is Expression.RecordAccess recordAccess)
        {
            var recordType =
                InferExpressionType(
                    recordAccess.Record,
                    parameterNames,
                    parameterTypes,
                    localBindingTypes,
                    currentModuleName,
                    functionTypes);

            return
                LookupFieldTypeInRecord(recordType, recordAccess.FieldName)
                ?? s_unknownType;
        }

        // Record-access function: .field
        // Has type: { r | field : a } -> a, modeled here as a function from an open
        // record (with a fresh free element type) to that element type.
        if (expression is Expression.RecordAccessFunction recordAccessFunction)
        {
            var fieldName = recordAccessFunction.FieldName;
            var fieldType = new InferredType.TypeVariable("a");

            var openRecord =
                new InferredType.OpenRecordType(
                    "r",
                    [(fieldName, fieldType)]);

            return new InferredType.FunctionType(openRecord, fieldType);
        }

        // Record update: { r | f1 = e1, f2 = e2, ... }
        // The result type is the same as the type of `r`. If `r`'s type is known
        // (from parameterTypes / localBindingTypes), return that. Otherwise build
        // an OpenRecordType from the listed fields, inferring each field's type
        // from the corresponding value expression.
        if (expression is Expression.RecordUpdateExpression recordUpdate)
        {
            var recordName = recordUpdate.RecordName;

            if (localBindingTypes is not null &&
                localBindingTypes.TryGetValue(recordName, out var existingLocalType))
            {
                return existingLocalType;
            }

            if (parameterTypes.TryGetValue(recordName, out var existingParamType))
            {
                return existingParamType;
            }

            // Build an open record from the updated fields, inferring the field
            // types from the value expressions.
            var knownFields =
                new List<(string FieldName, InferredType FieldType)>(recordUpdate.Fields.Count);

            foreach (var fieldNode in recordUpdate.Fields)
            {
                var fieldName = fieldNode.FieldName;
                var valueExpr = fieldNode.Value;

                var inferredFieldType =
                    InferExpressionType(
                        valueExpr,
                        parameterNames,
                        parameterTypes,
                        localBindingTypes,
                        currentModuleName,
                        functionTypes);

                knownFields.Add((fieldName, inferredFieldType));
            }

            return new InferredType.OpenRecordType("ρ", knownFields);
        }

        // For other expressions, we cannot infer the type yet
        return s_unknownType;
    }

    /// <summary>
    /// Looks up a field's type in either a closed or open record. Returns null if the
    /// record's structure does not declare the field, in which case the caller should
    /// fall back to <see cref="s_unknownType"/>.
    /// </summary>
    private static InferredType? LookupFieldTypeInRecord(InferredType recordType, string fieldName)
    {
        if (recordType is InferredType.RecordType closedRecord)
        {
            foreach (var (name, type) in closedRecord.Fields)
            {
                if (name == fieldName)
                    return type;
            }

            return null;
        }

        if (recordType is InferredType.OpenRecordType openRecord)
        {
            foreach (var (name, type) in openRecord.KnownFields)
            {
                if (name == fieldName)
                    return type;
            }

            return null;
        }

        return null;
    }

    /// <summary>
    /// Infers the bindings introduced by an Elm <c>let</c> expression.
    /// </summary>
    public static ImmutableDictionary<string, InferredType> InferLetExpressionLocalBindingTypes(
        Expression.LetExpression letExpression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> parameterTypes,
        IReadOnlyDictionary<string, InferredType>? localBindingTypes,
        string? currentModuleName,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo>? functionTypes)
    {
        var extendedLocalBindings =
            localBindingTypes?.ToImmutableDictionary() ?? [];

        foreach (var declaration in letExpression.Declarations)
        {
            if (declaration is LetDeclaration.LetFunction letFunction)
            {
                var functionType =
                    BuildFunctionTypeFromSignatureOrNull(letFunction.Function)
                    ??
                    InferExpressionType(
                        letFunction.Function.Declaration.Expression,
                        parameterNames,
                        parameterTypes,
                        extendedLocalBindings,
                        currentModuleName,
                        functionTypes);

                extendedLocalBindings =
                    extendedLocalBindings.SetItem(
                        letFunction.Function.Declaration.Name,
                        functionType);
            }
            else if (declaration is LetDeclaration.LetDestructuring letDestructuring)
            {
                var expressionType =
                    InferExpressionType(
                        letDestructuring.Expression,
                        parameterNames,
                        parameterTypes,
                        extendedLocalBindings,
                        currentModuleName,
                        functionTypes);

                extendedLocalBindings =
                    ExtractPatternBindingTypesFromInferred(
                        letDestructuring.Pattern,
                        expressionType,
                        extendedLocalBindings);
            }
        }

        return extendedLocalBindings;
    }

    /// <summary>
    /// Extracts binding names from a pattern.
    /// </summary>
    private static IEnumerable<string> ExtractBindingsFromPattern(Pattern pattern)
    {
        switch (pattern)
        {
            case Pattern.VarPattern var:
                yield return var.Name;
                break;

            case Pattern.TuplePattern tuple:
                foreach (var elem in tuple.Elements)
                {
                    foreach (var binding in ExtractBindingsFromPattern(elem))
                    {
                        yield return binding;
                    }
                }

                break;

            case Pattern.RecordPattern record:
                foreach (var field in record.Fields)
                {
                    yield return field.FieldName;
                }

                break;

            case Pattern.AsPattern asPattern:
                yield return asPattern.Name;

                foreach (var binding in ExtractBindingsFromPattern(asPattern.Pattern))
                {
                    yield return binding;
                }

                break;

            case Pattern.AllPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
            case Pattern.UnConsPattern:
            case Pattern.ListPattern:
            case Pattern.NamedPattern:
                break;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractBindingsFromPattern)} does not handle pattern variant: {pattern.GetType().Name}");
        }
    }

    /// <summary>
    /// Infers the type of an operator application by examining its operands and operator constraints.
    /// Uses the organized operator constraints to determine forced types.
    /// </summary>
    private static InferredType InferOperatorApplicationType(
        Expression.OperatorApplication operatorApp,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> parameterTypes,
        IReadOnlyDictionary<string, InferredType>? localBindingTypes,
        string? currentModuleName,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo>? functionTypes)
    {
        // Check if operator has explicit type constraints
        if (s_operatorConstraints.TryGetValue(operatorApp.Operator, out var constraints))
        {
            // If the operator forces a result type, return it
            if (constraints.ResultType is not null)
            {
                return constraints.ResultType;
            }
        }

        // For operators without explicit constraints, infer from operands
        var leftType =
            InferExpressionType(
                operatorApp.Left,
                parameterNames,
                parameterTypes,
                localBindingTypes,
                currentModuleName,
                functionTypes);

        var rightType =
            InferExpressionType(
                operatorApp.Right,
                parameterNames,
                parameterTypes,
                localBindingTypes,
                currentModuleName,
                functionTypes);

        // For arithmetic operators without explicit constraints (+, -, *, etc.), 
        // resolve the type based on concrete operand types
        if (operatorApp.Operator is "+" or "-" or "*" or "^" or "%")
        {
            // If either operand is explicitly Int (from type annotation), the operation is Int
            if (leftType is InferredType.IntType || rightType is InferredType.IntType)
            {
                return s_intType;
            }

            // If either operand is Float, the operation is Float
            if (leftType is InferredType.FloatType || rightType is InferredType.FloatType)
            {
                return s_floatType;
            }

            // If both are NumberType (polymorphic numeric literals), we can't determine yet
            return s_numberType;
        }

        // String / list concatenation: result is whichever concrete appendable an operand reveals.
        if (operatorApp.Operator is "++")
        {
            if (leftType is InferredType.StringType || rightType is InferredType.StringType)
            {
                return s_stringType;
            }

            if (leftType is InferredType.ListType leftList)
            {
                return leftList;
            }

            if (rightType is InferredType.ListType rightList)
            {
                return rightList;
            }

            // Neither operand revealed a concrete appendable yet; surface the appendable
            // constraint so downstream code can keep specializing.
            return s_appendableTypeVar;
        }

        return s_unknownType;
    }

    /// <summary>
    /// Infers the type of a prefix operator expression used as a standalone value.
    /// For example, (::) has type a -> List a -> List a,
    /// and (+) has type number -> number -> number.
    /// </summary>
    private static InferredType InferPrefixOperatorType(string operatorSymbol)
    {
        // The cons operator (::) is not a Basics function — it's a built-in list constructor.
        // Its type is: a -> List a -> List a
        if (operatorSymbol is "::")
        {
            var typeVarA = new InferredType.TypeVariable("a");
            var listOfA = new InferredType.ListType(typeVarA);

            return new InferredType.FunctionType(typeVarA, new InferredType.FunctionType(listOfA, listOfA));
        }

        // For Basics operators, look up the function info to get the type signature.
        if (CoreLibraryModule.CoreBasics.OperatorToFunctionName(operatorSymbol) is { } funcName &&
            CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(funcName) is { } basicsFuncInfo &&
            basicsFuncInfo.FunctionType.Count > 0)
        {
            // FunctionType contains [arg1Type, arg2Type, ..., returnType].
            // Build a curried function type: arg1 -> arg2 -> ... -> returnType
            var types = basicsFuncInfo.FunctionType;
            var resultType = types[^1];

            for (var i = types.Count - 2; i >= 0; i--)
            {
                resultType = new InferredType.FunctionType(types[i], resultType);
            }

            return resultType;
        }

        return s_unknownType;
    }

    /// <summary>
    /// Extracts type constraints from tag constructor applications in an expression.
    /// When a variable is used as an argument to a tag constructor, its type can be inferred from the constructor's signature.
    /// For example, in `TagAlfa a` where `TagAlfa` takes an `Int`, we infer that `a` is `Int`.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="constructorArgumentTypes">Map of constructor names to their argument types.</param>
    /// <param name="existingConstraints">Existing type constraints to merge with.</param>
    /// <returns>A new dictionary containing all constraints (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractTypeConstraintsFromTagApplications(
        Expression expression,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<InferredType>>? constructorArgumentTypes,
        ImmutableDictionary<string, InferredType> existingConstraints)
    {
        if (constructorArgumentTypes is null)
            return existingConstraints;

        return
            ExtractTypeConstraintsFromTagApplicationsInternal(
                expression,
                constructorArgumentTypes,
                existingConstraints);
    }

    private static ImmutableDictionary<string, InferredType> ExtractTypeConstraintsFromTagApplicationsInternal(
        Expression expression,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<InferredType>> constructorArgumentTypes,
        ImmutableDictionary<string, InferredType> constraints)
    {
        switch (expression)
        {
            case Expression.Application application:

                // Check if this is a tag constructor application.
                // In the abstract model the function head is separate from Arguments,
                // so a single-argument constructor application has Arguments.Count == 1.
                if (application.Arguments.Count >= 1 &&
                    application.Function is Expression.Identifier tagFuncRef &&
                    ElmValueEncoding.StringIsValidTagName(tagFuncRef.QualifiedName.DeclName))
                {
                    // This is a tag constructor application
                    if (constructorArgumentTypes.TryGetValue(
                        QualifiedNameHelper.ToDeclQualifiedName(
                            tagFuncRef.QualifiedName.Namespaces,
                            tagFuncRef.QualifiedName.DeclName),
                        out var argTypes))
                    {
                        // Match arguments to constructor argument types
                        for (var i = 0; i < application.Arguments.Count && i < argTypes.Count; i++)
                        {
                            var argIndex = i;
                            var argExpr = application.Arguments[i];
                            var argType = argTypes[argIndex];

                            // If the argument is a simple variable reference, constrain its type
                            // (only if not already constrained, to avoid overwriting existing constraints)
                            if (argExpr is Expression.Identifier tagVarRef &&
                                tagVarRef.QualifiedName.Namespaces.Count is 0 &&
                                !ElmValueEncoding.StringIsValidTagName(tagVarRef.QualifiedName.DeclName) &&
                                !constraints.ContainsKey(tagVarRef.QualifiedName.DeclName))
                            {
                                constraints = constraints.SetItem(tagVarRef.QualifiedName.DeclName, argType);
                            }

                            // Recurse into the argument expression
                            constraints =
                                ExtractTypeConstraintsFromTagApplicationsInternal(
                                    argExpr,
                                    constructorArgumentTypes,
                                    constraints);
                        }
                    }
                }

                // Recurse into all arguments
                foreach (var arg in application.Arguments)
                {
                    constraints =
                        ExtractTypeConstraintsFromTagApplicationsInternal(arg, constructorArgumentTypes, constraints);
                }

                return constraints;

            case Expression.OperatorApplication opApp:
                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        opApp.Left,
                        constructorArgumentTypes,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        opApp.Right,
                        constructorArgumentTypes,
                        constraints);

                return constraints;

            case Expression.IfBlock ifBlock:
                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        ifBlock.Condition,
                        constructorArgumentTypes,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        ifBlock.ThenBlock,
                        constructorArgumentTypes,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        ifBlock.ElseBlock,
                        constructorArgumentTypes,
                        constraints);

                return constraints;

            case Expression.LetExpression letExpr:
                foreach (var decl in letExpr.Declarations)
                {
                    switch (decl)
                    {
                        case LetDeclaration.LetFunction letFunc:
                            constraints =
                                ExtractTypeConstraintsFromTagApplicationsInternal(
                                    letFunc.Function.Declaration.Expression,
                                    constructorArgumentTypes,
                                    constraints);

                            break;

                        case LetDeclaration.LetDestructuring letDestr:
                            constraints =
                                ExtractTypeConstraintsFromTagApplicationsInternal(
                                    letDestr.Expression,
                                    constructorArgumentTypes,
                                    constraints);

                            break;

                        default:
                            throw new NotImplementedException(
                                $"{nameof(ExtractTypeConstraintsFromTagApplicationsInternal)} does not handle let declaration variant: {decl.GetType().Name}");
                    }
                }

                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        letExpr.Expression,
                        constructorArgumentTypes,
                        constraints);

                return constraints;

            case Expression.CaseExpression caseExpr:
                constraints =
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        caseExpr.Expression,
                        constructorArgumentTypes,
                        constraints);

                foreach (var caseItem in caseExpr.Cases)
                {
                    constraints =
                        ExtractTypeConstraintsFromTagApplicationsInternal(
                            caseItem.Expression,
                            constructorArgumentTypes,
                            constraints);
                }

                return constraints;

            case Expression.ListExpr listExpr:
                foreach (var elem in listExpr.Elements)
                {
                    constraints =
                        ExtractTypeConstraintsFromTagApplicationsInternal(elem, constructorArgumentTypes, constraints);
                }

                return constraints;

            case Expression.TupledExpression tupleExpr:
                foreach (var elem in tupleExpr.Elements)
                {
                    constraints =
                        ExtractTypeConstraintsFromTagApplicationsInternal(elem, constructorArgumentTypes, constraints);
                }

                return constraints;

            case Expression.Negation negation:
                return
                    ExtractTypeConstraintsFromTagApplicationsInternal(
                        negation.Expression,
                        constructorArgumentTypes,
                        constraints);

            case Expression.UnitExpr:
            case Expression.StringLiteral:
            case Expression.CharLiteral:
            case Expression.IntegerLiteral:
            case Expression.FloatLiteral:
            case Expression.Identifier:
            case Expression.PrefixOperator:
            case Expression.LambdaExpression:
            case Expression.RecordExpr:
            case Expression.RecordAccess:
            case Expression.RecordAccessFunction:
            case Expression.RecordUpdateExpression:
            case Expression.GLSLExpression:
                return constraints;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractTypeConstraintsFromTagApplicationsInternal)} does not handle expression variant: {expression.GetType().Name}");
        }
    }

    /// <summary>
    /// Extracts type constraints from function applications in an expression.
    /// When a variable is used as an argument to a function with a known parameter type, 
    /// its type can be inferred from the function's signature.
    /// For example, in `alfa a` where `alfa : Int -> String`, we infer that `a` is `Int`.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="functionTypes">Map of qualified function names to their return and parameter types.</param>
    /// <param name="currentModuleName">The current module name for resolving unqualified function references.</param>
    /// <param name="existingConstraints">Existing type constraints to merge with.</param>
    /// <returns>A new dictionary containing all constraints (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractTypeConstraintsFromFunctionApplications(
        Expression expression,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo>? functionTypes,
        string currentModuleName,
        ImmutableDictionary<string, InferredType> existingConstraints)
    {
        if (functionTypes is null)
            return existingConstraints;

        return
            ExtractTypeConstraintsFromFunctionApplicationsInternal(
                expression,
                functionTypes,
                currentModuleName,
                existingConstraints);
    }

    private static ImmutableDictionary<string, InferredType> ExtractTypeConstraintsFromFunctionApplicationsInternal(
        Expression expression,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo> functionTypes,
        string currentModuleName,
        ImmutableDictionary<string, InferredType> constraints)
    {
        switch (expression)
        {
            case Expression.Application application:

                // Check if this is a function application (not a tag constructor)
                if (application.Arguments.Count >= 1 &&
                    application.Function is Expression.Identifier funcRef &&
                    !ElmValueEncoding.StringIsValidTagName(funcRef.QualifiedName.DeclName))
                {
                    var qualifiedFuncName =
                        ResolveDeclQualifiedName(
                            funcRef.QualifiedName.Namespaces,
                            funcRef.QualifiedName.DeclName,
                            currentModuleName);

                    // First, check if this is a Basics module function with known types
                    IReadOnlyList<InferredType>? paramTypes = null;

                    if (funcRef.QualifiedName.Namespaces.Count is 1 && funcRef.QualifiedName.Namespaces[0] is "Basics")
                    {
                        if (CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(funcRef.QualifiedName.DeclName) is
                            { } basicsFuncInfo)
                        {
                            // The FunctionType contains [arg1Type, arg2Type, ..., returnType]
                            // We need just the parameter types (excluding return type)
                            paramTypes =
                                [.. basicsFuncInfo.FunctionType.Take(basicsFuncInfo.FunctionType.Count - 1)];
                        }
                    }

                    // If not a known Basics function, check the user-defined function parameter types
                    if (paramTypes is null)
                    {
                        if (functionTypes.TryGetValue(qualifiedFuncName, out var functionTypeInfo) &&
                            functionTypeInfo.ParameterTypes.Count > 0)
                        {
                            paramTypes = functionTypeInfo.ParameterTypes;
                        }
                    }

                    if (paramTypes is not null)
                    {
                        // Match arguments to function parameter types
                        for (var i = 0; i < application.Arguments.Count && i < paramTypes.Count; i++)
                        {
                            var argIndex = i;
                            var argExpr = application.Arguments[i];
                            var paramType = paramTypes[argIndex];

                            // Extract type constraints from the argument expression
                            // This handles both simple variable references and operator expressions
                            if (paramType is not InferredType.UnknownType)
                            {
                                constraints = ExtractTypeConstraintsFromExpression(argExpr, paramType, constraints);
                            }
                        }
                    }
                }
                // Also handle PrefixOperator applications (e.g., (//) a b)
                else if (application.Arguments.Count >= 1 &&
                    application.Function is Expression.PrefixOperator prefixOp)
                {
                    // Map the operator to a function name and get its type info
                    if (CoreLibraryModule.CoreBasics.OperatorToFunctionName(prefixOp.Operator) is { } funcName)
                    {
                        if (CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(funcName) is { } basicsFuncInfo)
                        {
                            // The FunctionType contains [arg1Type, arg2Type, ..., returnType]
                            // We need just the parameter types (excluding return type)
                            var paramTypes =
                                basicsFuncInfo.FunctionType
                                .Take(basicsFuncInfo.FunctionType.Count - 1)
                                .ToList();

                            // Match arguments to function parameter types
                            for (var i = 0; i < application.Arguments.Count && i < paramTypes.Count; i++)
                            {
                                var argIndex = i;
                                var argExpr = application.Arguments[i];
                                var paramType = paramTypes[argIndex];

                                // Extract type constraints from the argument expression
                                if (paramType is not InferredType.UnknownType)
                                {
                                    constraints = ExtractTypeConstraintsFromExpression(argExpr, paramType, constraints);
                                }
                            }
                        }
                    }
                }

                // Recurse into all arguments to find nested function applications
                foreach (var arg in application.Arguments)
                {
                    constraints =
                        ExtractTypeConstraintsFromFunctionApplicationsInternal(
                            arg,
                            functionTypes,
                            currentModuleName,
                            constraints);
                }

                return constraints;

            case Expression.OperatorApplication opApp:
                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        opApp.Left,
                        functionTypes,
                        currentModuleName,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        opApp.Right,
                        functionTypes,
                        currentModuleName,
                        constraints);

                return constraints;

            case Expression.IfBlock ifBlock:
                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        ifBlock.Condition,
                        functionTypes,
                        currentModuleName,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        ifBlock.ThenBlock,
                        functionTypes,
                        currentModuleName,
                        constraints);

                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        ifBlock.ElseBlock,
                        functionTypes,
                        currentModuleName,
                        constraints);

                return constraints;

            case Expression.LetExpression letExpr:
                foreach (var decl in letExpr.Declarations)
                {
                    switch (decl)
                    {
                        case LetDeclaration.LetFunction letFunc:
                            constraints =
                                ExtractTypeConstraintsFromFunctionApplicationsInternal(
                                    letFunc.Function.Declaration.Expression,
                                    functionTypes,
                                    currentModuleName,
                                    constraints);

                            break;

                        case LetDeclaration.LetDestructuring letDestr:
                            constraints =
                                ExtractTypeConstraintsFromFunctionApplicationsInternal(
                                    letDestr.Expression,
                                    functionTypes,
                                    currentModuleName,
                                    constraints);

                            break;

                        default:
                            throw new NotImplementedException(
                                $"{nameof(ExtractTypeConstraintsFromFunctionApplicationsInternal)} does not handle let declaration variant: {decl.GetType().Name}");
                    }
                }

                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        letExpr.Expression,
                        functionTypes,
                        currentModuleName,
                        constraints);

                return constraints;

            case Expression.CaseExpression caseExpr:
                constraints =
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        caseExpr.Expression,
                        functionTypes,
                        currentModuleName,
                        constraints);

                foreach (var caseItem in caseExpr.Cases)
                {
                    constraints =
                        ExtractTypeConstraintsFromFunctionApplicationsInternal(
                            caseItem.Expression,
                            functionTypes,
                            currentModuleName,
                            constraints);
                }

                return constraints;

            case Expression.ListExpr listExpr:
                foreach (var elem in listExpr.Elements)
                {
                    constraints =
                        ExtractTypeConstraintsFromFunctionApplicationsInternal(
                            elem,
                            functionTypes,
                            currentModuleName,
                            constraints);
                }

                return constraints;

            case Expression.TupledExpression tupleExpr:
                foreach (var elem in tupleExpr.Elements)
                {
                    constraints =
                        ExtractTypeConstraintsFromFunctionApplicationsInternal(
                            elem,
                            functionTypes,
                            currentModuleName,
                            constraints);
                }

                return constraints;

            case Expression.Negation negation:
                return
                    ExtractTypeConstraintsFromFunctionApplicationsInternal(
                        negation.Expression,
                        functionTypes,
                        currentModuleName,
                        constraints);

            case Expression.UnitExpr:
            case Expression.StringLiteral:
            case Expression.CharLiteral:
            case Expression.IntegerLiteral:
            case Expression.FloatLiteral:
            case Expression.Identifier:
            case Expression.PrefixOperator:
            case Expression.LambdaExpression:
            case Expression.RecordExpr:
            case Expression.RecordAccess:
            case Expression.RecordAccessFunction:
            case Expression.RecordUpdateExpression:
            case Expression.GLSLExpression:
                return constraints;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractTypeConstraintsFromFunctionApplicationsInternal)} does not handle expression variant: {expression.GetType().Name}");
        }
    }

    /// <summary>
    /// Extracts type constraints from an expression given a target type.
    /// For example, if the expression is `x + 7` and the target type is Int,
    /// we infer that `x` must be Int (since Int + number = Int).
    /// This recursively processes operator expressions, parenthesized expressions, etc.
    /// </summary>
    private static ImmutableDictionary<string, InferredType> ExtractTypeConstraintsFromExpression(
        Expression expression,
        InferredType targetType,
        ImmutableDictionary<string, InferredType> constraints)
    {
        switch (expression)
        {
            case Expression.Identifier varRef:

                // Simple variable reference - constrain its type if not already constrained
                if (varRef.QualifiedName.Namespaces.Count is 0 &&
                    !ElmValueEncoding.StringIsValidTagName(varRef.QualifiedName.DeclName) &&
                    !constraints.ContainsKey(varRef.QualifiedName.DeclName))
                {
                    constraints = constraints.SetItem(varRef.QualifiedName.DeclName, targetType);
                }

                return constraints;

            case Expression.OperatorApplication opApp:

                // For arithmetic operators where result type is known, propagate to operands
                if (targetType is InferredType.IntType)
                {
                    // When the result is Int, operands must also be Int (for arithmetic operators)
                    // Integer division (//) and modulo operators also force Int
                    if (opApp.Operator is "+" or "-" or "*" or "//" or "%" or "^")
                    {
                        constraints = ExtractTypeConstraintsFromExpression(opApp.Left, targetType, constraints);
                        constraints = ExtractTypeConstraintsFromExpression(opApp.Right, targetType, constraints);
                    }
                }
                else if (targetType is InferredType.FloatType)
                {
                    // When the result is Float, operands must also be Float (for float division)
                    if (opApp.Operator is "/")
                    {
                        constraints = ExtractTypeConstraintsFromExpression(opApp.Left, targetType, constraints);
                        constraints = ExtractTypeConstraintsFromExpression(opApp.Right, targetType, constraints);
                    }
                }

                return constraints;

            case Expression.Application application:

                // Handle canonicalized operators (Basics.add, Basics.sub, Basics.mul)
                // After canonicalization, `x + 7` becomes `Basics.add x 7`
                if (application.Arguments.Count >= 2 &&
                    application.Function is Expression.Identifier funcRef &&
                    funcRef.QualifiedName.Namespaces.Count is 1 && funcRef.QualifiedName.Namespaces[0] is "Basics" &&
                    targetType is InferredType.IntType or InferredType.FloatType)
                {
                    // For arithmetic Basics functions, propagate type constraints to arguments
                    if (funcRef.QualifiedName.DeclName is "add" or "sub" or "mul")
                    {
                        for (var i = 0; i < application.Arguments.Count; i++)
                        {
                            constraints =
                                ExtractTypeConstraintsFromExpression(application.Arguments[i], targetType, constraints);
                        }
                    }
                }

                return constraints;

            case Expression.Negation negation:

                // Negation preserves numeric type
                return ExtractTypeConstraintsFromExpression(negation.Expression, targetType, constraints);

            case Expression.UnitExpr:
            case Expression.StringLiteral:
            case Expression.CharLiteral:
            case Expression.IntegerLiteral:
            case Expression.FloatLiteral:
            case Expression.ListExpr:
            case Expression.IfBlock:
            case Expression.PrefixOperator:
            case Expression.TupledExpression:
            case Expression.LambdaExpression:
            case Expression.CaseExpression:
            case Expression.LetExpression:
            case Expression.RecordExpr:
            case Expression.RecordAccess:
            case Expression.RecordAccessFunction:
            case Expression.RecordUpdateExpression:
            case Expression.GLSLExpression:
                return constraints;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractTypeConstraintsFromExpression)} does not handle expression variant: {expression.GetType().Name}");
        }
    }

    /// <summary>
    /// Determines if an expression is known to be of integer type.
    /// </summary>
    public static bool IsIntegerType(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> parameterTypes,
        IReadOnlyDictionary<string, InferredType>? localBindingTypes = null)
    {
        return
            InferExpressionType(expression, parameterNames, parameterTypes, localBindingTypes) is
            InferredType.IntType;
    }

    /// <summary>
    /// Extracts binding types from a pattern given a type annotation.
    /// For example, a tuple pattern (x, y) with type (Int, Int) will extract types {x: Int, y: Int}.
    /// </summary>
    /// <param name="pattern">The pattern to analyze.</param>
    /// <param name="typeAnnotation">The type annotation for the pattern.</param>
    /// <param name="existingBindings">Existing binding types to merge with.</param>
    /// <returns>A new dictionary containing all bindings (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypes(
        Pattern pattern,
        TypeAnnotation typeAnnotation,
        ImmutableDictionary<string, InferredType> existingBindings)
    {
        return ExtractPatternBindingTypesInternal(pattern, typeAnnotation, existingBindings);
    }

    private static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesInternal(
        Pattern pattern,
        TypeAnnotation typeAnnotation,
        ImmutableDictionary<string, InferredType> bindings)
    {
        switch (pattern)
        {
            case Pattern.VarPattern varPattern:

                // Simple variable binding - convert the type annotation to inferred type
                return bindings.SetItem(varPattern.Name, TypeAnnotationToInferredType(typeAnnotation));

            case Pattern.TuplePattern tuplePattern:

                // Tuple pattern - match against Tupled type annotation
                if (typeAnnotation is TypeAnnotation.Tupled tupledType &&
                    tupledType.TypeAnnotations.Count == tuplePattern.Elements.Count)
                {
                    for (var i = 0; i < tuplePattern.Elements.Count; i++)
                    {
                        bindings =
                            ExtractPatternBindingTypesInternal(
                                tuplePattern.Elements[i],
                                tupledType.TypeAnnotations[i],
                                bindings);
                    }
                }

                return bindings;

            case Pattern.AllPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
            case Pattern.RecordPattern:
            case Pattern.UnConsPattern:
            case Pattern.ListPattern:
            case Pattern.NamedPattern:
            case Pattern.AsPattern:
                return bindings;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractPatternBindingTypesInternal)} does not handle pattern variant: {pattern.GetType().Name}");
        }
    }

    /// <summary>
    /// Extracts binding types from a pattern using constructor argument types.
    /// This is used for function parameters that are NamedPatterns, where we don't have a type annotation.
    /// </summary>
    /// <param name="pattern">The pattern to analyze.</param>
    /// <param name="constructorArgumentTypes">Map of constructor names to their argument types.</param>
    /// <param name="existingBindings">Existing binding types to merge with.</param>
    /// <returns>A new dictionary containing all bindings (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesWithConstructors(
        Pattern pattern,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<InferredType>>? constructorArgumentTypes,
        ImmutableDictionary<string, InferredType> existingBindings)
    {
        if (constructorArgumentTypes is null)
            return existingBindings;

        return ExtractPatternBindingTypesWithConstructorsInternal(pattern, constructorArgumentTypes, existingBindings);
    }

    private static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesWithConstructorsInternal(
        Pattern pattern,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<InferredType>> constructorArgumentTypes,
        ImmutableDictionary<string, InferredType> bindings)
    {
        switch (pattern)
        {
            case Pattern.NamedPattern namedPattern:

                // NamedPattern - look up constructor argument types
                if (constructorArgumentTypes.TryGetValue(
                    DeclQualifiedNameFromSyntax(namedPattern.Name),
                    out var argTypes) &&
                    argTypes.Count == namedPattern.Arguments.Count)
                {
                    for (var i = 0; i < namedPattern.Arguments.Count; i++)
                    {
                        bindings =
                            ExtractPatternBindingTypesFromInferred(
                                namedPattern.Arguments[i],
                                argTypes[i],
                                bindings,
                                constructorArgumentTypes);
                    }
                }

                return bindings;

            case Pattern.TuplePattern tuplePattern:

                // Recurse into tuple elements (they might contain NamedPatterns)
                foreach (var elem in tuplePattern.Elements)
                {
                    bindings =
                        ExtractPatternBindingTypesWithConstructorsInternal(elem, constructorArgumentTypes, bindings);
                }

                return bindings;

            case Pattern.UnConsPattern unConsPattern:
                bindings =
                    ExtractPatternBindingTypesWithConstructorsInternal(
                        unConsPattern.Head,
                        constructorArgumentTypes,
                        bindings);

                return
                    ExtractPatternBindingTypesWithConstructorsInternal(
                        unConsPattern.Tail,
                        constructorArgumentTypes,
                        bindings);

            case Pattern.ListPattern listPattern:
                foreach (var element in listPattern.Elements)
                {
                    bindings =
                        ExtractPatternBindingTypesWithConstructorsInternal(
                            element,
                            constructorArgumentTypes,
                            bindings);
                }

                return bindings;

            case Pattern.AsPattern asPattern:
                return
                    ExtractPatternBindingTypesWithConstructorsInternal(
                        asPattern.Pattern,
                        constructorArgumentTypes,
                        bindings);

            case Pattern.AllPattern:
            case Pattern.VarPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
            case Pattern.RecordPattern:
                return bindings;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractPatternBindingTypesWithConstructorsInternal)} does not handle pattern variant: {pattern.GetType().Name}");
        }
    }

    /// <summary>
    /// Extracts binding types from a pattern given an inferred type.
    /// For example, a tuple pattern (x, y) with type TupleType([Int, Int]) will extract types {x: Int, y: Int}.
    /// </summary>
    /// <param name="pattern">The pattern to analyze.</param>
    /// <param name="inferredType">The inferred type for the pattern.</param>
    /// <param name="existingBindings">Existing binding types to merge with.</param>
    /// <returns>A new dictionary containing all bindings (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesFromInferred(
        Pattern pattern,
        InferredType inferredType,
        ImmutableDictionary<string, InferredType> existingBindings)
    {
        return ExtractPatternBindingTypesFromInferredInternal(pattern, inferredType, existingBindings, null);
    }

    /// <summary>
    /// Extracts binding types from a pattern given an inferred type and constructor argument types.
    /// For example, a tuple pattern (x, y) with type TupleType([Int, Int]) will extract types {x: Int, y: Int}.
    /// For NamedPattern like (TagAlfa a), it looks up the constructor's argument types.
    /// </summary>
    /// <param name="pattern">The pattern to analyze.</param>
    /// <param name="inferredType">The inferred type for the pattern.</param>
    /// <param name="existingBindings">Existing binding types to merge with.</param>
    /// <param name="constructorArgumentTypes">Optional map of constructor names to their argument types.</param>
    /// <returns>A new dictionary containing all bindings (existing plus newly discovered).</returns>
    public static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesFromInferred(
        Pattern pattern,
        InferredType inferredType,
        ImmutableDictionary<string, InferredType> existingBindings,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<InferredType>>? constructorArgumentTypes)
    {
        return
            ExtractPatternBindingTypesFromInferredInternal(
                pattern,
                inferredType,
                existingBindings,
                constructorArgumentTypes is null
                ?
                null
                :
                (constructorName, _) =>
                constructorArgumentTypes.TryGetValue(constructorName, out var argumentTypes)
                ?
                argumentTypes
                :
                null);
    }

    /// <summary>
    /// Extracts binding types from a pattern using complete choice-tag types.
    /// Constructor arguments are specialized recursively from the type matched at each named pattern.
    /// </summary>
    public static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesFromInferredWithChoiceTagTypes(
        Pattern pattern,
        InferredType inferredType,
        ImmutableDictionary<string, InferredType> existingBindings,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo>? choiceTagTypes)
    {
        return
            ExtractPatternBindingTypesFromInferredInternal(
                pattern,
                inferredType,
                existingBindings,
                choiceTagTypes is null
                ?
                null
                :
                (constructorName, matchedType) =>
                choiceTagTypes.TryGetValue(constructorName, out var choiceTagType)
                ?
                SpecializeTypesFromMatch(
                    choiceTagType.ReturnType,
                    matchedType,
                    choiceTagType.ParameterTypes)
                :
                null);
    }

    private static ImmutableDictionary<string, InferredType> ExtractPatternBindingTypesFromInferredInternal(
        Pattern pattern,
        InferredType inferredType,
        ImmutableDictionary<string, InferredType> bindings,
        Func<DeclQualifiedName, InferredType, IReadOnlyList<InferredType>?>? resolveConstructorArgumentTypes)
    {
        switch (pattern)
        {
            case Pattern.VarPattern varPattern:

                // Simple variable binding
                return bindings.SetItem(varPattern.Name, inferredType);

            case Pattern.TuplePattern tuplePattern:

                // Tuple pattern - match against TupleType
                if (inferredType is InferredType.TupleType tupleType &&
                    tupleType.ElementTypes.Count == tuplePattern.Elements.Count)
                {
                    for (var i = 0; i < tuplePattern.Elements.Count; i++)
                    {
                        bindings =
                            ExtractPatternBindingTypesFromInferredInternal(
                                tuplePattern.Elements[i],
                                tupleType.ElementTypes[i],
                                bindings,
                                resolveConstructorArgumentTypes);
                    }
                }

                return bindings;

            case Pattern.RecordPattern recordPattern:
                IReadOnlyList<(string FieldName, InferredType FieldType)>? recordFields = null;

                if (inferredType is InferredType.RecordType recordType)
                    recordFields = recordType.Fields;

                else if (inferredType is InferredType.OpenRecordType openRecordType)
                    recordFields = openRecordType.KnownFields;

                if (recordFields is null)
                    return bindings;

                foreach (var field in recordPattern.Fields)
                {
                    var matchingField =
                        recordFields.FirstOrDefault(
                            candidate => candidate.FieldName == field.FieldName);

                    if (matchingField.FieldType is not null)
                        bindings = bindings.SetItem(field.FieldName, matchingField.FieldType);
                }

                return bindings;

            case Pattern.NamedPattern namedPattern:

                // NamedPattern - look up constructor argument types
                if (resolveConstructorArgumentTypes?.Invoke(
                    DeclQualifiedNameFromSyntax(namedPattern.Name),
                    inferredType) is { } argTypes &&
                    argTypes.Count == namedPattern.Arguments.Count)
                {
                    for (var i = 0; i < namedPattern.Arguments.Count; i++)
                    {
                        bindings =
                            ExtractPatternBindingTypesFromInferredInternal(
                                namedPattern.Arguments[i],
                                argTypes[i],
                                bindings,
                                resolveConstructorArgumentTypes);
                    }
                }

                return bindings;

            case Pattern.UnConsPattern unConsPattern:
                var elementType =
                    inferredType switch
                    {
                        InferredType.ListType listType =>
                        listType.ElementType,

                        InferredType.ChoiceType
                        {
                            ModuleName: ["List"],
                            TypeName: "List",
                            TypeArguments: [var choiceElementType]
                        } =>
                        choiceElementType,

                        _ =>
                        null
                    };

                if (elementType is null)
                    return bindings;

                bindings =
                    ExtractPatternBindingTypesFromInferredInternal(
                        unConsPattern.Head,
                        elementType,
                        bindings,
                        resolveConstructorArgumentTypes);

                return
                    ExtractPatternBindingTypesFromInferredInternal(
                        unConsPattern.Tail,
                        inferredType,
                        bindings,
                        resolveConstructorArgumentTypes);

            case Pattern.ListPattern listPattern:
                var listElementType =
                    inferredType switch
                    {
                        InferredType.ListType listType =>
                        listType.ElementType,

                        InferredType.ChoiceType
                        {
                            ModuleName: ["List"],
                            TypeName: "List",
                            TypeArguments: [var choiceElementType]
                        } =>
                        choiceElementType,

                        _ =>
                        null
                    };

                if (listElementType is null)
                    return bindings;

                foreach (var elementPattern in listPattern.Elements)
                {
                    bindings =
                        ExtractPatternBindingTypesFromInferredInternal(
                            elementPattern,
                            listElementType,
                            bindings,
                            resolveConstructorArgumentTypes);
                }

                return bindings;

            case Pattern.AsPattern asPattern:
                bindings = bindings.SetItem(asPattern.Name, inferredType);

                return
                    ExtractPatternBindingTypesFromInferredInternal(
                        asPattern.Pattern,
                        inferredType,
                        bindings,
                        resolveConstructorArgumentTypes);

            case Pattern.AllPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
                return bindings;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractPatternBindingTypesFromInferredInternal)} does not handle pattern variant: {pattern.GetType().Name}");
        }
    }

    /// <summary>
    /// Builds a map of function signatures from module declarations for type inference.
    /// Includes function declarations, choice type constructors, and type alias record constructors.
    /// </summary>
    /// <param name="file">The module's AST.</param>
    /// <param name="moduleName">The module name for qualifying function names.</param>
    /// <param name="aliasDefinitions">Optional precomputed type alias definitions.</param>
    /// <returns>A dictionary mapping qualified function names to their inferred types.</returns>
    public static ImmutableDictionary<string, InferredType> BuildFunctionSignaturesMap(
        File file,
        string moduleName,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition>? aliasDefinitions = null) =>
        BuildFunctionSignaturesMap(file.Declarations, moduleName, aliasDefinitions);

    /// <summary>Builds signatures from AST declarations in a module.</summary>
    public static ImmutableDictionary<string, InferredType> BuildFunctionSignaturesMap(
        IReadOnlyList<Declaration> declarations,
        string moduleName,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition>? aliasDefinitions = null)
    {
        var builder = ImmutableDictionary.CreateBuilder<string, InferredType>();

        foreach (var declaration in declarations)
        {
            CollectFunctionSignaturesFromDeclaration(declaration, moduleName, builder);
        }

        aliasDefinitions ??= BuildTypeAliasDefinitions(declarations, moduleName);

        return
            builder.ToImmutableDictionary(
                entry => entry.Key,
                entry => ExpandTypeAliases(entry.Value, aliasDefinitions));
    }

    /// <summary>
    /// Collects function signatures from a single declaration and adds them to the builder.
    /// Handles function declarations (from type annotations), custom type constructors,
    /// and record type alias constructors.
    /// </summary>
    public static void CollectFunctionSignaturesFromDeclaration(
        Declaration declaration,
        string moduleName,
        ImmutableDictionary<string, InferredType>.Builder builder)
    {
        if (declaration is Declaration.FunctionDeclaration funcDecl)
        {
            var funcName = funcDecl.Function.Declaration.Name;
            var qualifiedName = moduleName + "." + funcName;

            if (funcDecl.Function.Signature is { } signature)
            {
                var inferredType = TypeAnnotationToInferredType(signature.TypeAnnotation);
                builder[qualifiedName] = inferredType;
            }
        }
        else if (declaration is Declaration.ChoiceTypeDeclaration choiceTypeDecl)
        {
            var typeName = choiceTypeDecl.TypeDeclaration.Name;

            // Get the type parameters (generics) for this type
            var typeParams =
                choiceTypeDecl.TypeDeclaration.Generics
                .Select(g => g)
                .ToList();

            var qualifiedTypeName =
                QualifiedNameHelper.FromQualifiedNameString(moduleName + "." + typeName);

            // Build constructor types for each value constructor
            foreach (var constructorNode in choiceTypeDecl.TypeDeclaration.Constructors)
            {
                var constructorName = constructorNode.Name;
                var qualifiedConstructorName = moduleName + "." + constructorName;

                // The constructor result type is the choice type with type variables as arguments
                // e.g., for `type ChoiceType a b = ...`, the result type is `ChoiceType a b`
                var typeArguments =
                    typeParams
                    .Select(p => (InferredType)new InferredType.TypeVariable(p))
                    .ToList();

                InferredType resultType =
                    new InferredType.ChoiceType(
                        ModuleName: qualifiedTypeName.Namespaces,
                        TypeName: typeName,
                        TypeArguments: typeArguments);

                // Build the constructor type: arg1 -> arg2 -> ... -> ResultType
                var constructorType = resultType;

                // Process arguments in reverse to build the function type correctly
                for (var i = constructorNode.Arguments.Count - 1; i >= 0; i--)
                {
                    var argTypeAnnotation = constructorNode.Arguments[i];
                    var argType = TypeAnnotationToInferredType(argTypeAnnotation);
                    constructorType = new InferredType.FunctionType(argType, constructorType);
                }

                builder[qualifiedConstructorName] = constructorType;
            }
        }
        else if (declaration is Declaration.AliasDeclaration aliasDecl)
        {
            // Type alias record constructors - if the type alias is for a record type,
            // it creates an implicit constructor: FieldType1 -> FieldType2 -> ... -> { field1: T1, field2: T2, ... }
            var aliasName = aliasDecl.TypeAlias.Name;

            var qualifiedAliasName = moduleName + "." + aliasName;

            // Check if the type annotation is a record type
            if (aliasDecl.TypeAlias.TypeAnnotation is TypeAnnotation.Record recordType &&
                recordType.RecordDefinition.Fields.Count > 0)
            {
                // Convert the full record type annotation to InferredType for the result type
                var resultType = TypeAnnotationToInferredType(aliasDecl.TypeAlias.TypeAnnotation);

                // Collect all fields in order
                var allFields = recordType.RecordDefinition.Fields;

                // Build the constructor type: field1Type -> field2Type -> ... -> RecordType
                // Fields must be in declaration order
                var constructorType = resultType;

                // Process fields in reverse to build the function type correctly
                for (var i = allFields.Count - 1; i >= 0; i--)
                {
                    var field = allFields[i];
                    var fieldTypeAnnotation = field.FieldType;
                    var fieldType = TypeAnnotationToInferredType(fieldTypeAnnotation);
                    constructorType = new InferredType.FunctionType(fieldType, constructorType);
                }

                builder[qualifiedAliasName] = constructorType;
            }
        }
    }

    /// <summary>
    /// Infers the type of a function declaration, including parameter types inferred from usage context.
    /// </summary>
    /// <param name="expression">The function body expression.</param>
    /// <param name="arguments">The function arguments (patterns).</param>
    /// <param name="moduleName">The current module name.</param>
    /// <param name="functionSignatures">Map of known function signatures.</param>
    /// <returns>A tuple containing the return type and inferred parameter types.</returns>
    public static (InferredType returnType, ImmutableDictionary<string, InferredType> parameterTypes) InferFunctionDeclarationType(
        Expression expression,
        IReadOnlyList<Pattern> arguments,
        string moduleName,
        IReadOnlyDictionary<string, InferredType> functionSignatures) =>
        InferFunctionDeclarationType(
            expression,
            arguments,
            moduleName,
            new FunctionInferenceEnvironment(functionSignatures));

    /// <summary>
    /// Immutable signature environment shared by function inference calls in a lowering pass.
    /// Qualified names, unqualified fallback lookup and function types are prepared once per pass.
    /// </summary>
    public sealed class FunctionInferenceEnvironment
    {
        internal IReadOnlyDictionary<string, InferredType> FunctionSignatures { get; }

        internal ImmutableDictionary<DeclQualifiedName, FunctionTypeInfo> FunctionTypes { get; }

        /// <summary>
        /// Prepares the qualified function-type lookup for the supplied immutable signature map.
        /// </summary>
        public FunctionInferenceEnvironment(
            ImmutableDictionary<string, InferredType> functionSignatures,
            IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null)
            : this((IReadOnlyDictionary<string, InferredType>)functionSignatures, moduleTypeInterfaces)
        {
        }

        internal FunctionInferenceEnvironment(
            IReadOnlyDictionary<string, InferredType> functionSignatures,
            IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null)
        {
            FunctionSignatures =
                new FunctionSignatureLookup(
                    functionSignatures,
                    moduleTypeInterfaces is null
                    ?
                    ElmModuleTypeInterface.StandardFunctionSignatures
                    :
                    ElmModuleTypeInterface.FunctionSignatures(moduleTypeInterfaces));

            FunctionTypes =
                FunctionSignatures.ToImmutableDictionary(
                    kvp => QualifiedNameHelper.FromQualifiedNameString(kvp.Key),
                    kvp =>
                    {
                        var returnType = kvp.Value;

                        while (returnType is InferredType.FunctionType functionType)
                            returnType = functionType.ReturnType;

                        return
                            new FunctionTypeInfo(
                                returnType,
                                ExtractArgumentTypesFromFunctionType(kvp.Value));
                    });
        }
    }

    private sealed class FunctionSignatureLookup : IReadOnlyDictionary<string, InferredType>
    {
        private readonly IReadOnlyDictionary<string, InferredType> source;

        private readonly IReadOnlyDictionary<string, InferredType> typeOnly;

        private readonly Dictionary<string, InferredType?> unqualified = new(StringComparer.Ordinal);

        public FunctionSignatureLookup(
            IReadOnlyDictionary<string, InferredType> source,
            IReadOnlyDictionary<string, InferredType> typeOnly)
        {
            this.source = source;
            this.typeOnly = typeOnly;

            // Conflicting suffix matches cannot safely constrain an unqualified reference.
            foreach (var (name, type) in Entries)
            {
                var separator = name.LastIndexOf('.');

                if (separator >= 0)
                {
                    var suffix = name[(separator + 1)..];

                    if (!unqualified.TryAdd(suffix, type) && !Equals(unqualified[suffix], type))
                        unqualified[suffix] = null;
                }
            }
        }

        public bool TryGetUnqualified(string name, out InferredType? type) =>
            unqualified.TryGetValue(name, out type);

        private IEnumerable<KeyValuePair<string, InferredType>> Entries =>
            source.Concat(typeOnly.Where(entry => !source.ContainsKey(entry.Key)));

        public IEnumerable<string> Keys => Entries.Select(entry => entry.Key);

        public IEnumerable<InferredType> Values => Entries.Select(entry => entry.Value);

        public int Count => source.Count + typeOnly.Keys.Count(key => !source.ContainsKey(key));

        public InferredType this[string key] => source.TryGetValue(key, out var type) ? type : typeOnly[key];

        public bool ContainsKey(string key) => source.ContainsKey(key) || typeOnly.ContainsKey(key);

        public bool TryGetValue(string key, out InferredType value) =>
            source.TryGetValue(key, out value!) || typeOnly.TryGetValue(key, out value!);

        public IEnumerator<KeyValuePair<string, InferredType>> GetEnumerator() => Entries.GetEnumerator();

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
    }

    /// <summary>
    /// Infers a function using a previously prepared immutable signature environment.
    /// </summary>
    public static (InferredType returnType, ImmutableDictionary<string, InferredType> parameterTypes) InferFunctionDeclarationType(
        Expression expression,
        IReadOnlyList<Pattern> arguments,
        string moduleName,
        FunctionInferenceEnvironment environment)
    {
        // Build parameter names dictionary
        var parameterNames = new Dictionary<string, int>();

        for (var i = 0; i < arguments.Count; i++)
        {
            if (arguments[i] is Pattern.VarPattern varPattern)
            {
                parameterNames[varPattern.Name] = i;
            }
        }

        // Infer parameter types from usage context (function applications)
        var parameterTypes =
            InferParameterTypesFromUsage(
                expression,
                parameterNames,
                environment.FunctionSignatures);

        var localBindingTypes = ImmutableDictionary<string, InferredType>.Empty;

        var returnType =
            InferExpressionType(
                expression,
                parameterNames,
                parameterTypes,
                localBindingTypes,
                moduleName,
                environment.FunctionTypes);

        return (returnType, parameterTypes);
    }

    /// <summary>
    /// Builds a full function type from parameter types and return type.
    /// For a function with parameters (a, b) and return type T, creates: paramTypeA -> paramTypeB -> T
    /// </summary>
    /// <param name="arguments">The function arguments (patterns).</param>
    /// <param name="parameterTypes">Map of parameter names to their inferred types.</param>
    /// <param name="returnType">The return type of the function.</param>
    /// <returns>The complete function type.</returns>
    public static InferredType BuildFunctionType(
        IReadOnlyList<Pattern> arguments,
        ImmutableDictionary<string, InferredType> parameterTypes,
        InferredType returnType)
    {
        if (arguments.Count is 0)
        {
            return returnType;
        }

        var result = returnType;

        // Build from right to left: paramN -> (paramN-1 -> (... -> returnType))
        for (var i = arguments.Count - 1; i >= 0; i--)
        {
            InferredType paramType;

            if (arguments[i] is Pattern.VarPattern varPattern &&
                parameterTypes.TryGetValue(varPattern.Name, out var inferredParamType))
            {
                paramType = inferredParamType;
            }
            else
            {
                // Default to number type for parameters in numeric functions
                paramType = s_numberType;
            }

            result = new InferredType.FunctionType(paramType, result);
        }

        return result;
    }

    /// <summary>
    /// Builds a function type from a list of types where the last element is the return type.
    /// For example, [Int, Int, Int] becomes Int -> Int -> Int (which is Int -> (Int -> Int)).
    /// </summary>
    /// <param name="types">The types in the function signature where the last element is the return type.</param>
    /// <returns>The function type, or the single type if the list has only one element.</returns>
    private static InferredType BuildFunctionTypeFromList(IReadOnlyList<InferredType> types)
    {
        if (types.Count is 0)
        {
            return s_unknownType;
        }

        if (types.Count is 1)
        {
            return types[0];
        }

        // Build from right to left: t1 -> (t2 -> (... -> tN))
        var result = types[^1];

        for (var i = types.Count - 2; i >= 0; i--)
        {
            result = new InferredType.FunctionType(types[i], result);
        }

        return result;
    }

    /// <summary>
    /// Describes a type alias and the generic parameters that must be substituted when it is used.
    /// </summary>
    public sealed record TypeAliasDefinition(
        IReadOnlyList<string> TypeParameters,
        InferredType AliasedType);

    /// <summary>
    /// Builds the type alias definitions declared in a module.
    /// </summary>
    public static ImmutableDictionary<DeclQualifiedName, TypeAliasDefinition> BuildTypeAliasDefinitions(
        File file,
        string moduleName) =>
        BuildTypeAliasDefinitions(file.Declarations, moduleName);

    /// <summary>Builds type alias definitions from AST declarations in a module.</summary>
    public static ImmutableDictionary<DeclQualifiedName, TypeAliasDefinition> BuildTypeAliasDefinitions(
        IEnumerable<Declaration> declarations,
        string moduleName)
    {
        var definitions = ImmutableDictionary.CreateBuilder<DeclQualifiedName, TypeAliasDefinition>();

        foreach (var aliasDeclaration in declarations.OfType<Declaration.AliasDeclaration>())
        {
            definitions[QualifiedNameHelper.FromQualifiedNameString(moduleName + "." + aliasDeclaration.TypeAlias.Name)] =
                new TypeAliasDefinition(
                    aliasDeclaration.TypeAlias.Generics,
                    TypeAnnotationToInferredType(aliasDeclaration.TypeAlias.TypeAnnotation));
        }

        return definitions.ToImmutable();
    }

    /// <summary>
    /// Expands type alias references, applying generic arguments and stopping safely at alias cycles.
    /// </summary>
    public static InferredType ExpandTypeAliases(
        InferredType inferredType,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliasDefinitions) =>
        NeedsExpansion(inferredType, aliasDefinitions, null)
        ?
        ExpandTypeAliases(inferredType, aliasDefinitions, ImmutableHashSet<DeclQualifiedName>.Empty)
        :
        inferredType;

    /// <summary>
    /// Expands type aliases while resolving unqualified alias references against the current module.
    /// </summary>
    public static InferredType ExpandTypeAliases(
        InferredType inferredType,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliasDefinitions,
        IReadOnlyList<string> currentModuleName) =>
        NeedsExpansion(inferredType, aliasDefinitions, currentModuleName)
        ?
        ExpandTypeAliases(
            QualifyLocalTypeAliases(inferredType, aliasDefinitions, currentModuleName),
            aliasDefinitions,
            ImmutableHashSet<DeclQualifiedName>.Empty)
        :
        inferredType;

    // Most inferred types are already expanded. Return the original tree if neither
    // alias resolution nor the List.List normalization can affect any node.
    private static bool NeedsExpansion(
        InferredType type,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliases,
        IReadOnlyList<string>? module)
    {
        switch (type)
        {
            case InferredType.ChoiceType choice:
                if (choice.ModuleName is ["List"] && choice.TypeName is "List" &&
                    choice.TypeArguments.Count == 1)
                {
                    return true;
                }

                if (aliases.ContainsKey(DeclQualifiedName.Create(choice.ModuleName, choice.TypeName)) ||
                    (choice.ModuleName.Count == 0 && module is not null &&
                    aliases.ContainsKey(DeclQualifiedName.Create(module, choice.TypeName))))
                {
                    return true;
                }

                return AnyArgument(choice.TypeArguments, aliases, module);

            case InferredType.ListType list:
                return NeedsExpansion(list.ElementType, aliases, module);

            case InferredType.FunctionType function:
                return
                    NeedsExpansion(function.ArgumentType, aliases, module) ||
                    NeedsExpansion(function.ReturnType, aliases, module);

            case InferredType.TupleType tuple:
                return AnyArgument(tuple.ElementTypes, aliases, module);

            case InferredType.RecordType record:
                return AnyField(record.Fields, aliases, module);

            case InferredType.OpenRecordType open:
                return AnyField(open.KnownFields, aliases, module);

            case InferredType.IntType or InferredType.FloatType or InferredType.StringType or
                InferredType.CharType or InferredType.BoolType or InferredType.NumberType or
                InferredType.TypeVariable or InferredType.UnknownType:
                return false;

            default:
                return true;
        }

        static bool AnyArgument(
            IReadOnlyList<InferredType> items,
            IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliases,
            IReadOnlyList<string>? module)
        {
            for (var i = 0; i < items.Count; i++)
            {
                if (NeedsExpansion(items[i], aliases, module))
                    return true;
            }

            return false;
        }

        static bool AnyField(
            IReadOnlyList<(string FieldName, InferredType FieldType)> fields,
            IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliases,
            IReadOnlyList<string>? module)
        {
            for (var i = 0; i < fields.Count; i++)
            {
                if (NeedsExpansion(fields[i].FieldType, aliases, module))
                    return true;
            }

            return false;
        }
    }

    private static InferredType QualifyLocalTypeAliases(
        InferredType inferredType,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliasDefinitions,
        IReadOnlyList<string> currentModuleName)
    {
        switch (inferredType)
        {
            case InferredType.ChoiceType choiceType:
                var qualifiedTypeArguments =
                    choiceType.TypeArguments
                    .Select(
                        typeArgument =>
                        QualifyLocalTypeAliases(
                            typeArgument,
                            aliasDefinitions,
                            currentModuleName))
                    .ToList();

                var localQualifiedName =
                    QualifiedNameHelper.ToDeclQualifiedName(
                        currentModuleName,
                        choiceType.TypeName);

                return
                    choiceType.ModuleName.Count is 0 &&
                    aliasDefinitions.ContainsKey(localQualifiedName)
                    ?
                    new InferredType.ChoiceType(
                        currentModuleName,
                        choiceType.TypeName,
                        qualifiedTypeArguments)
                    :
                    new InferredType.ChoiceType(
                        choiceType.ModuleName,
                        choiceType.TypeName,
                        qualifiedTypeArguments);

            case InferredType.ListType listType:
                return
                    new InferredType.ListType(
                        QualifyLocalTypeAliases(
                            listType.ElementType,
                            aliasDefinitions,
                            currentModuleName));

            case InferredType.FunctionType functionType:
                return
                    new InferredType.FunctionType(
                        QualifyLocalTypeAliases(
                            functionType.ArgumentType,
                            aliasDefinitions,
                            currentModuleName),
                        QualifyLocalTypeAliases(
                            functionType.ReturnType,
                            aliasDefinitions,
                            currentModuleName));

            case InferredType.TupleType tupleType:
                return
                    new InferredType.TupleType(
                        [
                        .. tupleType.ElementTypes.Select(
                            elementType =>
                            QualifyLocalTypeAliases(
                                elementType,
                                aliasDefinitions,
                                currentModuleName))
                        ]);

            case InferredType.RecordType recordType:
                return
                    new InferredType.RecordType(
                        [
                        .. recordType.Fields.Select(
                            field =>
                            (field.FieldName,
                            QualifyLocalTypeAliases(
                                field.FieldType,
                                aliasDefinitions,
                                currentModuleName)))
                        ]);

            case InferredType.OpenRecordType openRecordType:
                return
                    new InferredType.OpenRecordType(
                        openRecordType.ExtensionVariable,
                        [
                        .. openRecordType.KnownFields.Select(
                            field =>
                            (field.FieldName,
                            QualifyLocalTypeAliases(
                                field.FieldType,
                                aliasDefinitions,
                                currentModuleName)))
                        ]);

            case InferredType.IntType:
            case InferredType.FloatType:
            case InferredType.StringType:
            case InferredType.CharType:
            case InferredType.BoolType:
            case InferredType.NumberType:
            case InferredType.TypeVariable:
            case InferredType.UnknownType:
                return inferredType;

            default:
                throw new NotImplementedException(
                    "QualifyLocalTypeAliases does not handle inferred type variant: " +
                    inferredType.GetType().Name);
        }
    }

    private static InferredType ExpandTypeAliases(
        InferredType inferredType,
        IReadOnlyDictionary<DeclQualifiedName, TypeAliasDefinition> aliasDefinitions,
        ImmutableHashSet<DeclQualifiedName> aliasesBeingExpanded)
    {
        switch (inferredType)
        {
            case InferredType.ChoiceType choiceType:
                var expandedTypeArguments =
                    choiceType.TypeArguments
                    .Select(typeArgument => ExpandTypeAliases(typeArgument, aliasDefinitions, aliasesBeingExpanded))
                    .ToList();

                if (choiceType.ModuleName is ["List"] &&
                    choiceType.TypeName is "List" &&
                    expandedTypeArguments is [var elementType])
                {
                    return new InferredType.ListType(elementType);
                }

                var qualifiedName =
                    QualifiedNameHelper.ToDeclQualifiedName(choiceType.ModuleName, choiceType.TypeName);

                if (!aliasDefinitions.TryGetValue(qualifiedName, out var aliasDefinition) ||
                    aliasDefinition.TypeParameters.Count != expandedTypeArguments.Count ||
                    aliasesBeingExpanded.Contains(qualifiedName))
                {
                    return
                        new InferredType.ChoiceType(
                            choiceType.ModuleName,
                            choiceType.TypeName,
                            expandedTypeArguments);
                }

                var substitutions =
                    aliasDefinition.TypeParameters
                    .Zip(expandedTypeArguments)
                    .ToDictionary(pair => pair.First, pair => pair.Second);

                return
                    ExpandTypeAliases(
                        ApplyTypeSubstitutions(
                            QualifyLocalTypeAliases(
                                aliasDefinition.AliasedType,
                                aliasDefinitions,
                                qualifiedName.Namespaces),
                            substitutions),
                        aliasDefinitions,
                        aliasesBeingExpanded.Add(qualifiedName));

            case InferredType.ListType listType:
                return
                    new InferredType.ListType(
                        ExpandTypeAliases(listType.ElementType, aliasDefinitions, aliasesBeingExpanded));

            case InferredType.FunctionType functionType:
                return
                    new InferredType.FunctionType(
                        ExpandTypeAliases(functionType.ArgumentType, aliasDefinitions, aliasesBeingExpanded),
                        ExpandTypeAliases(functionType.ReturnType, aliasDefinitions, aliasesBeingExpanded));

            case InferredType.TupleType tupleType:
                return
                    new InferredType.TupleType(
                        [
                        .. tupleType.ElementTypes.Select(
                            elementType => ExpandTypeAliases(elementType, aliasDefinitions, aliasesBeingExpanded))
                        ]);

            case InferredType.RecordType recordType:
                return
                    new InferredType.RecordType(
                        [
                        .. recordType.Fields.Select(
                            field =>
                            (field.FieldName,
                            ExpandTypeAliases(field.FieldType, aliasDefinitions, aliasesBeingExpanded)))
                        ]);

            case InferredType.OpenRecordType openRecordType:
                return
                    new InferredType.OpenRecordType(
                        openRecordType.ExtensionVariable,
                        [
                        .. openRecordType.KnownFields.Select(
                            field =>
                            (field.FieldName,
                            ExpandTypeAliases(field.FieldType, aliasDefinitions, aliasesBeingExpanded)))
                        ]);

            case InferredType.IntType:
            case InferredType.FloatType:
            case InferredType.StringType:
            case InferredType.CharType:
            case InferredType.BoolType:
            case InferredType.NumberType:
            case InferredType.TypeVariable:
            case InferredType.UnknownType:
                return inferredType;

            default:
                throw new NotImplementedException(
                    "ExpandTypeAliases does not handle inferred type variant: " + inferredType.GetType().Name);
        }
    }

    /// <summary>
    /// Infers parameter types from how they are used in function applications.
    /// </summary>
    /// <param name="expression">The expression to analyze.</param>
    /// <param name="parameterNames">Map of parameter names to their indices.</param>
    /// <param name="functionSignatures">Map of known function signatures.</param>
    /// <returns>A dictionary mapping parameter names to their inferred types.</returns>
    public static ImmutableDictionary<string, InferredType> InferParameterTypesFromUsage(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> functionSignatures)
    {
        var parameterTypes = ImmutableDictionary<string, InferredType>.Empty;

        // Recursively scan expressions to find function applications
        parameterTypes =
            ScanExpressionForParameterTypes(expression, parameterNames, functionSignatures, parameterTypes);

        return parameterTypes;
    }

    /// <summary>
    /// Scans an expression recursively to infer parameter types from function applications.
    /// </summary>
    private static ImmutableDictionary<string, InferredType> ScanExpressionForParameterTypes(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> functionSignatures,
        ImmutableDictionary<string, InferredType> parameterTypes) =>
        ScanExpressionForParameterTypes(
            expression,
            parameterNames,
            functionSignatures,
            parameterTypes,
            localBindingDefinitions: []);

    /// <summary>
    /// Scans an expression recursively to infer parameter types from function applications,
    /// with support for tracking local binding definitions for constraint propagation.
    /// </summary>
    private static ImmutableDictionary<string, InferredType> ScanExpressionForParameterTypes(
        Expression expression,
        IReadOnlyDictionary<string, int> parameterNames,
        IReadOnlyDictionary<string, InferredType> functionSignatures,
        ImmutableDictionary<string, InferredType> parameterTypes,
        ImmutableDictionary<string, Expression> localBindingDefinitions)
    {
        switch (expression)
        {
            case Expression.Application app:

                if (app.Arguments.Count is 0)
                    break;

                // Check if first argument is a function reference with known signature
                if (app.Function is Expression.Identifier funcRef)
                {
                    // Try both qualified and unqualified names
                    InferredType? funcType = null;

                    if (functionSignatures.TryGetValue(funcRef.QualifiedName.FullName, out var ft))
                    {
                        funcType = ft;
                    }
                    else if (funcRef.QualifiedName.Namespaces.Count is 0)
                    {
                        // A qualified name must never borrow another module's signature.
                        if (functionSignatures is FunctionSignatureLookup lookup)
                        {
                            lookup.TryGetUnqualified(funcRef.QualifiedName.DeclName, out funcType);
                        }
                        else
                        {
                            var suffix = "." + funcRef.QualifiedName.DeclName;

                            foreach (var kvp in functionSignatures)
                            {
                                if (kvp.Key.EndsWith(suffix, StringComparison.Ordinal))
                                {
                                    if (funcType is not null && !Equals(funcType, kvp.Value))
                                    {
                                        funcType = null;
                                        break;
                                    }

                                    funcType = kvp.Value;
                                }
                            }
                        }
                    }

                    if (funcType is not null)
                    {
                        // Extract parameter types from function type
                        var argTypes = ExtractArgumentTypesFromFunctionType(funcType);

                        // Match application arguments with function parameter types
                        for (var i = 1; i < app.Arguments.Count + 1 && i - 1 < argTypes.Count; i++)
                        {
                            if (app.Arguments[i - 1] is Expression.Identifier argRef &&
                                argRef.QualifiedName.Namespaces.Count is 0 &&
                                parameterNames.ContainsKey(argRef.QualifiedName.DeclName) &&
                                !parameterTypes.ContainsKey(argRef.QualifiedName.DeclName))
                            {
                                parameterTypes = parameterTypes.Add(argRef.QualifiedName.DeclName, argTypes[i - 1]);
                            }
                        }
                    }
                }

                // Recurse into application arguments
                foreach (var arg in app.Arguments.Prepend(app.Function))
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            arg,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.LetExpression letExpr:

                // Build a map of local binding definitions for constraint propagation
                var extendedLocalBindings = localBindingDefinitions;

                foreach (var decl in letExpr.Declarations)
                {
                    if (decl is LetDeclaration.LetFunction letFunc)
                    {
                        var bindingName = letFunc.Function.Declaration.Name;
                        var bindingExpr = letFunc.Function.Declaration.Expression;
                        extendedLocalBindings = extendedLocalBindings.SetItem(bindingName, bindingExpr);

                        parameterTypes =
                            ScanExpressionForParameterTypes(
                                bindingExpr,
                                parameterNames,
                                functionSignatures,
                                parameterTypes,
                                extendedLocalBindings);
                    }
                    else if (decl is LetDeclaration.LetDestructuring letDestr)
                    {
                        // `let { f1, f2, ... } = r in ...`: when `r` is a parameter
                        // and the LHS pattern is a record pattern, constrain `r` to
                        // an open record requiring at least the listed fields.
                        // Multiple destructurings of the same parameter accumulate
                        // their fields via unification, mirroring the behaviour of
                        // multiple `r.field` accesses on the same parameter.
                        if (letDestr.Pattern is Pattern.RecordPattern recordPattern &&
                            letDestr.Expression is Expression.Identifier scrutineeRef &&
                            scrutineeRef.QualifiedName.Namespaces.Count is 0 &&
                            parameterNames.ContainsKey(scrutineeRef.QualifiedName.DeclName))
                        {
                            var patternFields =
                                new List<(string FieldName, InferredType FieldType)>(recordPattern.Fields.Length);

                            foreach (var fieldNameNode in recordPattern.Fields)
                            {
                                patternFields.Add(
                                    (fieldNameNode.FieldName,
                                    new InferredType.TypeVariable("a_" + fieldNameNode.FieldName)));
                            }

                            var patternOpenRecord =
                                new InferredType.OpenRecordType("ρ", patternFields);

                            if (parameterTypes.TryGetValue(scrutineeRef.QualifiedName.DeclName, out var existingType))
                            {
                                parameterTypes =
                                    parameterTypes.SetItem(
                                        scrutineeRef.QualifiedName.DeclName,
                                        UnifyTypes(existingType, patternOpenRecord));
                            }
                            else
                            {
                                parameterTypes =
                                    parameterTypes.Add(scrutineeRef.QualifiedName.DeclName, patternOpenRecord);
                            }

                            // Register each destructured field name as a local binding
                            // whose definition is a synthetic `r.fieldName` record-access
                            // expression. This lets later usages of the bound name
                            // propagate type constraints back to the parameter's
                            // open-record field via ExtractTypeConstraintFromExpression.
                            foreach (var fieldNameNode in recordPattern.Fields)
                            {
                                var syntheticRecordAccess =
                                    new Expression.RecordAccess(
                                        letDestr.Expression,
                                        fieldNameNode.FieldName,
                                        fieldNameNode.FieldNameValue);

                                extendedLocalBindings =
                                    extendedLocalBindings.SetItem(fieldNameNode.FieldName, syntheticRecordAccess);
                            }
                        }

                        parameterTypes =
                            ScanExpressionForParameterTypes(
                                letDestr.Expression,
                                parameterNames,
                                functionSignatures,
                                parameterTypes,
                                extendedLocalBindings);
                    }
                }

                parameterTypes =
                    ScanExpressionForParameterTypes(
                        letExpr.Expression,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        extendedLocalBindings);

                break;

            case Expression.IfBlock ifBlock:
                parameterTypes =
                    ScanExpressionForParameterTypes(
                        ifBlock.Condition,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                parameterTypes =
                    ScanExpressionForParameterTypes(
                        ifBlock.ThenBlock,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                parameterTypes =
                    ScanExpressionForParameterTypes(
                        ifBlock.ElseBlock,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                break;

            case Expression.CaseExpression caseExpr:
                parameterTypes =
                    ScanExpressionForParameterTypes(
                        caseExpr.Expression,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                foreach (var caseCase in caseExpr.Cases)
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            caseCase.Expression,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.OperatorApplication opApp:

                // Check if the operator forces specific operand types
                if (s_operatorConstraints.TryGetValue(opApp.Operator, out var constraints))
                {
                    // If the operator forces left operand type, constrain any parameter variables
                    if (constraints.LeftOperandType is not null)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Left,
                                constraints.LeftOperandType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    // If the operator forces right operand type, constrain any parameter variables
                    if (constraints.RightOperandType is not null)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Right,
                                constraints.RightOperandType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }
                }

                // For arithmetic operators, check if one operand is a Float literal
                // If so, propagate Float constraint to the other operand
                if (opApp.Operator is "+" or "-" or "*" or "^" or "%")
                {
                    // Check if left operand is a Float literal
                    if (opApp.Left is Expression.FloatLiteral)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Right,
                                s_floatType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    // Check if right operand is a Float literal
                    if (opApp.Right is Expression.FloatLiteral)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Left,
                                s_floatType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }
                }

                // For ++, if one operand is a concrete String or List literal, propagate
                // that concrete type to the other operand. This specializes appendable
                // parameters to String / List a once enough information is available.
                if (opApp.Operator is "++")
                {
                    if (opApp.Left is Expression.StringLiteral)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Right,
                                s_stringType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    if (opApp.Right is Expression.StringLiteral)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Left,
                                s_stringType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    if (opApp.Left is Expression.ListExpr leftList)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Right,
                                BuildListTypeConstraintFromListExpr(leftList),
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    if (opApp.Right is Expression.ListExpr rightList)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Left,
                                BuildListTypeConstraintFromListExpr(rightList),
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }
                }

                parameterTypes =
                    ScanExpressionForParameterTypes(
                        opApp.Left,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                parameterTypes =
                    ScanExpressionForParameterTypes(
                        opApp.Right,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                if (opApp.Operator is "++")
                {
                    var leftType =
                        InferExpressionType(
                            opApp.Left,
                            parameterNames,
                            parameterTypes);

                    var rightType =
                        InferExpressionType(
                            opApp.Right,
                            parameterNames,
                            parameterTypes);

                    if (leftType is InferredType.StringType or InferredType.ListType)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Right,
                                leftType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }

                    if (rightType is InferredType.StringType or InferredType.ListType)
                    {
                        parameterTypes =
                            ExtractTypeConstraintFromExpression(
                                opApp.Left,
                                rightType,
                                parameterNames,
                                parameterTypes,
                                localBindingDefinitions);
                    }
                }

                break;

            case Expression.LambdaExpression lambda:
                parameterTypes =
                    ScanExpressionForParameterTypes(
                        lambda.Expression,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                break;

            case Expression.TupledExpression tuple:
                foreach (var elem in tuple.Elements)
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            elem,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.ListExpr list:
                foreach (var elem in list.Elements)
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            elem,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.RecordExpr record:
                foreach (var field in record.Fields)
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            field.Value,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.RecordAccess recordAccess:

                // r.fieldName: if r is a parameter, constrain it to an open record
                // requiring at least 'fieldName'. Multiple accesses on the same parameter
                // accumulate fields via unification.
                if (recordAccess.Record is Expression.Identifier accessedVar &&
                    accessedVar.QualifiedName.Namespaces.Count is 0 &&
                    parameterNames.ContainsKey(accessedVar.QualifiedName.DeclName))
                {
                    var fieldName = recordAccess.FieldName;

                    var openRecord =
                        new InferredType.OpenRecordType(
                            "ρ",
                            [(fieldName, new InferredType.TypeVariable("a_" + fieldName))]);

                    if (parameterTypes.TryGetValue(accessedVar.QualifiedName.DeclName, out var existingType))
                    {
                        parameterTypes =
                            parameterTypes.SetItem(
                                accessedVar.QualifiedName.DeclName,
                                UnifyTypes(existingType, openRecord));
                    }
                    else
                    {
                        parameterTypes = parameterTypes.Add(accessedVar.QualifiedName.DeclName, openRecord);
                    }
                }

                // Recurse into the record sub-expression so accesses on nested expressions
                // (e.g. (foo bar).x) are still scanned.
                parameterTypes =
                    ScanExpressionForParameterTypes(
                        recordAccess.Record,
                        parameterNames,
                        functionSignatures,
                        parameterTypes,
                        localBindingDefinitions);

                break;

            case Expression.RecordUpdateExpression recordUpdate:

                // { r | f1 = e1, f2 = e2, ... }: if r is a parameter, constrain it
                // to an open record requiring at least each updated field, with the
                // field's type taken from the (recursively inferred) value expression.
                // Multiple updates on the same parameter accumulate fields via unification.
                if (parameterNames.ContainsKey(recordUpdate.RecordName))
                {
                    var updatedFields =
                        new List<(string FieldName, InferredType FieldType)>(recordUpdate.Fields.Count);

                    foreach (var fieldNode in recordUpdate.Fields)
                    {
                        var inferredFieldType =
                            InferExpressionType(fieldNode.Value, parameterNames, parameterTypes);

                        updatedFields.Add((fieldNode.FieldName, inferredFieldType));
                    }

                    var updateOpenRecord =
                        new InferredType.OpenRecordType("ρ", updatedFields);

                    if (parameterTypes.TryGetValue(recordUpdate.RecordName, out var existing))
                    {
                        parameterTypes =
                            parameterTypes.SetItem(
                                recordUpdate.RecordName,
                                UnifyTypes(existing, updateOpenRecord));
                    }
                    else
                    {
                        parameterTypes =
                            parameterTypes.Add(recordUpdate.RecordName, updateOpenRecord);
                    }
                }

                // Recurse into each field's value expression so any nested usages
                // (more accesses, ++, applications, ...) are still scanned.
                foreach (var fieldNode in recordUpdate.Fields)
                {
                    parameterTypes =
                        ScanExpressionForParameterTypes(
                            fieldNode.Value,
                            parameterNames,
                            functionSignatures,
                            parameterTypes,
                            localBindingDefinitions);
                }

                break;

            case Expression.UnitExpr:
            case Expression.StringLiteral:
            case Expression.CharLiteral:
            case Expression.IntegerLiteral:
            case Expression.FloatLiteral:
            case Expression.Negation:
            case Expression.Identifier:
            case Expression.PrefixOperator:
            case Expression.RecordAccessFunction:
            case Expression.GLSLExpression:
                break;

            default:
                throw new NotImplementedException(
                    $"{nameof(ScanExpressionForParameterTypes)} does not handle expression variant: {expression.GetType().Name}");
        }

        return parameterTypes;
    }

    /// <summary>
    /// Extracts type constraints from an expression for parameter variables.
    /// When an expression like 'a + b' is known to be Int (due to operator constraints),
    /// this method extracts constraints for parameter variables like 'a' and 'b'.
    /// </summary>
    private static ImmutableDictionary<string, InferredType> ExtractTypeConstraintFromExpression(
        Expression expression,
        InferredType targetType,
        IReadOnlyDictionary<string, int> parameterNames,
        ImmutableDictionary<string, InferredType> parameterTypes) =>
        ExtractTypeConstraintFromExpression(
            expression,
            targetType,
            parameterNames,
            parameterTypes,
            localBindingDefinitions: []);

    /// <summary>
    /// Extracts type constraints from an expression for parameter variables,
    /// with support for tracking local binding definitions for constraint propagation.
    /// When an expression like 'a + b' is known to be Int (due to operator constraints),
    /// this method extracts constraints for parameter variables like 'a' and 'b'.
    /// </summary>
    private static ImmutableDictionary<string, InferredType> ExtractTypeConstraintFromExpression(
        Expression expression,
        InferredType targetType,
        IReadOnlyDictionary<string, int> parameterNames,
        ImmutableDictionary<string, InferredType> parameterTypes,
        ImmutableDictionary<string, Expression> localBindingDefinitions)
    {
        switch (expression)
        {
            case Expression.Identifier varRef:

                // If this is a parameter variable, constrain its type
                if (varRef.QualifiedName.Namespaces.Count is 0 &&
                    parameterNames.ContainsKey(varRef.QualifiedName.DeclName) &&
                    !parameterTypes.ContainsKey(varRef.QualifiedName.DeclName))
                {
                    parameterTypes = parameterTypes.Add(varRef.QualifiedName.DeclName, targetType);
                }
                else if (varRef.QualifiedName.Namespaces.Count is 0 &&
                    parameterNames.ContainsKey(varRef.QualifiedName.DeclName) &&
                    parameterTypes.TryGetValue(varRef.QualifiedName.DeclName, out var existingType))
                {
                    // Unify with existing constraint if present
                    var unifiedType = UnifyTypes(existingType, targetType);

                    parameterTypes = parameterTypes.SetItem(varRef.QualifiedName.DeclName, unifiedType);
                }
                // If this is a local binding, look up its definition and propagate the constraint
                else if (varRef.QualifiedName.Namespaces.Count is 0 &&
                    localBindingDefinitions.TryGetValue(varRef.QualifiedName.DeclName, out var bindingExpr))
                {
                    parameterTypes =
                        ExtractTypeConstraintFromExpression(
                            bindingExpr,
                            targetType,
                            parameterNames,
                            parameterTypes,
                            localBindingDefinitions);
                }

                return parameterTypes;

            case Expression.RecordAccess recordAccess:

                // r.fieldName known to have type targetType: if r is a parameter,
                // constrain it to an open record where the accessed field has
                // exactly that type. Multiple constraints accumulate via unification
                // of the open-record types.
                if (recordAccess.Record is Expression.Identifier accessedRef &&
                    accessedRef.QualifiedName.Namespaces.Count is 0 &&
                    parameterNames.ContainsKey(accessedRef.QualifiedName.DeclName))
                {
                    var fieldOpenRecord =
                        new InferredType.OpenRecordType(
                            "ρ",
                            [(recordAccess.FieldName, targetType)]);

                    if (parameterTypes.TryGetValue(accessedRef.QualifiedName.DeclName, out var existingAccessedType))
                    {
                        parameterTypes =
                            parameterTypes.SetItem(
                                accessedRef.QualifiedName.DeclName,
                                UnifyTypes(existingAccessedType, fieldOpenRecord));
                    }
                    else
                    {
                        parameterTypes = parameterTypes.Add(accessedRef.QualifiedName.DeclName, fieldOpenRecord);
                    }
                }

                return parameterTypes;

            case Expression.OperatorApplication nestedOpApp:

                // For arithmetic operators that preserve numeric type, propagate constraints to operands
                if (nestedOpApp.Operator is "+" or "-" or "*" or "/" or "//" or "%" or "^")
                {
                    parameterTypes =
                        ExtractTypeConstraintFromExpression(
                            nestedOpApp.Left,
                            targetType,
                            parameterNames,
                            parameterTypes,
                            localBindingDefinitions);

                    parameterTypes =
                        ExtractTypeConstraintFromExpression(
                            nestedOpApp.Right,
                            targetType,
                            parameterNames,
                            parameterTypes,
                            localBindingDefinitions);
                }

                // ++ preserves the appendable type: if the result is constrained to a
                // particular appendable type (e.g. String, or List a, or appendable),
                // both operands carry the same constraint.
                if (nestedOpApp.Operator is "++")
                {
                    parameterTypes =
                        ExtractTypeConstraintFromExpression(
                            nestedOpApp.Left,
                            targetType,
                            parameterNames,
                            parameterTypes,
                            localBindingDefinitions);

                    parameterTypes =
                        ExtractTypeConstraintFromExpression(
                            nestedOpApp.Right,
                            targetType,
                            parameterNames,
                            parameterTypes,
                            localBindingDefinitions);
                }

                return parameterTypes;

            case Expression.UnitExpr:
            case Expression.StringLiteral:
            case Expression.CharLiteral:
            case Expression.IntegerLiteral:
            case Expression.FloatLiteral:
            case Expression.Negation:
            case Expression.ListExpr:
            case Expression.IfBlock:
            case Expression.PrefixOperator:
            case Expression.Application:
            case Expression.TupledExpression:
            case Expression.LambdaExpression:
            case Expression.CaseExpression:
            case Expression.LetExpression:
            case Expression.RecordExpr:
            case Expression.RecordAccessFunction:
            case Expression.RecordUpdateExpression:
            case Expression.GLSLExpression:
                return parameterTypes;

            default:
                throw new NotImplementedException(
                    $"{nameof(ExtractTypeConstraintFromExpression)} does not handle expression variant: {expression.GetType().Name}");
        }
    }

    /// <summary>
    /// Extracts argument types from a function type.
    /// </summary>
    /// <param name="funcType">The function type to extract from.</param>
    /// <returns>A list of argument types in order.</returns>
    public static IReadOnlyList<InferredType> ExtractArgumentTypesFromFunctionType(InferredType funcType)
    {
        var argTypes = new List<InferredType>();
        var current = funcType;

        while (current is InferredType.FunctionType ft)
        {
            argTypes.Add(ft.ArgumentType);
            current = ft.ReturnType;
        }

        return argTypes;
    }

    /// <summary>
    /// Describes a single value constructor of a choice type,
    /// storing the inferred types of its positional arguments.
    /// </summary>
    public record ChoiceTypeConstructor(
        string TagName,
        IReadOnlyList<InferredType> ArgumentTypes);

    /// <summary>
    /// Describes a choice type's declared parameters and all its value constructors.
    /// </summary>
    public record ChoiceTypeDefinition(
        IReadOnlyList<ChoiceTypeConstructor> Constructors,
        IReadOnlyList<string> TypeParameters);

    /// <summary>
    /// Builds a dictionary mapping each choice type in the given modules to its
    /// <see cref="ChoiceTypeDefinition"/>, which lists every constructor and the
    /// inferred types of its arguments.
    /// </summary>
    public static ImmutableDictionary<DeclQualifiedName, ChoiceTypeDefinition> BuildChoiceTypeDefinitions(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations)
    {
        var result = new Dictionary<DeclQualifiedName, ChoiceTypeDefinition>();

        foreach (var (key, decl) in declarations)
        {
            if (decl is not Declaration.ChoiceTypeDeclaration declaration)
                continue;

            var typeStruct = declaration.TypeDeclaration;

            var constructors =
                typeStruct.Constructors
                .Select(
                    ctorNode =>
                    {
                        var ctor = ctorNode;

                        var argTypes =
                            ctor.Arguments
                            .Select(argNode => TypeAnnotationToInferredType(argNode))
                            .ToList();

                        return new ChoiceTypeConstructor(ctor.Name, argTypes);
                    })
                .ToList();

            result[QualifiedNameHelper.ToDeclQualifiedName(key.Namespaces, typeStruct.Name)] =
                new ChoiceTypeDefinition(
                    constructors,
                    typeStruct.Generics);
        }

        return result.ToImmutableDictionary();
    }
}
