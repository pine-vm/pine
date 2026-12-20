using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.Linq;

using Ast = Pine.Core.Elm.Syntax.Abstract.Expression;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

public static partial class BuiltinOperatorLowering
{
    private static readonly Lazy<IReadOnlyDictionary<DeclQualifiedName, UnitExport>> s_bundledListOperations =
        new(
            () => ElmCompiler.CanonicalBundledExports(
                [
                DeclQualifiedName.Create(["List"], "member"),
                DeclQualifiedName.Create(["List"], "cons"),
                DeclQualifiedName.Create(["List"], "range")
                ]));

    // SCCs erase module names, so match the resolved implementation rather than the spelling.
    private static bool IsBundledListOperation(UnitExport? export, string name) =>
        export is { } unit && unit.Member == name &&
        unit.Unit.Equals(s_bundledListOperations.Value[DeclQualifiedName.Create(["List"], name)].Unit);

    private static Ast? TryLowerStaticListMembership(Ast.Application application, RewriteContext context)
    {
        if (context.ResolveValue is not { } resolve ||
            application.Function is not Ast.Identifier { QualifiedName: { DeclName: "member" } target } ||
            application.Arguments is not [var item, var list] ||
            !IsBundledListOperation(resolve(target), "member"))
        {
            return null;
        }

        var itemType = InferExpressionType(item, context);

        if (!TypeSupportsPrimitiveEquality(itemType, context, []) &&
            !(InferExpressionType(list, context) is TypeInference.InferredType.ListType listType &&
            TypeSupportsPrimitiveEquality(listType.ElementType, context, [])))
        {
            return null;
        }

        var members = new List<Ast>();
        var fuel = 128;

        if (!CollectStaticListMembers(list, resolve, members, ref fuel) || members.Count is 0)
            return null;

        var probe = RewriteExpression(item, context);
        const string binding = "$membershipItem";
        var local = Ast.Identifier.Create([], binding);
        var yes = BuildBasicsBoolReference(value: true);
        Ast result = BuildBasicsBoolReference(value: false);

        foreach (var member in members.Distinct().Reverse())
            result = BuildIfBlock(BuildBuiltinApplication("equal", local, member), yes, result);

        return new Ast.CaseExpression(probe, [new Case(new Pattern.VarPattern(binding), result)]);
    }

    private static bool CollectStaticListMembers(
        Ast expression,
        Func<DeclQualifiedName, UnitExport?> resolve,
        List<Ast> members,
        ref int fuel)
    {
        if (--fuel < 0)
            return false;

        if (expression is Ast.ListExpr list)
        {
            if (list.Elements.Count >= StackInstruction.ConstantMembershipLimit - members.Count ||
                !list.Elements.All(IsStaticMembershipItem))
            {
                return false;
            }

            members.AddRange(list.Elements);
            return true;
        }

        if (expression is Ast.Identifier identifier &&
            resolve(identifier.QualifiedName) is { } constant &&
            SccValidation.Member(constant.Unit, constant.Member) is
            Declaration.FunctionDeclaration { Function.Declaration: { Arguments.Count: 0 } value })
        {
            return
                CollectStaticListMembers(
                    value.Expression,
                    reference =>
                    SccValidation.Native(reference)
                    ?
                    null
                    :
                    UnitConstruction.Lookup(constant.Unit, reference, isType: false),
                    members,
                    ref fuel);
        }

        var call =
            expression is Ast.OperatorApplication operation &&
            operation.Operator.Contains('.', StringComparison.Ordinal)
            ?
            new Ast.Application(
                new Ast.Identifier(DeclQualifiedName.FromString(operation.Operator)),
                [
                operation.Left,
                operation.Right
                ])
            :
            expression as Ast.Application;

        if (call is not { Function: Ast.Identifier function, Arguments: [var first, var second] })
            return false;

        if (function.QualifiedName.DeclName is "cons" &&
            IsBundledListOperation(resolve(function.QualifiedName), "cons"))
        {
            if (members.Count + 1 >= StackInstruction.ConstantMembershipLimit || !IsStaticMembershipItem(first))
                return false;

            members.Add(first);
            return CollectStaticListMembers(second, resolve, members, ref fuel);
        }

        if (function.QualifiedName.DeclName is "range" &&
            IsBundledListOperation(resolve(function.QualifiedName), "range") &&
            TryGetIntegerLiteralValue(first) is { } lower && TryGetIntegerLiteralValue(second) is { } upper &&
            upper - lower + 1 < StackInstruction.ConstantMembershipLimit - members.Count)
        {
            for (var number = lower; number <= upper; number++)
                members.Add(BuildIntegerLiteral(number));

            return true;
        }

        return false;
    }

    private static bool IsStaticMembershipItem(Ast expression)
    {
        if (expression is Ast.IntegerLiteral or Ast.StringLiteral or Ast.CharLiteral or Ast.UnitExpr or
            Ast.Negation { Expression: Ast.IntegerLiteral } or
            Ast.Identifier { QualifiedName: { Namespaces: ["Basics"], DeclName: "True" or "False" } })
        {
            return true;
        }

        if (expression is Ast.TupledExpression tuple)
            return tuple.Elements.All(IsStaticMembershipItem);

        if (expression is Ast.ListExpr list)
            return list.Elements.All(IsStaticMembershipItem);

        return expression is Ast.RecordExpr record && record.Fields.All(field => IsStaticMembershipItem(field.Value));
    }
}
