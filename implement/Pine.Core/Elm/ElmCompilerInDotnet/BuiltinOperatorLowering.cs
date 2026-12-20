using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Numerics;
using System.Threading;

using AbstractSyntax = Pine.Core.Elm.Syntax.Abstract;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>
/// Rewrites canonicalized Elm syntax so builtin operators and selected core arithmetic helpers
/// are expressed in a form that later compilation stages can map directly to Pine builtins.
/// <para>
/// This stage operates exclusively on the abstract Elm syntax model
/// (<see cref="AbstractSyntax"/>): there is no source-location
/// tracking, no concrete-syntax <c>Node&lt;T&gt;</c> wrapper, and no bridging/conversion to or
/// from a legacy syntax model. Callers are expected to supply and receive
/// declarations already expressed in the abstract model.
/// </para>
/// </summary>
public static partial class BuiltinOperatorLowering
{
    /// <summary>All operator-lowering switches; both participate in cache identity.</summary>
    public sealed record Configuration(
        bool LowerBuiltinOperators,
        bool LowerElmCoreBasics);

    /// <summary>
    /// Enumerates the Elm operators recognized by the lowering stage.
    /// Each member represents a distinct lowering strategy, not a Pine builtin name.
    /// </summary>
    private enum LoweredOperator
    {
        IntAdd,
        IntSub,
        IntMul,
        Equal,
        NotEqual,
        IntLt,
        IntGt,
        IntLe,
        IntGe,
        BoolAnd,
        BoolOr,
        Append,
    }

    private record RewriteContext(
        Configuration Configuration,
        string CurrentModuleName,
        ImmutableDictionary<string, int> ParameterNames,
        ImmutableDictionary<string, TypeInference.InferredType> ParameterTypes,
        ImmutableDictionary<string, TypeInference.InferredType> LocalBindingTypes,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo> FunctionTypes,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> AliasTypes,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.ChoiceTypeDefinition> ChoiceTypeDefinitions,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>> ConstructorArgumentTypes,
        TypeInference.FunctionInferenceEnvironment InferenceEnvironment,
        Func<DeclQualifiedName, UnitExport?>? ResolveValue = null);

    /// <summary>
    /// Applies builtin-operator lowering to a flat dictionary of Elm declarations
    /// (in the abstract syntax model) that have already passed earlier syntax optimization stages.
    /// </summary>
    /// <param name="declarations">The flat declaration dictionary to rewrite.</param>
    /// <param name="cancellationToken">Cancellation for this pass, never retained in cached values.</param>
    /// <returns>The rewritten declarations, or an error message.</returns>
    public static Result<string, ImmutableDictionary<DeclQualifiedName, Declaration>> Apply(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations,
        CancellationToken cancellationToken = default) =>
        Apply(
            declarations,
            new Configuration(
                LowerBuiltinOperators: true,
                LowerElmCoreBasics: false),
            cancellationToken);

    internal static Result<string, ImmutableDictionary<DeclQualifiedName, Declaration>> ApplyElmCoreBasics(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations) =>
        Apply(
            declarations,
            new Configuration(
                LowerBuiltinOperators: false,
                LowerElmCoreBasics: true));

    /// <summary>Applies an explicit lowering configuration to execution-local declarations.</summary>
    public static Result<string, ImmutableDictionary<DeclQualifiedName, Declaration>> Apply(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations,
        Configuration configuration,
        CancellationToken cancellationToken = default,
        IReadOnlySet<DeclQualifiedName>? selectedFunctions = null)
    {
        cancellationToken.ThrowIfCancellationRequested();

        if (!configuration.LowerBuiltinOperators &&
            !configuration.LowerElmCoreBasics)
        {
            return declarations;
        }

        var lowering = new LoweringContext(declarations, configuration);

        var resultBuilder =
            ImmutableDictionary.CreateBuilder<DeclQualifiedName, Declaration>();

        foreach (var (key, decl) in declarations)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (selectedFunctions is not null && !selectedFunctions.Contains(key) ||
                decl is not Declaration.FunctionDeclaration)
            {
                resultBuilder[key] = decl;
                continue;
            }

            resultBuilder[key] = lowering.Rewrite(key, decl);

            cancellationToken.ThrowIfCancellationRequested();

        }

        return resultBuilder.ToImmutable();
    }

    internal sealed class SccLowering
    {
        private readonly DeclarationUnitCache _cache;

        private readonly LoweringContext _lowering;

        public SccLowering(IEnumerable<SccModel> models, Configuration configuration, DeclarationUnitCache cache)
        {
            _cache = cache;
            var declarations = ImmutableDictionary.CreateBuilder<DeclQualifiedName, Declaration>();

            foreach (var model in models)
            {
                var view = SccCompiler.View(model, cache);

                foreach (var entry in view.DependencyMetadata.Concat(view.OwnDeclarations))
                    declarations[entry.Key] = entry.Value;
            }

            _lowering = new(declarations.ToImmutable(), configuration);
        }

        public ImmutableDictionary<string, Declaration> Rewrite(SccModel model)
        {
            var view = SccCompiler.View(model, _cache);

            UnitExport? ResolveValue(DeclQualifiedName projected) =>
                view.InwardValues.TryGetValue(projected, out var inward)
                ?
                UnitConstruction.Lookup(model, inward, isType: false)
                :
                null;

            return
                SccValidation.Members(model).ToImmutableDictionary(
                    entry => entry.Key,
                    entry =>
                    {
                        if (entry.Value is not Declaration.FunctionDeclaration)
                            return entry.Value;

                        var name = UnitConstruction.MemberName(new(model, entry.Key), entry.Key);

                        return
                            Canonicalize.MapNames(
                                _lowering.Rewrite(name, view.OwnDeclarations[name], ResolveValue),
                                (reference, isType) =>
                                {
                                    if (SccValidation.Native(reference))
                                        return reference;

                                    var names = isType ? view.InwardTypes : view.InwardValues;

                                    return
                                        names.TryGetValue(reference, out var inward)
                                        ?
                                        inward
                                        :
                                        throw new ArgumentException(
                                            "Operator lowering introduced an unbound reference: " + reference);
                                });
                    },
                    StringComparer.Ordinal);
        }
    }

    private sealed class LoweringContext
    {
        private readonly Configuration _configuration;

        private readonly TypeInference.FunctionInferenceEnvironment _environment;

        private readonly IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo> _functions;

        private readonly IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> _aliases;

        private readonly IReadOnlyDictionary<DeclQualifiedName, TypeInference.ChoiceTypeDefinition> _choices;

        private readonly IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>> _constructors;

        public LoweringContext(
            ImmutableDictionary<DeclQualifiedName, Declaration> declarations, Configuration configuration)
        {
            _configuration = configuration;
            _environment = new(BuildFunctionSignatures(declarations));
            _functions = BuildFunctionTypes(declarations, _environment);
            _aliases = BuildAliasTypes(declarations);
            _choices = TypeInference.BuildChoiceTypeDefinitions(declarations);
            _constructors = BuildConstructorArgumentTypes(_choices, _aliases);
        }

        public Declaration Rewrite(
            DeclQualifiedName name, Declaration declaration, Func<DeclQualifiedName, UnitExport?>? resolveValue = null) =>
            RewriteDeclaration(
                declaration,
                _configuration,
                string.Join(".", name.Namespaces),
                _functions,
                _aliases,
                _choices,
                _constructors,
                _environment,
                resolveValue);
    }

    private static Declaration RewriteDeclaration(
        Declaration declaration,
        Configuration configuration,
        string moduleName,
        IReadOnlyDictionary<DeclQualifiedName, FunctionTypeInfo> functionTypes,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> aliasTypes,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.ChoiceTypeDefinition> choiceTypeDefinitions,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>> constructorArgumentTypes,
        TypeInference.FunctionInferenceEnvironment inferenceEnvironment,
        Func<DeclQualifiedName, UnitExport?>? resolveValue)
    {
        if (declaration is not Declaration.FunctionDeclaration functionDeclaration)
            return declaration;

        var implementation = functionDeclaration.Function.Declaration;

        var inferred =
            TypeInference.InferFunctionDeclarationType(
                implementation.Expression,
                implementation.Arguments,
                moduleName,
                inferenceEnvironment);

        var usageParameterTypes =
            TypeInference.ExtractTypeConstraintsFromFunctionApplications(
                implementation.Expression,
                functionTypes,
                moduleName,
                inferred.parameterTypes);

        var explicitParameterTypes =
            ExpandAliasTypes(
                BuildExplicitParameterTypes(functionDeclaration.Function),
                aliasTypes);

        var context =
            new RewriteContext(
                Configuration: configuration,
                CurrentModuleName: moduleName,
                ParameterNames: BuildParameterNames(implementation.Arguments),
                ParameterTypes:
                explicitParameterTypes.Count > 0
                ?
                explicitParameterTypes.ToImmutableDictionary(kvp => kvp.Key, kvp => kvp.Value)
                :
                ExpandAliasTypes(usageParameterTypes, aliasTypes),
                LocalBindingTypes: [],
                FunctionTypes: functionTypes,
                AliasTypes: aliasTypes,
                ChoiceTypeDefinitions: choiceTypeDefinitions,
                ConstructorArgumentTypes: constructorArgumentTypes,
                InferenceEnvironment: inferenceEnvironment,
                ResolveValue: resolveValue);

        var expectedReturnType =
            TypeInference.GetFunctionReturnType(functionDeclaration.Function) is { } explicitReturnType &&
            explicitReturnType is not TypeInference.InferredType.UnknownType
            ?
            explicitReturnType
            :
            inferred.returnType;

        var rewrittenImplementation =
            implementation with
            {
                Expression = RewriteExpression(implementation.Expression, context, expectedReturnType)
            };

        return
            new Declaration.FunctionDeclaration(
                functionDeclaration.Function with
                {
                    Declaration = rewrittenImplementation
                });
    }

    private static AbstractSyntax.Expression RewriteExpression(
        AbstractSyntax.Expression expression,
        RewriteContext context,
        TypeInference.InferredType? expectedType = null)
    {
        var expandedExpectedType = ExpandAliasType(expectedType, context.AliasTypes);

        return
            expression switch
            {
                AbstractSyntax.Expression.Application application =>
                RewriteApplication(application, context, expandedExpectedType),

                AbstractSyntax.Expression.IfBlock ifBlock =>
                new AbstractSyntax.Expression.IfBlock(
                    RewriteExpression(ifBlock.Condition, context),
                    RewriteExpression(ifBlock.ThenBlock, context, expandedExpectedType),
                    RewriteExpression(ifBlock.ElseBlock, context, expandedExpectedType)),

                AbstractSyntax.Expression.CaseExpression caseExpression =>
                RewriteCaseExpression(caseExpression, context, expandedExpectedType),

                AbstractSyntax.Expression.LetExpression letExpression =>
                RewriteLetExpression(letExpression, context, expandedExpectedType),

                AbstractSyntax.Expression.LambdaExpression lambdaExpression =>
                RewriteLambda(lambdaExpression, context, expandedExpectedType),

                AbstractSyntax.Expression.ListExpr listExpression =>
                new AbstractSyntax.Expression.ListExpr(
                    [
                    ..listExpression.Elements.Select(
                        element =>
                        RewriteExpression(
                            element,
                            context,
                            expandedExpectedType is TypeInference.InferredType.ListType listType
                            ?
                            listType.ElementType
                            :
                            null))
                    ]),

                AbstractSyntax.Expression.TupledExpression tupleExpression =>
                new AbstractSyntax.Expression.TupledExpression(
                    [.. tupleExpression.Elements.Select(element => RewriteExpression(element, context))]),

                AbstractSyntax.Expression.RecordExpr recordExpression =>
                new AbstractSyntax.Expression.RecordExpr(
                    [
                    .. recordExpression.Fields.Select(
                        field =>
                        new RecordSetter(
                            field.FieldName,
                            field.FieldNameValue,
                            RewriteExpression(
                                field.Value,
                                context,
                                expandedExpectedType is TypeInference.InferredType.RecordType expectedRecordType
                                ?
                                expectedRecordType.Fields
                                .FirstOrDefault(expectedField => expectedField.FieldName == field.FieldName)
                                .FieldType
                                :
                                null)))
                    ]),

                AbstractSyntax.Expression.RecordUpdateExpression recordUpdate =>
                new AbstractSyntax.Expression.RecordUpdateExpression(
                    recordUpdate.RecordName,
                    [
                    .. recordUpdate.Fields.Select(
                        field =>
                        new RecordSetter(
                            field.FieldName,
                            field.FieldNameValue,
                            RewriteExpression(field.Value, context)))
                    ]),

                AbstractSyntax.Expression.RecordAccess recordAccess =>
                new AbstractSyntax.Expression.RecordAccess(
                    RewriteExpression(recordAccess.Record, context),
                    recordAccess.FieldName,
                    recordAccess.FieldNameValue),

                AbstractSyntax.Expression.Negation negation =>
                RewriteNegation(negation, context, expandedExpectedType),

                AbstractSyntax.Expression.OperatorApplication operatorApplication when operatorApplication.Operator.Contains('.') =>
                RewriteApplication(
                    new AbstractSyntax.Expression.Application(
                        new AbstractSyntax.Expression.Identifier(
                            DeclQualifiedName.FromString(operatorApplication.Operator)),
                        [operatorApplication.Left, operatorApplication.Right]),
                    context,
                    expandedExpectedType),

                AbstractSyntax.Expression.OperatorApplication operatorApplication =>
                new AbstractSyntax.Expression.OperatorApplication(
                    operatorApplication.Operator,
                    operatorApplication.Direction,
                    RewriteExpression(operatorApplication.Left, context),
                    RewriteExpression(operatorApplication.Right, context)),

                _ =>
                expression
            };
    }

    private static AbstractSyntax.Expression RewriteNegation(
        AbstractSyntax.Expression.Negation negation,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        var rewritten =
            new AbstractSyntax.Expression.Negation(
                RewriteExpression(negation.Expression, context, expectedType));

        return
            context.Configuration.LowerBuiltinOperators
            ?
            TryLowerNegation(rewritten, operand => InferExpressionType(operand, context), expectedType) ?? rewritten
            :
            rewritten;
    }

    internal static AbstractSyntax.Expression? TryLowerNegation(
        AbstractSyntax.Expression.Negation negation,
        System.Func<AbstractSyntax.Expression, TypeInference.InferredType> infer,
        TypeInference.InferredType? expectedType = null)
    {
        if (negation.Expression is AbstractSyntax.Expression.IntegerLiteral literal)
            return BuildIntegerLiteral(-literal.Value);

        return
            expectedType is TypeInference.InferredType.IntType ||
            infer(negation.Expression) is TypeInference.InferredType.IntType
            ?
            BuildIntNegationApplication(negation.Expression)
            :
            null;
    }

    private static AbstractSyntax.Expression.CaseExpression RewriteCaseExpression(
        AbstractSyntax.Expression.CaseExpression caseExpression,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        var scrutineeType =
            InferExpressionType(caseExpression.Expression, context);

        var rewrittenCases = new List<Case>(caseExpression.Cases.Count);

        foreach (var caseItem in caseExpression.Cases)
        {
            var constructorArgumentTypes = context.ConstructorArgumentTypes;

            if (scrutineeType is not null &&
                caseItem.Pattern is Pattern.NamedPattern namedPattern)
            {
                var constructorName =
                    DeclQualifiedName.Create(
                        namedPattern.Name.ModuleName,
                        namedPattern.Name.Name);

                if (context.FunctionTypes.TryGetValue(constructorName, out var constructorType))
                {
                    constructorArgumentTypes =
                        constructorArgumentTypes
                        .ToImmutableDictionary()
                        .SetItem(
                            constructorName,
                            TypeInference.SpecializeTypesFromMatch(
                                constructorType.ReturnType,
                                scrutineeType,
                                constructorType.ParameterTypes));
                }
            }

            var caseLocalBindingTypes =
                TypeInference.ExtractPatternBindingTypesWithConstructors(
                    caseItem.Pattern,
                    constructorArgumentTypes,
                    context.LocalBindingTypes);

            if (scrutineeType is not null)
            {
                caseLocalBindingTypes =
                    TypeInference.ExtractPatternBindingTypesFromInferred(
                        caseItem.Pattern,
                        scrutineeType,
                        caseLocalBindingTypes,
                        constructorArgumentTypes);
            }

            rewrittenCases.Add(
                new Case(
                    caseItem.Pattern,
                    RewriteExpression(
                        caseItem.Expression,
                        context with { LocalBindingTypes = caseLocalBindingTypes },
                        expectedType)));
        }

        return
            new AbstractSyntax.Expression.CaseExpression(
                RewriteExpression(caseExpression.Expression, context),
                rewrittenCases);
    }

    private static AbstractSyntax.Expression RewriteApplication(
        AbstractSyntax.Expression.Application application,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        if (context.Configuration.LowerBuiltinOperators &&
            TryLowerStaticListMembership(application, context) is { } membership)
        {
            return membership;
        }

        if (context.Configuration.LowerBuiltinOperators &&
            TryGetAppendOperands(application) is not null)
        {
            var operands = CollectAppendOperands(application);

            var stringType =
                expectedType as TypeInference.InferredType.StringType ??
                operands.Select(operand => InferExpressionType(operand, context))
                .OfType<TypeInference.InferredType.StringType>().FirstOrDefault();

            if (stringType is not null)
            {
                return
                    BuildStringAppendApplication(
                        operands.Select(operand => RewriteExpression(operand, context, stringType)));
            }
        }

        var functionExpectedType =
            expectedType ?? new TypeInference.InferredType.UnknownType();

        for (var argumentIndex = application.Arguments.Count - 1; argumentIndex >= 0; argumentIndex--)
        {
            functionExpectedType =
                new TypeInference.InferredType.FunctionType(
                    InferExpressionType(application.Arguments[argumentIndex], context),
                    functionExpectedType);
        }

        var rewrittenFunction =
            RewriteExpression(application.Function, context, functionExpectedType);

        var expectedArgumentTypes = GetExpectedArgumentTypes(application, context, expectedType);

        var rewrittenArguments = new List<AbstractSyntax.Expression>(application.Arguments.Count);

        for (var i = 0; i < application.Arguments.Count; i++)
        {
            rewrittenArguments.Add(
                RewriteExpression(
                    application.Arguments[i],
                    context,
                    expectedArgumentTypes.ElementAtOrDefault(i)));
        }

        var rewrittenApplication =
            new AbstractSyntax.Expression.Application(rewrittenFunction, rewrittenArguments);

        if (context.Configuration.LowerBuiltinOperators)
        {
            while (TryLowerPipe(rewrittenApplication) is { } loweredPipe)
                rewrittenApplication = loweredPipe;
        }

        rewrittenFunction = rewrittenApplication.Function;
        rewrittenArguments = [.. rewrittenApplication.Arguments];

        if (context.Configuration.LowerElmCoreBasics &&
            rewrittenApplication.Function is AbstractSyntax.Expression.Identifier
            {
                QualifiedName.Namespaces: ["Basics"],
                QualifiedName.DeclName: "min" or "max" or "negate" or "abs" or "clamp"
            })
        {
            var argumentTypes =
                rewrittenArguments
                .Select(argument => InferExpressionType(argument, context))
                .ToList();

            if (ElmCoreBasicsLowering.TryLowerApplication(
                rewrittenApplication,
                argumentTypes,
                expectedType) is { } loweredCoreBasics)
            {
                return loweredCoreBasics;
            }
        }

        if (rewrittenArguments.Count is 2)
        {
            var left = rewrittenArguments[0];
            var right = rewrittenArguments[1];

            var leftType =
                InferExpressionType(left, context);

            var rightType =
                InferExpressionType(right, context);

            if (!context.Configuration.LowerBuiltinOperators ||
                TryMapBuiltinOperator(rewrittenFunction) is not { } loweredOp)
            {
                return rewrittenApplication;
            }

            if (TryLowerNumericAndAppend(loweredOp, left, right, leftType, rightType, expectedType) is { } loweredNumeric)
                return loweredNumeric;

            if (loweredOp is LoweredOperator.Equal)
            {
                if (IsEmptyList(left) ||
                    IsEmptyList(right) ||
                    ProvesPrimitiveEqualityBuiltin(left, leftType, right, rightType, context))
                {
                    return
                        BuildBuiltinApplication(
                            "equal",
                            left,
                            right);
                }

            }
            else if (loweredOp is LoweredOperator.NotEqual)
            {
                if (IsEmptyList(left) ||
                    IsEmptyList(right) ||
                    ProvesPrimitiveEqualityBuiltin(left, leftType, right, rightType, context))
                {
                    // Lower `a /= b` (and the equivalent `Basics.neq a b`) to
                    //   `if Pine_builtin.equal [ a, b ] then Basics.False else Basics.True`
                    // when the operand type supports primitive equality. Mirrors the
                    // `LoweredOperator.Equal` branch above; the `if-then-else` form
                    // (rather than e.g. `Pine_kernel.equal [ Pine_kernel.equal [a, b], False ]`)
                    // matches the canonical lowering style used for `&&` / `||`,
                    // composes cleanly with downstream constant-folding on Bool, and
                    // sidesteps the FalseValue / TrueValue / skip-byte representational
                    // collision documented in PineKernelValues.
                    var equalApplication =
                        BuildBuiltinApplication(
                            "equal",
                            left,
                            right);

                    return
                        BuildIfBlock(
                            equalApplication,
                            BuildBasicsBoolReference(value: false),
                            BuildBasicsBoolReference(value: true));
                }

            }
            else if (loweredOp is LoweredOperator.IntLt or LoweredOperator.IntGt or LoweredOperator.IntLe or LoweredOperator.IntGe)
            {
                if (ProvesIntegerBuiltin(leftType, rightType))
                {
                    return
                        BuildIntComparisonApplication(
                            loweredOp,
                            left,
                            right);
                }

            }
            else if (loweredOp is LoweredOperator.BoolAnd)
            {
                if (TryMergeChainedIntIsSortedAsc(left, right) is { } merged)
                {
                    return merged;
                }

                if (right is AbstractSyntax.Expression.IfBlock conditional &&
                    conditional.ElseBlock.Equals(BuildBasicsBoolReference(value: false)) &&
                    TryMergeChainedIntIsSortedAsc(left, conditional.Condition, constantBoundsOnly: true) is { } mergedCondition)
                {
                    return conditional with { Condition = mergedCondition };
                }

                // Lower `a && b` to `if a then b else False`. This expresses the
                // short-circuiting semantics of `&&` directly in terms of the
                // primitive conditional expression and gives downstream stages a
                // single canonical form to optimize (e.g., constant folding when
                // `a` reduces to a literal Bool).
                return
                    BuildIfBlock(
                        left,
                        right,
                        BuildBasicsBoolReference(value: false));
            }
            else if (loweredOp is LoweredOperator.BoolOr)
            {
                // Lower `a || b` to `if a then True else b`. As with `&&`, this
                // makes the short-circuiting semantics of `||` explicit.
                return
                    BuildIfBlock(
                        left,
                        BuildBasicsBoolReference(value: true),
                        right);
            }
        }

        return rewrittenApplication;
    }

    /// <summary>Selects numeric and append implementations on AST before IR conversion, even when syntax optimization is disabled.</summary>
    internal static AbstractSyntax.Expression? TryLowerNumericAndAppend(
        AbstractSyntax.Expression expression,
        System.Func<AbstractSyntax.Expression, TypeInference.InferredType> infer)
    {
        AbstractSyntax.Expression function;
        AbstractSyntax.Expression left;
        AbstractSyntax.Expression right;

        if (expression is AbstractSyntax.Expression.Application { Arguments.Count: 2 } application)
        {
            function = application.Function;
            left = application.Arguments[0];
            right = application.Arguments[1];
        }
        else if (expression is AbstractSyntax.Expression.OperatorApplication operation)
        {
            function = new AbstractSyntax.Expression.PrefixOperator(operation.Operator);
            left = operation.Left;
            right = operation.Right;
        }
        else
        {
            return null;
        }

        if (TryMapBuiltinOperator(function) is not { } operationKind ||
            operationKind is not (LoweredOperator.IntAdd or LoweredOperator.IntSub or
                LoweredOperator.IntMul or LoweredOperator.Append))
        {
            return null;
        }

        var leftType = infer(left);
        var rightType = infer(right);

        var resultType =
            operationKind is LoweredOperator.Append || ProvesIntegerBuiltin(leftType, rightType)
            ?
            null
            :
            infer(expression);

        return TryLowerNumericAndAppend(operationKind, left, right, leftType, rightType, resultType);
    }

    private static AbstractSyntax.Expression? TryLowerNumericAndAppend(
        LoweredOperator operation,
        AbstractSyntax.Expression left,
        AbstractSyntax.Expression right,
        TypeInference.InferredType leftType,
        TypeInference.InferredType rightType,
        TypeInference.InferredType? resultType)
    {
        if (operation is LoweredOperator.Append)
        {
            if (leftType is TypeInference.InferredType.StringType ||
                rightType is TypeInference.InferredType.StringType)
            {
                return BuildStringAppendApplication([left, right]);
            }

            if (leftType is TypeInference.InferredType.ListType ||
                rightType is TypeInference.InferredType.ListType)
            {
                return BuildBuiltinApplication("concat", left, right);
            }

            return null;
        }

        if (resultType is not TypeInference.InferredType.IntType && !ProvesIntegerBuiltin(leftType, rightType))
            return null;

        return operation switch
        {
            LoweredOperator.IntAdd => BuildBuiltinApplication("int_add", left, right),
            LoweredOperator.IntSub => BuildBuiltinSubtractionApplication(left, right),
            LoweredOperator.IntMul => BuildBuiltinApplication("int_mul", left, right),

            _ =>
            null
        };
    }

    /// <summary>
    /// Lowers saturated pipe operators to plain applications, appending the piped value to any
    /// arguments already applied to the function.
    /// </summary>
    private static AbstractSyntax.Expression.Application? TryLowerPipe(
        AbstractSyntax.Expression.Application application)
    {
        if (application.Function is not AbstractSyntax.Expression.Identifier
            {
                QualifiedName.Namespaces: ["Basics"],
                QualifiedName.DeclName: "apR" or "apL"
            } pipeIdentifier ||
            application.Arguments.Count < 2)
        {
            return null;
        }

        if (pipeIdentifier.QualifiedName.DeclName is "apR")
        {
            return
                ApplyPipeArguments(
                    application.Arguments[1],
                    [application.Arguments[0], .. application.Arguments.Skip(2)]);
        }

        return
            ApplyPipeArguments(
                application.Arguments[0],
                [.. application.Arguments.Skip(1)]);
    }

    private static AbstractSyntax.Expression.Application ApplyPipeArguments(
        AbstractSyntax.Expression function,
        IReadOnlyList<AbstractSyntax.Expression> arguments)
    {
        if (function is AbstractSyntax.Expression.Application existingApplication)
        {
            return
                new AbstractSyntax.Expression.Application(
                    existingApplication.Function,
                    [.. existingApplication.Arguments, .. arguments]);
        }

        return new AbstractSyntax.Expression.Application(function, arguments);
    }

    private static bool IsEmptyList(AbstractSyntax.Expression expression) =>
        expression is AbstractSyntax.Expression.ListExpr { Elements.Count: 0 };

    private static bool ProvesIntegerBuiltin(
        TypeInference.InferredType leftType,
        TypeInference.InferredType rightType) =>
        (leftType is TypeInference.InferredType.IntType &&
        (rightType is TypeInference.InferredType.IntType or TypeInference.InferredType.NumberType)) ||
        (rightType is TypeInference.InferredType.IntType &&
        (leftType is TypeInference.InferredType.IntType or TypeInference.InferredType.NumberType));

    private static bool ProvesPrimitiveEqualityBuiltin(
        AbstractSyntax.Expression left,
        TypeInference.InferredType leftType,
        AbstractSyntax.Expression right,
        TypeInference.InferredType rightType,
        RewriteContext context) =>
        ExpressionSupportsPrimitiveEquality(left, leftType, context) ||
        ExpressionSupportsPrimitiveEquality(right, rightType, context);

    private static bool ExpressionSupportsPrimitiveEquality(
        AbstractSyntax.Expression expression,
        TypeInference.InferredType type,
        RewriteContext context) =>
        TypeSupportsPrimitiveEquality(type, context, []) ||
        IsPayloadFreeChoiceTag(expression, context);

    private static bool IsPayloadFreeChoiceTag(
        AbstractSyntax.Expression expression,
        RewriteContext context)
    {
        if (expression is not AbstractSyntax.Expression.Identifier identifier)
            return false;

        var qualifiedName =
            identifier.QualifiedName.Namespaces.Count > 0
            ?
            QualifiedNameHelper.ToDeclQualifiedName(
                identifier.QualifiedName.Namespaces,
                identifier.QualifiedName.DeclName)
            :
            QualifiedNameHelper.FromQualifiedNameString(
                context.CurrentModuleName + "." + identifier.QualifiedName.DeclName);

        return
            context.ChoiceTypeDefinitions.Any(
                choiceType =>
                choiceType.Key.Namespaces.SequenceEqual(qualifiedName.Namespaces) &&
                choiceType.Value.Constructors.Any(
                    constructor =>
                    constructor.TagName == qualifiedName.DeclName &&
                    constructor.ArgumentTypes.Count is 0));
    }

    /// <summary>
    /// Returns <c>true</c> when Pine structural equality has the same semantics as Elm
    /// <c>==</c> for the given type.
    /// <para>
    /// The <paramref name="visiting"/> map prevents infinite recursion when a choice type
    /// refers to itself and rejects recursive occurrences with different type arguments.
    /// </para>
    /// </summary>
    private static bool TypeSupportsPrimitiveEquality(
        TypeInference.InferredType type,
        RewriteContext context,
        Dictionary<DeclQualifiedName, TypeInference.InferredType.ChoiceType> visiting)
    {
        switch (type)
        {
            case TypeInference.InferredType.IntType:
            case TypeInference.InferredType.StringType:
            case TypeInference.InferredType.CharType:
            case TypeInference.InferredType.BoolType:
                return true;

            case TypeInference.InferredType.FloatType:
            case TypeInference.InferredType.NumberType:
            case TypeInference.InferredType.TypeVariable:
            case TypeInference.InferredType.UnknownType:
            case TypeInference.InferredType.FunctionType:
            case TypeInference.InferredType.OpenRecordType:
                return false;

            case TypeInference.InferredType.TupleType tupleType:
                return
                    tupleType.ElementTypes.All(
                        elementType => TypeSupportsPrimitiveEquality(elementType, context, visiting));

            case TypeInference.InferredType.ListType listType:
                return TypeSupportsPrimitiveEquality(listType.ElementType, context, visiting);

            case TypeInference.InferredType.RecordType recordType:
                return
                    recordType.Fields.All(
                        field => TypeSupportsPrimitiveEquality(field.FieldType, context, visiting));

            case TypeInference.InferredType.ChoiceType choiceType:
                {
                    var qualifiedName =
                        QualifiedNameHelper.ToDeclQualifiedName(choiceType.ModuleName, choiceType.TypeName);

                    // First expand aliases — the ChoiceType might actually be an alias for a concrete type.
                    if (context.AliasTypes.ContainsKey(qualifiedName))
                    {
                        if (!visiting.TryAdd(qualifiedName, choiceType))
                            return false;

                        try
                        {
                            return
                                TypeSupportsPrimitiveEquality(
                                    TypeInference.ExpandTypeAliases(choiceType, context.AliasTypes),
                                    context,
                                    visiting);
                        }
                        finally
                        {
                            visiting.Remove(qualifiedName);
                        }
                    }

                    // Recognize List.List as a list type: safe if its element type is safe.
                    if (choiceType.ModuleName is ["List"] && choiceType.TypeName is "List" &&
                        choiceType.TypeArguments.Count is 1)
                    {
                        return TypeSupportsPrimitiveEquality(choiceType.TypeArguments[0], context, visiting);
                    }

                    if (!context.ChoiceTypeDefinitions.TryGetValue(qualifiedName, out var definition))
                        return false;

                    // Runtime equality interprets these tags as collections, independently of source modules.
                    if (definition.Constructors.Any(
                        constructor =>
                        constructor.TagName is "RBNode_elm_builtin" or "RBEmpty_elm_builtin" or "Set_elm_builtin"))
                    {
                        return false;
                    }

                    // Guard against infinite recursion for recursive types.
                    if (visiting.TryGetValue(qualifiedName, out var activeChoiceType))
                        return InferredTypesAreEquivalent(activeChoiceType, choiceType);

                    visiting.Add(qualifiedName, choiceType);

                    try
                    {
                        var declaredChoiceType =
                            new TypeInference.InferredType.ChoiceType(
                                choiceType.ModuleName,
                                choiceType.TypeName,
                                [
                                .. definition.TypeParameters
                                .Select(
                                    typeParameter =>
                                    new TypeInference.InferredType.TypeVariable(typeParameter))
                                ]);

                        return
                            definition.Constructors.All(
                                ctor =>
                                TypeInference.SpecializeTypesFromMatch(
                                    declaredChoiceType,
                                    choiceType,
                                    ctor.ArgumentTypes)
                                .All(
                                    argType =>
                                    TypeSupportsPrimitiveEquality(argType, context, visiting)));
                    }
                    finally
                    {
                        visiting.Remove(qualifiedName);
                    }
                }

            default:
                throw new System.NotImplementedException(
                    nameof(TypeSupportsPrimitiveEquality) + " does not handle inferred type variant: " +
                    type.GetType().Name);
        }
    }

    private static bool InferredTypesAreEquivalent(
        TypeInference.InferredType left,
        TypeInference.InferredType right)
    {
        switch (left)
        {
            case TypeInference.InferredType.IntType:
                return right is TypeInference.InferredType.IntType;

            case TypeInference.InferredType.FloatType:
                return right is TypeInference.InferredType.FloatType;

            case TypeInference.InferredType.StringType:
                return right is TypeInference.InferredType.StringType;

            case TypeInference.InferredType.CharType:
                return right is TypeInference.InferredType.CharType;

            case TypeInference.InferredType.BoolType:
                return right is TypeInference.InferredType.BoolType;

            case TypeInference.InferredType.NumberType:
                return right is TypeInference.InferredType.NumberType;

            case TypeInference.InferredType.TupleType leftTuple:
                return
                    right is TypeInference.InferredType.TupleType rightTuple &&
                    leftTuple.ElementTypes.Count == rightTuple.ElementTypes.Count &&
                    leftTuple.ElementTypes
                    .Zip(rightTuple.ElementTypes)
                    .All(pair => InferredTypesAreEquivalent(pair.First, pair.Second));

            case TypeInference.InferredType.RecordType leftRecord:
                return
                    right is TypeInference.InferredType.RecordType rightRecord &&
                    RecordFieldsAreEquivalent(leftRecord.Fields, rightRecord.Fields);

            case TypeInference.InferredType.OpenRecordType leftOpenRecord:
                return
                    right is TypeInference.InferredType.OpenRecordType rightOpenRecord &&
                    leftOpenRecord.ExtensionVariable == rightOpenRecord.ExtensionVariable &&
                    RecordFieldsAreEquivalent(leftOpenRecord.KnownFields, rightOpenRecord.KnownFields);

            case TypeInference.InferredType.FunctionType leftFunction:
                return
                    right is TypeInference.InferredType.FunctionType rightFunction &&
                    InferredTypesAreEquivalent(leftFunction.ArgumentType, rightFunction.ArgumentType) &&
                    InferredTypesAreEquivalent(leftFunction.ReturnType, rightFunction.ReturnType);

            case TypeInference.InferredType.ListType leftList:
                return
                    right is TypeInference.InferredType.ListType rightList &&
                    InferredTypesAreEquivalent(leftList.ElementType, rightList.ElementType);

            case TypeInference.InferredType.ChoiceType leftChoice:
                return
                    right is TypeInference.InferredType.ChoiceType rightChoice &&
                    leftChoice.ModuleName.SequenceEqual(rightChoice.ModuleName) &&
                    leftChoice.TypeName == rightChoice.TypeName &&
                    leftChoice.TypeArguments.Count == rightChoice.TypeArguments.Count &&
                    leftChoice.TypeArguments
                    .Zip(rightChoice.TypeArguments)
                    .All(pair => InferredTypesAreEquivalent(pair.First, pair.Second));

            case TypeInference.InferredType.TypeVariable leftVariable:
                return
                    right is TypeInference.InferredType.TypeVariable rightVariable &&
                    leftVariable.Name == rightVariable.Name &&
                    leftVariable.Constraint == rightVariable.Constraint;

            case TypeInference.InferredType.UnknownType:
                return right is TypeInference.InferredType.UnknownType;

            default:
                throw new System.NotImplementedException(
                    "InferredTypesAreEquivalent does not handle inferred type variant: " +
                    left.GetType().Name);
        }
    }

    private static bool RecordFieldsAreEquivalent(
        IReadOnlyList<(string FieldName, TypeInference.InferredType FieldType)> leftFields,
        IReadOnlyList<(string FieldName, TypeInference.InferredType FieldType)> rightFields) =>
        leftFields.Count == rightFields.Count &&
        leftFields
        .Zip(rightFields)
        .All(
            pair =>
            pair.First.FieldName == pair.Second.FieldName &&
            InferredTypesAreEquivalent(pair.First.FieldType, pair.Second.FieldType));

    private static AbstractSyntax.Expression RewriteLetExpression(
        AbstractSyntax.Expression.LetExpression letExpression,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        var localBindingTypes = context.LocalBindingTypes.ToBuilder();

        foreach (var declaration in letExpression.Declarations)
        {
            switch (declaration)
            {
                case LetDeclaration.LetFunction letFunction:
                    {
                        var implementation = letFunction.Function.Declaration;

                        localBindingTypes[implementation.Name] =
                            TypeInference.BuildFunctionTypeFromSignatureOrNull(letFunction.Function)
                            ??
                            BuildInferredFunctionType(
                                implementation.Expression,
                                implementation.Arguments,
                                context.CurrentModuleName,
                                context.InferenceEnvironment);

                        break;
                    }

                case LetDeclaration.LetDestructuring letDestructuring:
                    var bindingExpressionType =
                        InferExpressionType(
                            letDestructuring.Expression,
                            context with { LocalBindingTypes = localBindingTypes.ToImmutable() });

                    var bindingsFromPattern =
                        TypeInference.ExtractPatternBindingTypesWithConstructors(
                            letDestructuring.Pattern,
                            context.ConstructorArgumentTypes,
                            localBindingTypes.ToImmutable());

                    bindingsFromPattern =
                        TypeInference.ExtractPatternBindingTypesFromInferred(
                            letDestructuring.Pattern,
                            bindingExpressionType,
                            bindingsFromPattern,
                            context.ConstructorArgumentTypes);

                    localBindingTypes.Clear();
                    localBindingTypes.AddRange(bindingsFromPattern);

                    break;
            }
        }

        foreach (var declaration in letExpression.Declarations)
        {
            if (declaration is LetDeclaration.LetFunction
                {
                    Function.Signature: null,
                    Function.Declaration:
                    {
                        Arguments.Count: 0,
                        Expression: AbstractSyntax.Expression.RecordAccess access
                    } binding
                })
            {
                var type =
                    InferExpressionType(access, context with { LocalBindingTypes = localBindingTypes.ToImmutable() });

                if (type is not TypeInference.InferredType.UnknownType)
                    localBindingTypes[binding.Name] = type;
            }
        }

        var letContext = context with { LocalBindingTypes = localBindingTypes.ToImmutable() };

        var rewrittenDeclarations =
            letExpression.Declarations
            .Select(declaration => RewriteLetDeclaration(declaration, letContext))
            .ToList();

        return
            new AbstractSyntax.Expression.LetExpression(
                rewrittenDeclarations,
                RewriteExpression(letExpression.Expression, letContext, expectedType));
    }

    private static LetDeclaration RewriteLetDeclaration(
        LetDeclaration declaration,
        RewriteContext context)
    {
        return
            declaration switch
            {
                LetDeclaration.LetFunction letFunction =>
                RewriteLetFunctionDeclaration(letFunction, context),

                LetDeclaration.LetDestructuring letDestructuring =>
                new LetDeclaration.LetDestructuring(
                    letDestructuring.Pattern,
                    RewriteExpression(letDestructuring.Expression, context)),

                _ =>
                declaration
            };
    }

    private static LetDeclaration RewriteLetFunctionDeclaration(
        LetDeclaration.LetFunction letFunction,
        RewriteContext context)
    {
        var implementation = letFunction.Function.Declaration;

        var inferred =
            TypeInference.InferFunctionDeclarationType(
                implementation.Expression,
                implementation.Arguments,
                context.CurrentModuleName,
                context.InferenceEnvironment);

        var explicitParameterTypes = BuildExplicitParameterTypes(letFunction.Function);

        explicitParameterTypes =
            ExpandAliasTypes(explicitParameterTypes, context.AliasTypes);

        var nestedContext =
            context with
            {
                ParameterNames = BuildParameterNames(implementation.Arguments),
                ParameterTypes =
                explicitParameterTypes.Count > 0
                ?
                explicitParameterTypes
                :
                inferred.parameterTypes,
                LocalBindingTypes =
                BuildNestedLocalBindingTypes(
                    context,
                    SyntaxAnalysis.CollectNamesBoundByPatterns(implementation.Arguments)),
            };

        var expectedReturnType =
            TypeInference.GetFunctionReturnType(letFunction.Function) is { } explicitReturnType &&
            explicitReturnType is not TypeInference.InferredType.UnknownType
            ?
            explicitReturnType
            :
            inferred.returnType;

        return
            new LetDeclaration.LetFunction(
                letFunction.Function with
                {
                    Declaration =
                    implementation with
                    {
                        Expression = RewriteExpression(implementation.Expression, nestedContext, expectedReturnType)
                    }
                });
    }

    private static AbstractSyntax.Expression.LambdaExpression RewriteLambda(
        AbstractSyntax.Expression.LambdaExpression lambda,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        var inferred =
            TypeInference.InferFunctionDeclarationType(
                lambda.Expression,
                lambda.Arguments,
                context.CurrentModuleName,
                context.InferenceEnvironment);

        var nestedContext =
            context with
            {
                ParameterNames = BuildParameterNames(lambda.Arguments),
                ParameterTypes =
                MergeExpectedLambdaParameterTypes(
                    lambda.Arguments,
                    inferred.parameterTypes,
                    expectedType,
                    context.ConstructorArgumentTypes),
                LocalBindingTypes =
                BuildNestedLocalBindingTypes(
                    context,
                    SyntaxAnalysis.CollectNamesBoundByPatterns(lambda.Arguments)),
            };

        return
            lambda with
            {
                Expression =
                RewriteExpression(
                    lambda.Expression,
                    nestedContext,
                    expectedType is TypeInference.InferredType.FunctionType functionType
                    ?
                    functionType.ReturnType
                    :
                    null)
            };
    }

    private static ImmutableDictionary<string, TypeInference.InferredType> MergeExpectedLambdaParameterTypes(
        IReadOnlyList<Pattern> arguments,
        ImmutableDictionary<string, TypeInference.InferredType> inferredParameterTypes,
        TypeInference.InferredType? expectedType,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>> constructorArgumentTypes)
    {
        if (expectedType is not TypeInference.InferredType.FunctionType)
        {
            return inferredParameterTypes;
        }

        var mergedParameterTypes = inferredParameterTypes.ToBuilder();
        var remainingExpectedType = expectedType;

        for (var index = 0; index < arguments.Count; index++)
        {
            if (remainingExpectedType is not TypeInference.InferredType.FunctionType functionType)
            {
                break;
            }

            if (arguments[index] is Pattern.VarPattern varPattern)
            {
                mergedParameterTypes[varPattern.Name] =
                    ChooseLambdaParameterType(
                        functionType.ArgumentType,
                        mergedParameterTypes.GetValueOrDefault(varPattern.Name));
            }
            else
            {
                var bindings =
                    TypeInference.ExtractPatternBindingTypesFromInferred(
                        arguments[index],
                        functionType.ArgumentType,
                        mergedParameterTypes.ToImmutable(),
                        constructorArgumentTypes);

                mergedParameterTypes.Clear();
                mergedParameterTypes.AddRange(bindings);
            }

            remainingExpectedType = functionType.ReturnType;
        }

        return mergedParameterTypes.ToImmutable();
    }

    private static TypeInference.InferredType ChooseLambdaParameterType(
        TypeInference.InferredType expectedType,
        TypeInference.InferredType? inferredType)
    {
        if (inferredType is null)
        {
            return expectedType;
        }

        return expectedType switch
        {
            TypeInference.InferredType.UnknownType or TypeInference.InferredType.TypeVariable => inferredType,

            TypeInference.InferredType.NumberType when inferredType is TypeInference.InferredType.IntType or TypeInference.InferredType.FloatType =>
            inferredType,

            _ =>
            expectedType
        };
    }

    private static ImmutableDictionary<string, TypeInference.InferredType> BuildNestedLocalBindingTypes(
        RewriteContext context,
        IReadOnlySet<string> nestedParameterNames)
    {
        var localBindings = context.LocalBindingTypes.ToBuilder();

        foreach (var (name, type) in context.ParameterTypes)
        {
            if (!nestedParameterNames.Contains(name))
                localBindings[name] = type;
        }

        return localBindings.ToImmutable();
    }

    private static LoweredOperator? TryMapBuiltinOperator(
        AbstractSyntax.Expression functionExpression)
    {
        if (functionExpression is AbstractSyntax.Expression.Identifier functionOrValue &&
            functionOrValue.QualifiedName.Namespaces.Count is 1 &&
            functionOrValue.QualifiedName.Namespaces[0] is "Basics")
        {
            return functionOrValue.QualifiedName.DeclName switch
            {
                "add" => LoweredOperator.IntAdd,
                "sub" => LoweredOperator.IntSub,
                "mul" => LoweredOperator.IntMul,
                "eq" => LoweredOperator.Equal,
                "neq" => LoweredOperator.NotEqual,
                "lt" => LoweredOperator.IntLt,
                "gt" => LoweredOperator.IntGt,
                "le" => LoweredOperator.IntLe,
                "ge" => LoweredOperator.IntGe,
                "and" => LoweredOperator.BoolAnd,
                "or" => LoweredOperator.BoolOr,
                "append" => LoweredOperator.Append,

                _ =>
                null
            };
        }

        if (functionExpression is AbstractSyntax.Expression.PrefixOperator prefixOperator)
        {
            return prefixOperator.Operator switch
            {
                "+" => LoweredOperator.IntAdd,
                "-" => LoweredOperator.IntSub,
                "*" => LoweredOperator.IntMul,
                "==" => LoweredOperator.Equal,
                "/=" => LoweredOperator.NotEqual,
                "<" => LoweredOperator.IntLt,
                ">" => LoweredOperator.IntGt,
                "<=" => LoweredOperator.IntLe,
                ">=" => LoweredOperator.IntGe,
                "&&" => LoweredOperator.BoolAnd,
                "||" => LoweredOperator.BoolOr,
                "++" => LoweredOperator.Append,

                _ =>
                null
            };
        }

        return null;
    }

    private static AbstractSyntax.Expression BuildBuiltinApplication(
        string builtinName,
        AbstractSyntax.Expression left,
        AbstractSyntax.Expression right) =>
        new AbstractSyntax.Expression.Application(
            AbstractSyntax.Expression.Identifier.Create(["Pine_builtin"], builtinName),
            [new AbstractSyntax.Expression.ListExpr([left, right])]);

    private static IReadOnlyList<AbstractSyntax.Expression>? TryGetAppendOperands(
        AbstractSyntax.Expression expression)
    {
        if (expression is AbstractSyntax.Expression.Application { Arguments.Count: 2 } application &&
            TryMapBuiltinOperator(application.Function) is LoweredOperator.Append)
        {
            return application.Arguments;
        }

        return
            expression is AbstractSyntax.Expression.OperatorApplication { Operator: "Basics.append" } operation
            ?
            [operation.Left, operation.Right]
            :
            null;
    }

    private static IReadOnlyList<AbstractSyntax.Expression> CollectAppendOperands(AbstractSyntax.Expression expression)
    {
        var operands = new List<AbstractSyntax.Expression>();
        Collect(expression);
        return operands;

        void Collect(AbstractSyntax.Expression operand)
        {
            if (TryGetAppendOperands(operand) is { } pair)
            {
                Collect(pair[0]);
                Collect(pair[1]);
            }
            else
            {
                operands.Add(operand);
            }
        }
    }

    private static AbstractSyntax.Expression BuildStringAppendApplication(
        IEnumerable<AbstractSyntax.Expression> operands) =>
        new AbstractSyntax.Expression.Application(
            AbstractSyntax.Expression.Identifier.Create(["String"], "String"),
            [
            BuildBuiltinUnaryApplication(
                "concat",
                new AbstractSyntax.Expression.ListExpr([.. operands.Select(BuildStringContentAccess)])),
            ]);

    private static AbstractSyntax.Expression BuildStringContentAccess(
        AbstractSyntax.Expression stringExpression) =>
        BuildBuiltinUnaryApplication(
            "head",
            BuildBuiltinApplication(
                "skip",
                BuildIntegerLiteral(2),
                stringExpression));

    private static AbstractSyntax.Expression BuildBuiltinUnaryApplication(
        string builtinName,
        AbstractSyntax.Expression argument) =>
        new AbstractSyntax.Expression.Application(
            AbstractSyntax.Expression.Identifier.Create(["Pine_builtin"], builtinName),
            [argument]);

    /// <summary>
    /// Builds a reference to <c>Basics.True</c> or <c>Basics.False</c>, used by the
    /// <see cref="LoweredOperator.BoolAnd"/> / <see cref="LoweredOperator.BoolOr"/>
    /// lowerings that translate <c>&amp;&amp;</c> / <c>||</c> (and the equivalent
    /// <c>Basics.and</c> / <c>Basics.or</c> applications) into <c>if-then-else</c>
    /// expressions.
    /// </summary>
    private static AbstractSyntax.Expression BuildBasicsBoolReference(bool value) =>
        AbstractSyntax.Expression.Identifier.Create(["Basics"], value ? "True" : "False");

    /// <summary>
    /// Builds an <c>if-then-else</c> expression from the supplied condition,
    /// then-branch and else-branch expressions.
    /// </summary>
    private static AbstractSyntax.Expression BuildIfBlock(
        AbstractSyntax.Expression condition,
        AbstractSyntax.Expression thenBranch,
        AbstractSyntax.Expression elseBranch) =>
        new AbstractSyntax.Expression.IfBlock(condition, thenBranch, elseBranch);

    private static AbstractSyntax.Expression BuildBuiltinSubtractionApplication(
        AbstractSyntax.Expression left,
        AbstractSyntax.Expression right) =>
        BuildBuiltinApplication("int_add", left, BuildIntNegationApplication(right));

    private static AbstractSyntax.Expression BuildIntNegationApplication(AbstractSyntax.Expression operand) =>
        BuildBuiltinApplication("int_mul", BuildIntegerLiteral(-1), operand);

    /// <summary>
    /// Builds an <c>int_is_sorted_asc</c> application for Int comparison operators.
    /// <para>
    /// All four comparison operators (<c>lt</c>, <c>gt</c>, <c>le</c>, <c>ge</c>) are expressed
    /// using <c>Pine_builtin.int_is_sorted_asc</c>:
    /// </para>
    /// <list type="bullet">
    /// <item><c>a &lt;= b</c> → <c>int_is_sorted_asc [ a, b ]</c></item>
    /// <item><c>a &gt;= b</c> → <c>int_is_sorted_asc [ b, a ]</c></item>
    /// <item><c>a &lt; b</c>  → <c>int_is_sorted_asc [ int_add [ a, 1 ], b ]</c> (with literal optimization)</item>
    /// <item><c>a &gt; b</c>  → <c>int_is_sorted_asc [ int_add [ b, 1 ], a ]</c> (with literal optimization)</item>
    /// </list>
    /// </summary>
    private static AbstractSyntax.Expression BuildIntComparisonApplication(
        LoweredOperator loweredOp,
        AbstractSyntax.Expression left,
        AbstractSyntax.Expression right)
    {
        var isStrict = loweredOp is LoweredOperator.IntLt or LoweredOperator.IntGt;
        var swapOperands = loweredOp is LoweredOperator.IntGt or LoweredOperator.IntGe;

        var (first, second) = swapOperands ? (right, left) : (left, right);

        if (isStrict)
        {
            return BuildStrictIntIsSortedAscApplication(first, second);
        }

        return BuildIntIsSortedAscApplication([first, second]);
    }

    /// <summary>
    /// Builds a strict integer comparison (<c>&lt;</c> / <c>&gt;</c>) using <c>int_is_sorted_asc</c>
    /// with an offset of +1 on the first operand.
    /// <para>
    /// Since <c>int_is_sorted_asc</c> checks <c>&lt;=</c>, we convert strict <c>&lt;</c>
    /// to <c>a + 1 &lt;= b</c>. When either operand is an integer literal (optionally negated),
    /// the offset is folded into the literal to avoid emitting <c>int_add</c>.
    /// </para>
    /// </summary>
    private static AbstractSyntax.Expression BuildStrictIntIsSortedAscApplication(
        AbstractSyntax.Expression first,
        AbstractSyntax.Expression second)
    {
        // If the first operand is a literal (or a negation of one), fold +1 into it directly.
        if (TryGetIntegerLiteralValue(first) is { } firstLiteral)
        {
            return BuildIntIsSortedAscApplication([BuildIntegerLiteral(firstLiteral + 1), second]);
        }

        // If the second operand is a literal (or a negation of one), subtract 1 from it
        // to avoid emitting int_add on the first operand.
        if (TryGetIntegerLiteralValue(second) is { } secondLiteral)
        {
            return BuildIntIsSortedAscApplication([first, BuildIntegerLiteral(secondLiteral - 1)]);
        }

        // General case: offset the first operand with int_add [first, 1].
        var offsetFirst =
            BuildBuiltinApplication(
                "int_add",
                first,
                BuildIntegerLiteral(1));

        return BuildIntIsSortedAscApplication([offsetFirst, second]);
    }

    /// <summary>
    /// Extracts the numeric value of an integer literal, or the negated value of a
    /// negated integer literal, otherwise <c>null</c>.
    /// </summary>
    private static BigInteger? TryGetIntegerLiteralValue(AbstractSyntax.Expression expression) =>
        expression switch
        {
            AbstractSyntax.Expression.IntegerLiteral integer => integer.Value,

            AbstractSyntax.Expression.Negation { Expression: AbstractSyntax.Expression.IntegerLiteral negated } =>
            -negated.Value,

            _ =>
            null,
        };

    /// <summary>
    /// Builds an integer literal expression, precomputing its <see cref="PineValue"/> encoding.
    /// </summary>
    private static AbstractSyntax.Expression BuildIntegerLiteral(BigInteger value) =>
        new AbstractSyntax.Expression.IntegerLiteral(value, IntegerEncoding.EncodeSignedInteger(value));

    /// <summary>
    /// Builds a <c>Pine_builtin.int_is_sorted_asc</c> application with the given operands list.
    /// </summary>
    private static AbstractSyntax.Expression BuildIntIsSortedAscApplication(
        IReadOnlyList<AbstractSyntax.Expression> operands) =>
        new AbstractSyntax.Expression.Application(
            AbstractSyntax.Expression.Identifier.Create(["Pine_builtin"], "int_is_sorted_asc"),
            [new AbstractSyntax.Expression.ListExpr([.. operands])]);

    /// <summary>
    /// Tries to merge two <c>int_is_sorted_asc</c> applications connected by <c>&amp;&amp;</c>
    /// into a single call when they share a common middle operand.
    /// <para>
    /// For non-strict comparisons (<c>&lt;=</c>), when the last element of the left list
    /// equals the first element of the right list, they are merged by removing the duplicate:
    /// <c>int_is_sorted_asc [ a, b ] &amp;&amp; int_is_sorted_asc [ b, c ]</c>
    /// → <c>int_is_sorted_asc [ a, b, c ]</c>.
    /// </para>
    /// <para>
    /// For strict comparisons (<c>&lt;</c>), when the first element of the right list is
    /// <c>int_add [ lastOfLeft, 1 ]</c>, both lists are concatenated (keeping all elements):
    /// <c>int_is_sorted_asc [ a+1, b ] &amp;&amp; int_is_sorted_asc [ b+1, c ]</c>
    /// → <c>int_is_sorted_asc [ a+1, b, b+1, c ]</c>.
    /// </para>
    /// </summary>
    private static AbstractSyntax.Expression? TryMergeChainedIntIsSortedAsc(
        AbstractSyntax.Expression leftExpr,
        AbstractSyntax.Expression rightExpr,
        bool constantBoundsOnly = false)
    {
        if (TryExtractIntIsSortedAscOperands(leftExpr) is not { } leftOperands ||
            TryExtractIntIsSortedAscOperands(rightExpr) is not { } rightOperands)
        {
            return null;
        }

        if (leftOperands.Count is 0 || rightOperands.Count is 0)
        {
            return null;
        }

        if (constantBoundsOnly &&
            (leftOperands.Count != 2 || rightOperands.Count != 2 ||
            TryGetIntegerLiteralValue(leftOperands[0]) is null ||
            TryGetIntegerLiteralValue(rightOperands[1]) is null))
        {
            return null;
        }

        var leftLast = leftOperands[^1];
        var rightFirst = rightOperands[0];

        // Case 1: Exact match on shared middle operand (e.g., <= chains).
        if (SyntaxExpressionsAreEqual(leftLast, rightFirst))
        {
            var mergedOperands = new List<AbstractSyntax.Expression>(leftOperands.Count + rightOperands.Count - 1);
            mergedOperands.AddRange(leftOperands);

            for (var i = 1; i < rightOperands.Count; i++)
            {
                mergedOperands.Add(rightOperands[i]);
            }

            return BuildIntIsSortedAscApplication(mergedOperands);
        }

        // Case 2: Strict chain where rightFirst is int_add [leftLast, 1] (e.g., < chains).
        if (IsIntAddOffsetByOne(leftLast, rightFirst))
        {
            var mergedOperands = new List<AbstractSyntax.Expression>(leftOperands.Count + rightOperands.Count);
            mergedOperands.AddRange(leftOperands);
            mergedOperands.AddRange(rightOperands);

            return BuildIntIsSortedAscApplication(mergedOperands);
        }

        return null;
    }

    /// <summary>
    /// Checks whether <paramref name="candidate"/> is <c>int_add [ <paramref name="baseExpr"/>, 1 ]</c>,
    /// indicating a +1 offset relationship used in strict comparison chains.
    /// </summary>
    private static bool IsIntAddOffsetByOne(
        AbstractSyntax.Expression baseExpr,
        AbstractSyntax.Expression candidate)
    {
        if (candidate is not AbstractSyntax.Expression.Application app ||
            app.Function is not AbstractSyntax.Expression.Identifier fv ||
            fv.QualifiedName.Namespaces is not ["Pine_builtin"] ||
            fv.QualifiedName.DeclName is not "int_add" ||
            app.Arguments.Count is not 1 ||
            app.Arguments[0] is not AbstractSyntax.Expression.ListExpr listExpr ||
            listExpr.Elements.Count is not 2)
        {
            return false;
        }

        return
            (SyntaxExpressionsAreEqual(listExpr.Elements[0], baseExpr) &&
            IsIntegerLiteral(listExpr.Elements[1], 1)) ||
            (SyntaxExpressionsAreEqual(listExpr.Elements[1], baseExpr) &&
            IsIntegerLiteral(listExpr.Elements[0], 1));
    }

    private static bool IsIntegerLiteral(AbstractSyntax.Expression expression, BigInteger value) =>
        expression is AbstractSyntax.Expression.IntegerLiteral integer && integer.Value == value;

    /// <summary>
    /// Extracts the operand list from an <c>int_is_sorted_asc</c> application,
    /// or returns null if the expression is not such an application.
    /// </summary>
    private static IReadOnlyList<AbstractSyntax.Expression>? TryExtractIntIsSortedAscOperands(
        AbstractSyntax.Expression expression)
    {
        if (expression is not AbstractSyntax.Expression.Application application ||
            application.Function is not AbstractSyntax.Expression.Identifier functionOrValue ||
            functionOrValue.QualifiedName.Namespaces is not ["Pine_builtin"] ||
            functionOrValue.QualifiedName.DeclName is not "int_is_sorted_asc" ||
            application.Arguments.Count is not 1 ||
            application.Arguments[0] is not AbstractSyntax.Expression.ListExpr listExpr)
        {
            return null;
        }

        return listExpr.Elements;
    }

    /// <summary>
    /// Compares two syntax expressions for structural equality,
    /// used to detect shared middle operands in chained comparisons.
    /// <para>
    /// Only handles expression types that typically appear as comparison operands:
    /// variable references, integer literals, applications (like <c>int_add</c>), lists, and negations.
    /// Other expression types (if-blocks, let-blocks, records, etc.) return <c>false</c>,
    /// which safely prevents chain merging for those cases.
    /// </para>
    /// </summary>
    private static bool SyntaxExpressionsAreEqual(
        AbstractSyntax.Expression left,
        AbstractSyntax.Expression right)
    {
        return (left, right) switch
        {
            (AbstractSyntax.Expression.Identifier leftFv, AbstractSyntax.Expression.Identifier rightFv) =>
            leftFv.QualifiedName.Equals(rightFv.QualifiedName),

            (AbstractSyntax.Expression.IntegerLiteral leftInt, AbstractSyntax.Expression.IntegerLiteral rightInt) =>
            leftInt.Value == rightInt.Value,

            (AbstractSyntax.Expression.Application leftApp, AbstractSyntax.Expression.Application rightApp) =>
            SyntaxExpressionsAreEqual(leftApp.Function, rightApp.Function) &&
            leftApp.Arguments.Count == rightApp.Arguments.Count &&
            leftApp.Arguments.Zip(rightApp.Arguments).All(
                pair => SyntaxExpressionsAreEqual(pair.First, pair.Second)),

            (AbstractSyntax.Expression.ListExpr leftList, AbstractSyntax.Expression.ListExpr rightList) =>
            leftList.Elements.Count == rightList.Elements.Count &&
            leftList.Elements.Zip(rightList.Elements).All(
                pair => SyntaxExpressionsAreEqual(pair.First, pair.Second)),

            (AbstractSyntax.Expression.Negation leftNeg, AbstractSyntax.Expression.Negation rightNeg) =>
            SyntaxExpressionsAreEqual(leftNeg.Expression, rightNeg.Expression),

            _ =>
            false
        };
    }

    private static ImmutableDictionary<DeclQualifiedName, FunctionTypeInfo> BuildFunctionTypes(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations,
        TypeInference.FunctionInferenceEnvironment inferenceEnvironment)
    {
        var result = new Dictionary<DeclQualifiedName, FunctionTypeInfo>();

        foreach (var (key, decl) in declarations)
        {
            if (decl is Declaration.FunctionDeclaration declaration)
            {
                var functionName = declaration.Function.Declaration.Name;

                result[QualifiedNameHelper.ToDeclQualifiedName(key.Namespaces, functionName)] =
                    new FunctionTypeInfo(
                        TypeInference.GetFunctionReturnType(declaration),
                        TypeInference.GetFunctionParameterTypes(declaration));
            }
        }

        foreach (var (qualifiedName, functionType) in inferenceEnvironment.FunctionTypes)
        {
            if (result.ContainsKey(qualifiedName))
                continue;

            result[qualifiedName] = functionType;
        }

        return result.ToImmutableDictionary();
    }

    private static ImmutableDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> BuildAliasTypes(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations)
    {
        var result = new Dictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition>();

        foreach (var (key, decl) in declarations)
        {
            if (decl is Declaration.AliasDeclaration declaration)
            {
                result[QualifiedNameHelper.ToDeclQualifiedName(key.Namespaces, declaration.TypeAlias.Name)] =
                    new TypeInference.TypeAliasDefinition(
                        declaration.TypeAlias.Generics,
                        TypeInference.TypeAnnotationToInferredType(declaration.TypeAlias.TypeAnnotation));
            }
        }

        return result.ToImmutableDictionary();
    }

    private static ImmutableDictionary<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>>
        BuildConstructorArgumentTypes(
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.ChoiceTypeDefinition> choiceTypeDefinitions,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> aliasTypes)
    {
        var result =
            ImmutableDictionary.CreateBuilder<DeclQualifiedName, IReadOnlyList<TypeInference.InferredType>>();

        foreach (var (choiceTypeName, definition) in choiceTypeDefinitions)
        {
            foreach (var constructor in definition.Constructors)
            {
                result[
                    QualifiedNameHelper.ToDeclQualifiedName(
                        choiceTypeName.Namespaces,
                        constructor.TagName)] =
                    [
                    .. constructor.ArgumentTypes.Select(
                        argumentType => ExpandAliasType(argumentType, aliasTypes) ?? argumentType)
                    ];
            }
        }

        return result.ToImmutable();
    }

    private static ImmutableDictionary<string, TypeInference.InferredType> BuildFunctionSignatures(
        ImmutableDictionary<DeclQualifiedName, Declaration> declarations)
    {
        var builder = ImmutableDictionary.CreateBuilder<string, TypeInference.InferredType>();

        foreach (var (key, decl) in declarations)
        {
            var moduleNameString = string.Join(".", key.Namespaces);

            TypeInference.CollectFunctionSignaturesFromDeclaration(
                decl,
                moduleNameString,
                builder);
        }

        return builder.ToImmutable();
    }

    private static ImmutableDictionary<string, int> BuildParameterNames(
        IReadOnlyList<Pattern> arguments)
    {
        var builder = ImmutableDictionary.CreateBuilder<string, int>();

        for (var index = 0; index < arguments.Count; index++)
        {
            if (arguments[index] is Pattern.VarPattern varPattern)
            {
                builder[varPattern.Name] = index;
            }
        }

        return builder.ToImmutable();
    }

    private static IReadOnlyList<TypeInference.InferredType?> GetExpectedArgumentTypes(
        AbstractSyntax.Expression.Application application,
        RewriteContext context,
        TypeInference.InferredType? expectedType)
    {
        if (application.Function is not AbstractSyntax.Expression.Identifier functionOrValue)
        {
            return [];
        }

        if (functionOrValue.QualifiedName.Namespaces is ["Basics"] &&
            application.Arguments.Count is 2 &&
            functionOrValue.QualifiedName.DeclName is "apR" or "apL")
        {
            var valueArgumentIndex =
                functionOrValue.QualifiedName.DeclName is "apR" ? 0 : 1;

            var valueType =
                InferExpressionType(application.Arguments[valueArgumentIndex], context);

            var appliedFunctionType =
                new TypeInference.InferredType.FunctionType(
                    valueType,
                    expectedType ?? new TypeInference.InferredType.UnknownType());

            return
                functionOrValue.QualifiedName.DeclName is "apR"
                ?
                [valueType, appliedFunctionType]
                :
                [appliedFunctionType, valueType];
        }

        var qualifiedName =
            functionOrValue.QualifiedName.Namespaces.Count > 0
            ?
            QualifiedNameHelper.ToDeclQualifiedName(
                functionOrValue.QualifiedName.Namespaces,
                functionOrValue.QualifiedName.DeclName)
            :
            QualifiedNameHelper.FromQualifiedNameString(
                context.CurrentModuleName + "." + functionOrValue.QualifiedName.DeclName);

        IReadOnlyList<TypeInference.InferredType> parameterTypes;
        TypeInference.InferredType returnType;

        if (!context.FunctionTypes.TryGetValue(qualifiedName, out var functionTypeInfo))
        {
            if (!context.InferenceEnvironment.FunctionTypes.TryGetValue(qualifiedName, out var signatureInfo))
            {
                return [];
            }

            parameterTypes = signatureInfo.ParameterTypes;
            returnType = signatureInfo.ReturnType;
        }
        else
        {
            parameterTypes = functionTypeInfo.ParameterTypes;
            returnType = functionTypeInfo.ReturnType;
        }

        parameterTypes =
            [
            .. parameterTypes.Select(
                parameterType => ExpandAliasType(parameterType, context.AliasTypes) ?? parameterType)
            ];

        returnType = ExpandAliasType(returnType, context.AliasTypes) ?? returnType;

        var actualArgumentTypes =
            application.Arguments
            .Select(
                argument =>
                InferExpressionType(argument, context))
            .ToList();

        var specializedParameterTypes =
            TypeInference.SpecializeTypesFromArguments(
                parameterTypes,
                actualArgumentTypes);

        if (expectedType is not null)
        {
            var partialResultType = returnType;

            for (var index = parameterTypes.Count - 1; index >= application.Arguments.Count; index--)
            {
                partialResultType =
                    new TypeInference.InferredType.FunctionType(
                        parameterTypes[index],
                        partialResultType);
            }

            specializedParameterTypes =
                TypeInference.SpecializeTypesFromMatch(
                    partialResultType,
                    expectedType,
                    specializedParameterTypes);
        }

        return
            [
            .. specializedParameterTypes
            .Select(parameterType => ExpandAliasType(parameterType, context.AliasTypes))
            .Cast<TypeInference.InferredType?>()
            ];
    }

    private static TypeInference.InferredType? ExpandAliasType(
        TypeInference.InferredType? inferredType,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> aliasTypes)
    {
        return
            inferredType is null
            ?
            null
            :
            TypeInference.ExpandTypeAliases(inferredType, aliasTypes);
    }

    private static TypeInference.InferredType InferExpressionType(
        AbstractSyntax.Expression expression,
        RewriteContext context)
    {
        if (expression is AbstractSyntax.Expression.RecordAccess recordAccess)
        {
            var recordType = InferExpressionType(recordAccess.Record, context);

            if (recordType is TypeInference.InferredType.RecordType closedRecord)
            {
                var fieldType =
                    closedRecord.Fields
                    .FirstOrDefault(field => field.FieldName == recordAccess.FieldName)
                    .FieldType;

                if (fieldType is not null)
                    return ExpandAliasType(fieldType, context.AliasTypes) ?? fieldType;
            }

            if (recordType is TypeInference.InferredType.OpenRecordType openRecord)
            {
                var fieldType =
                    openRecord.KnownFields
                    .FirstOrDefault(field => field.FieldName == recordAccess.FieldName)
                    .FieldType;

                if (fieldType is not null)
                    return ExpandAliasType(fieldType, context.AliasTypes) ?? fieldType;
            }
        }

        var inferredType =
            TypeInference.InferExpressionType(
                expression,
                context.ParameterNames,
                context.ParameterTypes,
                context.LocalBindingTypes,
                context.CurrentModuleName,
                context.FunctionTypes);

        return ExpandAliasType(inferredType, context.AliasTypes) ?? inferredType;
    }

    private static ImmutableDictionary<string, TypeInference.InferredType> ExpandAliasTypes(
        ImmutableDictionary<string, TypeInference.InferredType> inferredTypes,
        IReadOnlyDictionary<DeclQualifiedName, TypeInference.TypeAliasDefinition> aliasTypes) =>
        inferredTypes.ToImmutableDictionary(
            entry => entry.Key,
            entry => ExpandAliasType(entry.Value, aliasTypes) ?? entry.Value);

    private static TypeInference.InferredType BuildInferredFunctionType(
        AbstractSyntax.Expression expression,
        IReadOnlyList<Pattern> arguments,
        string moduleName,
        TypeInference.FunctionInferenceEnvironment inferenceEnvironment)
    {
        var inferred =
            TypeInference.InferFunctionDeclarationType(
                expression,
                arguments,
                moduleName,
                inferenceEnvironment);

        return
            TypeInference.BuildFunctionType(
                arguments,
                inferred.parameterTypes,
                inferred.returnType);
    }

    private static ImmutableDictionary<string, TypeInference.InferredType> BuildExplicitParameterTypes(
        FunctionStruct function)
    {
        var annotatedParameterTypes =
            TypeInference.GetFunctionParameterTypes(function);

        if (annotatedParameterTypes.Count is 0)
            return [];

        var builder = ImmutableDictionary.CreateBuilder<string, TypeInference.InferredType>();

        for (var index = 0; index < annotatedParameterTypes.Count && index < function.Declaration.Arguments.Count; index++)
        {
            if (function.Declaration.Arguments[index] is Pattern.VarPattern varPattern)
            {
                builder[varPattern.Name] = annotatedParameterTypes[index];
            }
        }

        return builder.ToImmutable();
    }
}
