using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Functional;
using Pine.Core.Internal;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text.Json.Serialization;

using AbstractDeclaration = Pine.Core.Elm.Syntax.Abstract.Declaration;

namespace Pine.Core.Elm.Syntax.Interpreter;

/// <summary>
/// Multi-module evaluation overloads. These accept a collection of Elm module source
/// texts (or pre-parsed <see cref="Concrete.File"/> values), apply the existing
/// <see cref="Canonicalization"/> implementation to qualify all references in
/// expressions, and then dispatch evaluation against the canonicalized declarations
/// keyed by their full module-qualified name.
/// </summary>
public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Program code of an app prepared to run functions in the interpreter.
    /// Completed parameterless declaration values are reused lazily for its immutable declaration snapshot.
    /// </summary>
    /// <remarks>
    /// <see cref="Declarations"/> intentionally exposes the prepared declaration model. A secondary
    /// constructor accepts the former abstract-declaration dictionary shape and prepares it for source
    /// compatibility, but full property-type and binary compatibility with older callers is not possible
    /// because the property type changed to the new prepared model.
    /// </remarks>
    public record Prepared
    {
        /// <summary>
        /// Creates a prepared app from declarations that are already in the prepared model.
        /// </summary>
        [JsonConstructor]
        public Prepared(IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations)
        {
            Declarations = declarations;
        }

        /// <summary>
        /// Creates a prepared app from the legacy abstract-declaration model by preparing each declaration.
        /// </summary>
        public Prepared(IReadOnlyDictionary<DeclQualifiedName, AbstractDeclaration> declarations)
            : this(PrepareDeclarations(declarations))
        {
        }

        /// <summary>
        /// Declarations prepared for interpreter execution, keyed by full module-qualified name.
        /// </summary>
        public IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> Declarations { get; init; }

        /// <summary>
        /// Deconstructs this value into its declaration dictionary.
        /// </summary>
        public void Deconstruct(out IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations) =>
            declarations = Declarations;
    }

    /// <summary>
    /// Parses the supplied <paramref name="moduleSourceTexts"/> to qualify every reference in every module,
    /// and then interprets the canonicalized root expression against a declaration
    /// dictionary keyed by full module-qualified name.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> ParseAndInterpretAsElmValue(
        string rootExpressionText,
        IReadOnlyList<string> moduleSourceTexts)
        =>
        ParseAndInterpretAsElmValue(
            rootExpressionText,
            moduleSourceTexts,
            EvaluationConfig.Default);

    /// <summary>
    /// Parses modules and interprets an expression with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> ParseAndInterpretAsElmValue(
        string rootExpressionText,
        IReadOnlyList<string> moduleSourceTexts,
        EvaluationConfig evaluationConfig)
    {
        var prepareModulesResult = PrepareModules(moduleSourceTexts);

        if (prepareModulesResult.IsErrOrNull() is { } prepareErr)
        {
            return new ElmInterpretationError(prepareErr, []);
        }

        if (prepareModulesResult.IsOkOrNull() is not { } preprocessed)
        {
            throw new System.NotImplementedException(
                "Unexpected result type from PrepareModules: " + prepareModulesResult.GetType().FullName);
        }

        return InterpretAsElmValue(rootExpressionText, preprocessed, evaluationConfig);
    }

    /// <summary>
    /// As <see cref="InterpretAsElmValue(string, Prepared)"/>, but additionally records an
    /// <see cref="ElmSyntaxInterpreterEvalWorkCounters"/> snapshot, optionally forwards every
    /// observed function application to <paramref name="onApplication"/>, and lets the caller
    /// choose whether the interpreter's default builtins (such as the
    /// <c>Basics.compare</c> entry registered by <see cref="BuildBuiltinFunctionResolvers"/>)
    /// short-circuit the corresponding user-defined Elm declarations.
    /// <para>
    /// The root expression is parsed and canonicalized with the default implicit imports, so an
    /// unqualified reference such as <c>compare</c> resolves to <c>Basics.compare</c> and is
    /// served by the builtin when <paramref name="enableDefaultBuiltins"/> is <c>true</c>.
    /// </para>
    /// </summary>
    /// <param name="rootExpressionText">The Elm expression text to parse and evaluate.</param>
    /// <param name="prepared">Canonicalized declarations the root expression can reference.</param>
    /// <param name="onApplication">
    /// Optional callback invoked once for each <see cref="ApplicationLogEntry"/> the interpreter
    /// dispatches. Tests typically supply <c>list.Add</c> here to capture a trace they can later
    /// search or render.
    /// </param>
    /// <param name="enableDefaultBuiltins">
    /// When <c>true</c> (the default), applications matching a registered builtin in
    /// <see cref="BuildBuiltinFunctionResolvers"/> are computed directly on the value model
    /// rather than by interpreting the user-defined declaration. When <c>false</c>, builtins
    /// are bypassed and every application resolves against <paramref name="prepared"/>.
    /// </param>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        Prepared prepared,
        System.Action<ApplicationLogEntry>? onApplication = null,
        bool enableDefaultBuiltins = true)
        =>
        ParseAndInterpretWithCounters(
            rootExpressionText,
            prepared,
            EvaluationConfig.Default,
            onApplication,
            enableDefaultBuiltins);

    /// <summary>
    /// Parses and interprets an expression against a prepared program with counters and explicit
    /// evaluation quotas.
    /// </summary>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        Prepared prepared,
        EvaluationConfig evaluationConfig,
        System.Action<ApplicationLogEntry>? onApplication = null,
        bool enableDefaultBuiltins = true)
    {
        var parseResult = ParseAndCanonicalizeExpressionWithDefaultImports(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return (new ElmInterpretationError(parseErr, []), default);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new System.NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        var invocationCounter = new InvocationCounter(onApplication);

        var builtinResolvers =
            enableDefaultBuiltins
            ?
            ExtendBuiltinFunctionResolversWithAliases(
                prepared.Declarations,
                s_builtinFunctionResolvers)
            :
            null;

        var resolvers = new List<System.Func<Application, ApplicationResolution?>>();

        if (builtinResolvers is not null)
        {
            resolvers.Add(ApplicationResolver(builtinResolvers));
            resolvers.Add(ResolveNativeFunction);
        }

        var resolverIndex = GetDeclarationResolverIndex(prepared.Declarations);

        resolvers.Add(DebugResolver);
        resolvers.Add(app => PineBuiltinResolverCounting(app, invocationCounter));
        resolvers.Add(app => UserDefinedResolver(app, resolverIndex));

        var combined =
            new DefaultApplicationResolver(
                CombineResolvers(resolvers),
                prepared,
                resolverIndex,
                builtinResolvers,
                enableDefaultBuiltins,
                invocationCounter).Resolve;

        var rootContext =
            new ApplicationContext(
                currentTopLevel: DeclQualifiedName.Create([], ""),
                localBindings: LocalBindingEnvironment.Empty);

        var result =
            RunTrampoline(
                initialExpression:
                PrepareExpression(ConvertFromConcrete.FromExpression(rootExpression)),
                initialEnv: rootContext,
                initialApplication: null,
                resolveApplication: combined,
                infixOperators: BuildInfixOperatorMap(prepared.Declarations),
                invocationLogger: invocationCounter,
                evaluationConfig: evaluationConfig);

        return (result, invocationCounter.ToReadOnly());
    }

    /// <summary>
    /// Parses the supplied <paramref name="expressionText"/> and qualifies every reference.
    /// </summary>
    public static Result<string, Concrete.Expression> ParseAndCanonicalizeExpressionWithDefaultImports(
        string expressionText)
    {
        var parseResult = ElmSyntaxParser.ParseExpression(expressionText);

        if (parseResult.IsErrOrNull() is { } parseRootErr)
        {
            return "Failed to parse root expression: " + parseRootErr;
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new System.NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        var canonicalizeRootResult = CanonicalizeExpression(rootExpression);

        if (canonicalizeRootResult.Errors.Count is not 0)
        {
            return "Canonicalization of root expression failed: " + string.Join("; ", canonicalizeRootResult.Errors);
        }

        return canonicalizeRootResult.Value;
    }

    /// <summary>
    /// Parses the supplied <paramref name="moduleSourceTexts"/> to qualify every reference in every module.
    /// </summary>
    public static Result<string, Prepared> PrepareModules(
        IReadOnlyList<string> moduleSourceTexts)
    {
        // Parse every module text into the full SyntaxModel form.
        var parsedFiles = new List<Concrete.File>(moduleSourceTexts.Count);

        for (var i = 0; i < moduleSourceTexts.Count; i++)
        {
            var parseResult = ElmSyntaxParser.ParseModuleText(moduleSourceTexts[i]);

            if (parseResult.IsErrOrNullable() is { } parseErr)
            {
                return "Failed to parse module #" + i + ": " + parseErr;
            }

            if (parseResult.IsOkOrNull() is not { } parsedFile)
            {
                throw new System.NotImplementedException(
                    "Unexpected parse result type: " + parseResult.GetType().FullName);
            }

            parsedFiles.Add(parsedFile);
        }

        return PrepareModules(parsedFiles);
    }

    /// <summary>
    /// As <see cref="PrepareModules(IReadOnlyList{string})"/>, but accepts
    /// pre-parsed modules.
    /// </summary>
    public static Result<string, Prepared> PrepareModules(
        IReadOnlyList<Concrete.File> modules)
    {
        if (modules.Count is 0)
        {
            return
                "ParseAndInterpret with modules requires at least one module " +
                "(the synthetic root module containing 'pine_root_expression').";
        }

        var canonicalizeResult = Canonicalization.Canonicalize(modules);

        if (canonicalizeResult.IsErrOrNull() is { } canonErr)
        {
            return "Canonicalization failed: " + canonErr;
        }

        if (canonicalizeResult.IsOkOrNull() is not { } canonicalized)
        {
            throw new System.NotImplementedException(
                "Unexpected canonicalization result type: " + canonicalizeResult.GetType().FullName);
        }

        foreach (var (moduleName, (_, errors, _)) in canonicalized)
        {
            if (errors.Count is not 0)
            {
                return
                    "Failed canonicalization in module " + string.Join(".", moduleName) + ":\n" +
                    string.Join("\n", errors.Select(ElmCompiler.RenderCanonicalizationError));
            }
        }

        return PrepareCanonicalModules([.. canonicalized.Values.Select(result => result.File)]);
    }

    /// <summary>
    /// Prepares modules whose references have already been canonicalized. This does not resolve
    /// names again, so it can also prepare an incremental module referencing an existing program.
    /// The caller must retain that program's declarations when combining the result.
    /// Disable closed-expression reduction to prepare without executing any subexpressions.
    /// </summary>
    public static Prepared PrepareCanonicalModules(
        IReadOnlyList<Concrete.File> modules,
        bool reduceClosedExpressions = true)
    {
        // Build a prepared declarations dictionary keyed by full module-qualified name. For
        // InfixDeclaration entries, the key uses the operator symbol as DeclName (so
        // BuildInfixOperatorMap finds them).
        var declarations = new Dictionary<DeclQualifiedName, AbstractDeclaration>();

        foreach (var canonicalizedFile in modules)
        {
            var moduleNameKey = Concrete.Module.GetModuleName(canonicalizedFile.ModuleDefinition.Value).Value;

            var abstractFile = ConvertFromConcrete.FromFile(canonicalizedFile);

            var abstractFileOptimized = OptimizeSyntax(abstractFile);

            var moduleNameParts = moduleNameKey.ToList();

            foreach (var declNode in abstractFileOptimized.Declarations)
            {
                if (declNode is AbstractDeclaration.InfixDeclaration infixDecl)
                {
                    declarations[DeclQualifiedName.Create(moduleNameParts, infixDecl.Infix.Operator)] =
                        declNode;

                    continue;
                }

                var declName = DeclarationSimpleName(declNode);

                if (declName is null)
                    continue;

                declarations[DeclQualifiedName.Create(moduleNameParts, declName)] =
                    declNode;
            }
        }

        return
            new Prepared(
                reduceClosedExpressions
                ?
                PrepareDeclarations(declarations).ToImmutableDictionary()
                :
                declarations.ToImmutableDictionary(item => item.Key, item => PrepareDeclaration(item.Value)));
    }

    private static File OptimizeSyntax(File file)
    {
        var operatorLoweringConfig =
            new OperatorLowering.Config(
                LowerPipes: true,
                LowerBasicsArithmeticOperators: true,
                LowerBasicsComparisonOperators: true,
                LowerBasicsEqualityOperators: true,
                LowerBasicsLogicalOperators: true);

        return
            OperatorLowering.RewriteOperators(file, operatorLoweringConfig);
    }

    /// <summary>
    /// Invokes the function identified by <paramref name="functionName"/> with the given
    /// <paramref name="arguments"/>, resolving against the supplied <paramref name="prepared"/>
    /// declarations (and the default builtins) via <see cref="BuildResolvers(IReadOnlyDictionary{DeclQualifiedName, PreparedDeclaration})"/>.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        Prepared prepared)
        =>
        Interpret(functionName, arguments, prepared, EvaluationConfig.Default);

    /// <summary>
    /// Invokes a function in a prepared program with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        Prepared prepared,
        EvaluationConfig evaluationConfig)
    {
        var resolver = BuildResolvers(prepared.Declarations);

        return
            Interpret(
                functionName,
                arguments,
                resolver,
                BuildInfixOperatorMap(prepared.Declarations),
                evaluationConfig);
    }

    private static CanonicalizationResult<Concrete.Expression> CanonicalizeExpression(
        Concrete.Expression expr)
    {
        return Canonicalization.CanonicalizeExpression(expr, ImplicitImportConfig.Default);
    }

    private static IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> PrepareDeclarations(
        IReadOnlyDictionary<DeclQualifiedName, AbstractDeclaration> declarations)
    {
        var initialPreparedDeclarations =
            declarations.ToDictionary(
                declaration => declaration.Key,
                declaration => PrepareDeclaration(declaration.Value));

        var infixOperators = BuildInfixOperatorMap(initialPreparedDeclarations);
        var resolver = BuildResolvers(initialPreparedDeclarations);
        var reducedDeclarations = new Dictionary<DeclQualifiedName, PreparedDeclaration>(declarations.Count);

        foreach (var declaration in declarations)
        {
            var reducer =
                new ClosedExpressionReducer(
                    declaration.Key,
                    resolver,
                    infixOperators);

            reducedDeclarations.Add(
                declaration.Key,
                PrepareDeclaration(declaration.Value, reducer));
        }

        return reducedDeclarations;
    }

    /// <summary>
    /// Returns the simple top-level name of <paramref name="declaration"/>, or null when
    /// the declaration kind does not carry such a name (e.g. infix or destructuring).
    /// </summary>
    private static string? DeclarationSimpleName(AbstractDeclaration declaration) =>
        declaration switch
        {
            AbstractDeclaration.FunctionDeclaration functionDeclaration =>
            functionDeclaration.Function.Declaration.Name,

            AbstractDeclaration.AliasDeclaration aliasDeclaration =>
            aliasDeclaration.TypeAlias.Name,

            AbstractDeclaration.ChoiceTypeDeclaration choiceTypeDeclaration =>
            choiceTypeDeclaration.TypeDeclaration.Name,

            _ =>
            null,
        };
}
