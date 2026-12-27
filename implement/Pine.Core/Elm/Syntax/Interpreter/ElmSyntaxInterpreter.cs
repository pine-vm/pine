using Microsoft.CodeAnalysis;
using Pine.Core.CLI;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Elm.Syntax.Interpreter;

/// <summary>
/// One frame of an Elm call stack: the function declaration that was active and the values
/// it was called with. Used inside <see cref="ElmInterpretationError"/> to describe where a
/// runtime error was raised.
/// </summary>
public sealed record ElmCallStackFrame(
    DeclQualifiedName FunctionName,
    IReadOnlyList<PineValueInProcess> Arguments)
{
    /// <summary>
    /// Default upper bound (in characters) applied to each individual argument rendering
    /// when a frame is rendered as part of a stack trace. Argument renderings longer than
    /// this are truncated (see <see cref="Render(int)"/>) so that a single large value (for
    /// example a whole source file passed as a <c>String</c>) does not flood the trace, while
    /// still surfacing enough of the value — and its total length — to be useful for debugging.
    /// </summary>
    public const int DefaultArgumentRenderLengthLimit = 400;

    /// <inheritdoc/>
    public bool Equals(ElmCallStackFrame? other)
    {
        if (other is null)
            return false;

        if (!FunctionName.Equals(other.FunctionName))
            return false;

        if (Arguments.Count != other.Arguments.Count)
            return false;

        for (var i = 0; i < Arguments.Count; i++)
        {
            if (!ElmSyntaxInterpreter.ValuesEqualInProcess(Arguments[i], other.Arguments[i]))
                return false;
        }

        return true;
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        // The in-process arguments have no structural hash that is consistent with
        // ValuesEqualInProcess (PineValueInProcess uses reference identity), so the argument
        // count is the strongest structural component that keeps equal frames in the same bucket.
        var hash = new HashCode();
        hash.Add(FunctionName);
        hash.Add(Arguments.Count);

        return hash.ToHashCode();
    }

    /// <summary>
    /// Renders the frame as an Elm-style function application: the fully-qualified function
    /// name followed by each argument's Elm-expression rendering, parenthesising arguments
    /// whose own rendering would be ambiguous in an application context. Each argument's
    /// rendering is truncated to <see cref="DefaultArgumentRenderLengthLimit"/> characters; use
    /// <see cref="Render(int)"/> to configure a different limit.
    /// </summary>
    public override string ToString()
    {
        return Render(DefaultArgumentRenderLengthLimit);
    }

    /// <summary>
    /// Renders the frame as an Elm-style function application (see <see cref="ToString"/>),
    /// truncating each individual argument rendering to at most
    /// <paramref name="argumentRenderLengthLimit"/> characters. A negative limit disables
    /// truncation and renders every argument in full. When an argument rendering is truncated,
    /// a suffix recording the value's full character length is appended so that the information
    /// most useful for debugging (the value's prefix and its overall size) is retained.
    /// </summary>
    /// <param name="argumentRenderLengthLimit">
    /// Maximum number of characters to keep from each argument's rendering. Negative to keep all.
    /// </param>
    public string Render(int argumentRenderLengthLimit)
    {
        if (Arguments.Count is 0)
            return FunctionName.FullName;

        var sb = new System.Text.StringBuilder(FunctionName.FullName);

        foreach (var argument in Arguments)
        {
            var (rendered, needsParens) = ElmSyntaxInterpreter.RenderArgumentForError(argument);

            var truncated = TruncateArgumentRendering(rendered, argumentRenderLengthLimit);

            sb.Append(' ');

            if (needsParens)
                sb.Append('(').Append(truncated).Append(')');

            else
                sb.Append(truncated);
        }

        return sb.ToString();
    }

    /// <summary>
    /// Truncates <paramref name="rendered"/> to at most <paramref name="limit"/> characters,
    /// appending a marker that records the value's full length. Returns the input unchanged when
    /// <paramref name="limit"/> is negative or the rendering already fits. The cut is adjusted so
    /// that it never splits a UTF-16 surrogate pair.
    /// </summary>
    internal static string TruncateArgumentRendering(string rendered, int limit)
    {
        if (limit < 0 || rendered.Length <= limit)
            return rendered;

        var cut = limit;

        // Avoid splitting a surrogate pair at the cut boundary.
        if (cut > 0 && char.IsHighSurrogate(rendered[cut - 1]))
            cut--;

        return
            rendered[..cut]
            + "…⟨truncated, " + rendered.Length.ToString() + " chars total⟩";
    }
}

/// <summary>
/// Structured representation of a runtime error raised while interpreting Elm code.
/// Returned on the error branch of every <see cref="ElmSyntaxInterpreter.InterpretAsElmValue(Concrete.Expression, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>
/// overload. Carries the Elm call stack (<see cref="CallStack"/>) that was active at the moment
/// of failure, innermost first. Built-ins such as <c>Debug.todo</c> surface errors of this kind,
/// as do pattern-match failures, tag-arity mismatches, and exhausted evaluation quotas.
/// </summary>
public sealed record ElmInterpretationError(
    string Message,
    IReadOnlyList<ElmCallStackFrame> CallStack)
{
    /// <summary>
    /// Structured quota-exhaustion details, or <c>null</c> when evaluation failed for another
    /// reason.
    /// </summary>
    public ElmSyntaxInterpreter.EvaluationQuotaExceeded? QuotaExceeded { get; init; }

    /// <inheritdoc/>
    public bool Equals(ElmInterpretationError? other)
    {
        if (other is null)
            return false;

        if (Message != other.Message)
            return false;

        if (QuotaExceeded != other.QuotaExceeded)
            return false;

        if (CallStack.Count != other.CallStack.Count)
            return false;

        for (var i = 0; i < CallStack.Count; i++)
        {
            if (!CallStack[i].Equals(other.CallStack[i]))
                return false;
        }

        return true;
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var hash = new HashCode();
        hash.Add(Message);
        hash.Add(QuotaExceeded);

        foreach (var frame in CallStack)
        {
            hash.Add(frame);
        }

        return hash.ToHashCode();
    }

    /// <summary>
    /// Renders the error as a human-readable string: the <see cref="Message"/> on the first
    /// line, followed by the Elm call stack, innermost frame first, with one "<c>  at &lt;frame&gt;</c>"
    /// line per frame. Each frame's argument renderings are truncated to
    /// <see cref="ElmCallStackFrame.DefaultArgumentRenderLengthLimit"/> characters; use
    /// <see cref="Render(int)"/> to configure a different limit.
    /// </summary>
    public override string ToString()
    {
        return Render(ElmCallStackFrame.DefaultArgumentRenderLengthLimit);
    }

    /// <summary>
    /// Renders the error as a human-readable string (see <see cref="ToString"/>), truncating each
    /// stack frame's individual argument renderings to at most
    /// <paramref name="argumentRenderLengthLimit"/> characters. A negative limit disables
    /// truncation and renders every argument in full.
    /// </summary>
    /// <param name="argumentRenderLengthLimit">
    /// Maximum number of characters to keep from each argument's rendering. Negative to keep all.
    /// </param>
    public string Render(int argumentRenderLengthLimit)
    {
        if (CallStack.Count is 0)
            return Message;

        var sb = new System.Text.StringBuilder(Message);
        sb.Append("\nElm call stack (innermost first):");

        for (var i = 0; i < CallStack.Count; i++)
        {
            sb.Append("\n  at ").Append(CallStack[i].Render(argumentRenderLengthLimit));
        }

        return sb.ToString();
    }
}

/// <summary>
/// Internal signalling mechanism used by the trampoline to unwind through arbitrary C# frames
/// (including user-supplied resolver callbacks) when an Elm-level runtime error occurs. Caught
/// at the public interpreter boundary and surfaced to callers as
/// <see cref="Result{ErrT, OkT}.Err"/> carrying an <see cref="ElmInterpretationError"/>.
/// </summary>
internal sealed class ElmInterpretationException(
    ElmInterpretationError error,
    Exception? innerException = null) : Exception(error.ToString(), innerException)
{
    public ElmInterpretationError Error { get; } = error;
}

/// <summary>
/// Evaluates <see cref="Concrete.Expression"/> trees directly into <see cref="ElmValue"/> results.
/// This interpreter is intentionally small: it covers enough of the Elm surface to support
/// tests for literal evaluation, <c>Pine_builtin</c> / <c>Pine_kernel</c> forwarding, let blocks,
/// full function application, record type alias construction, and choice type tag construction.
/// </summary>
public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Identifies a configured interpreter evaluation quota.
    /// </summary>
    public enum EvaluationQuotaKind
    {
        /// <summary>
        /// The number of iterations of the interpreter trampoline.
        /// </summary>
        InstructionCount,

        /// <summary>
        /// The number of live continuation frames.
        /// </summary>
        ContinuationDepth,
    }

    /// <summary>
    /// Structured details about an exhausted evaluation quota.
    /// </summary>
    public sealed record EvaluationQuotaExceeded(
        EvaluationQuotaKind QuotaKind,
        long Limit,
        long Observed);

    /// <summary>
    /// Configures deterministic limits for one interpreter evaluation.
    /// </summary>
    /// <param name="InstructionCountLimit">
    /// Maximum number of trampoline iterations allowed before evaluation returns an error.
    /// <c>null</c> disables this limit.
    /// </param>
    /// <param name="ContinuationDepthLimit">
    /// Maximum number of live continuation frames allowed before evaluation returns an error.
    /// <c>null</c> disables this limit.
    /// </param>
    public sealed record EvaluationConfig(
        long? InstructionCountLimit,
        int? ContinuationDepthLimit)
    {
        /// <summary>
        /// Optional, reference-keyed observers for successful results of selected prepared expressions.
        /// </summary>
        public IReadOnlyDictionary<PreparedExpression, Action<PineValueInProcess>>? ExpressionObservers { get; init; }

        /// <summary>Cancels interpretation cooperatively, including recursive test construction.</summary>
        public System.Threading.CancellationToken CancellationToken { get; init; }

        /// <summary>Caller-selected storage and function policy; null preserves the default execution path.</summary>
        public ApplicationCaching? ApplicationCache { get; init; }

        /// <summary>
        /// Lazily reuses completed parameterless declarations for the immutable prepared program.
        /// Custom resolvers and an explicit <see cref="ApplicationCache"/> retain their own behavior.
        /// </summary>
        public bool CacheNullaryValues { get; init; } = true;

        /// <summary>
        /// Controls whether expression observer invocations during a nullary declaration's evaluation
        /// are recorded and replayed on subsequent cache hits. Set to <c>false</c> when observers are
        /// idempotent value-identity recorders within a single evaluation session.
        /// </summary>
        public bool ReplayNullaryObservations { get; init; } = true;

        /// <summary>
        /// Optional structured observer with lazy per-function registration and expression filtering.
        /// Mutually exclusive with <see cref="ExpressionObservers"/>.
        /// </summary>
        internal IExpressionObserver? ExpressionObserver { get; init; }

        /// <summary>
        /// Optional cross-invocation store for pure, observation-free nullary declaration values.
        /// </summary>
        internal INullaryValueStore? NullaryValueStore { get; init; }

        /// <summary>
        /// Bounded defaults used by interpreter entry points without an explicit configuration.
        /// </summary>
        public static EvaluationConfig Default { get; } =
            new(
                InstructionCountLimit: 1_000_000_000,
                ContinuationDepthLimit: 100_000);

        /// <summary>
        /// A configuration that disables both quotas.
        /// </summary>
        public static EvaluationConfig Unbounded { get; } =
            new(
                InstructionCountLimit: null,
                ContinuationDepthLimit: null);
    }

    /// <summary>
    /// Represents a fully-evaluated application whose function part and all arguments have been
    /// reduced to <see cref="ElmValue"/> instances.
    /// </summary>
    public record Application(
        DeclQualifiedName FunctionName,
        IReadOnlyList<PineValueInProcess> Arguments,
        ApplicationContext Context);

    /// <summary>
    /// Contextual information accompanying an <see cref="Application"/>: the top-level declaration
    /// currently being evaluated and the local bindings visible at the call site.
    /// </summary>
    public readonly record struct ApplicationContext
    {
        private readonly LocalBindingEnvironment _localBindingEnvironment;

        /// <summary>
        /// Creates an application context from any read-only binding map. Flat dictionaries are
        /// wrapped into the interpreter's linked environment representation.
        /// </summary>
        public ApplicationContext(
            DeclQualifiedName currentTopLevel,
            IReadOnlyDictionary<string, PineValueInProcess> localBindings)
        {
            CurrentTopLevel = currentTopLevel;
            _localBindingEnvironment = LocalBindingEnvironment.FromBindings(localBindings);
        }

        internal ApplicationContext(
            DeclQualifiedName currentTopLevel,
            LocalBindingEnvironment localBindings)
        {
            CurrentTopLevel = currentTopLevel;
            _localBindingEnvironment = localBindings;
        }

        /// <summary>
        /// Fully-qualified name of the top-level declaration whose body is currently being evaluated.
        /// </summary>
        public DeclQualifiedName CurrentTopLevel { get; init; }

        /// <summary>
        /// Visible local bindings at this point in evaluation.
        /// </summary>
        public IReadOnlyDictionary<string, PineValueInProcess> LocalBindings
        {
            get => _localBindingEnvironment ?? LocalBindingEnvironment.Empty;

            init => _localBindingEnvironment = LocalBindingEnvironment.FromBindings(value);
        }

        internal LocalBindingEnvironment LocalBindingEnvironment =>
            _localBindingEnvironment ?? LocalBindingEnvironment.Empty;

        /// <summary>
        /// Deconstructs the context into its current top-level declaration and visible bindings.
        /// </summary>
        public void Deconstruct(
            out DeclQualifiedName currentTopLevel,
            out IReadOnlyDictionary<string, PineValueInProcess> localBindings)
        {
            currentTopLevel = CurrentTopLevel;
            localBindings = LocalBindings;
        }
    }

    /// <summary>
    /// Outcome of attempting to resolve an <see cref="Application"/>: either a final value
    /// has been produced, or the interpreter should continue by evaluating a function body
    /// with parameters bound to argument values.
    /// </summary>
    public abstract record ApplicationResolution
    {
        /// <summary>A fully-resolved Elm value.</summary>
        public sealed record Resolved(PineValueInProcess Value)
            : ApplicationResolution;

        /// <summary>
        /// The application resolved to a user-defined function. The interpreter will bind
        /// the function's argument patterns to the call's arguments and then evaluate the body.
        /// <para>
        /// <paramref name="ResolvedName"/> optionally carries the full module-qualified name of the
        /// declaration the application resolved to. When present, the interpreter uses it as the
        /// "current top-level" while evaluating the body, so that <em>unqualified</em> references
        /// inside the body (e.g. constructors or sibling helpers of the same module) resolve against
        /// the resolved declaration's own module rather than the — possibly unqualified — name that
        /// appeared at the call site. When <c>null</c>, the call site's
        /// <see cref="Application.FunctionName"/> is used (legacy behaviour).
        /// </para>
        /// </summary>
        public sealed record ContinueWithFunction(
            PreparedFunctionImplementation Function,
            DeclQualifiedName? ResolvedName = null)
            : ApplicationResolution;
    }

    /// <summary>
    /// Interprets <paramref name="rootExpressionText"/> using a resolver that combines
    /// <see cref="PineBuiltinResolver(Application)"/> with <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, PreparedDeclaration})"/>
    /// backed by the supplied <paramref name="prepared"/>.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        string rootExpressionText,
        Prepared prepared)
        =>
        InterpretAsElmValue(rootExpressionText, prepared, EvaluationConfig.Default);

    /// <summary>
    /// Interprets <paramref name="rootExpressionText"/> against a prepared program with explicit
    /// evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        string rootExpressionText,
        Prepared prepared,
        EvaluationConfig evaluationConfig)
    {
        var parseResult =
            ParseAndCanonicalizeExpressionWithDefaultImports(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return new ElmInterpretationError($"Parse error: {parseErr}", []);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new NotImplementedException(
                $"Unexpected parse result type: {parseResult.GetType().FullName}");
        }

        var combined = BuildResolvers(prepared.Declarations);

        var valueInProcess =
            Interpret(
                rootExpression,
                combined,
                BuildInfixOperatorMap(prepared.Declarations),
                evaluationConfig);

        return valueInProcess.Map(ToElm);
    }

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> using a resolver that combines
    /// <see cref="PineBuiltinResolver(Application)"/> with <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>
    /// backed by the supplied <paramref name="declarations"/>.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        Concrete.Expression rootExpression,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        InterpretAsElmValue(rootExpression, declarations, EvaluationConfig.Default);

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        Concrete.Expression rootExpression,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var combined = BuildResolvers(declarations);

        var valueInProcess =
            Interpret(
                rootExpression,
                combined,
                BuildInfixOperatorMap(declarations),
                evaluationConfig);

        return valueInProcess.Map(ToElm);
    }

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> using a resolver that combines
    /// <see cref="PineBuiltinResolver(Application)"/> with <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>
    /// backed by the supplied <paramref name="declarations"/>.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="PineValueInProcess"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        Concrete.Expression rootExpression,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        Interpret(rootExpression, declarations, EvaluationConfig.Default);

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        Concrete.Expression rootExpression,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var combined = BuildResolvers(declarations);

        return
            Interpret(
                rootExpression,
                combined,
                BuildInfixOperatorMap(declarations),
                evaluationConfig);
    }

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> using a caller-supplied <paramref name="resolveApplication"/>
    /// callback that is invoked whenever the interpreter encounters a function application or a bare
    /// function/value reference that is not resolved by a local binding.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        Concrete.Expression rootExpression,
        Func<Application, ApplicationResolution> resolveApplication) =>
        Interpret(rootExpression, resolveApplication, infixOperators: null);

    /// <summary>
    /// As <see cref="Interpret(Concrete.Expression, Func{Application, ApplicationResolution})"/>,
    /// but additionally consults <paramref name="infixOperators"/> when translating
    /// <see cref="Concrete.Expression.OperatorApplication"/> and
    /// <see cref="Concrete.Expression.PrefixOperator"/> nodes to ordinary function
    /// applications. This lets the interpreter dispatch operators through the user-defined
    /// <c>infix</c> declarations from the Elm source code rather than a hard-coded table.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        Concrete.Expression rootExpression,
        Func<Application, ApplicationResolution> resolveApplication,
        IReadOnlyDictionary<string, DeclQualifiedName>? infixOperators)
        =>
        Interpret(
            rootExpression,
            resolveApplication,
            infixOperators,
            EvaluationConfig.Default);

    /// <summary>
    /// Interprets <paramref name="rootExpression"/> with a caller-supplied resolver and explicit
    /// evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        Concrete.Expression rootExpression,
        Func<Application, ApplicationResolution> resolveApplication,
        IReadOnlyDictionary<string, DeclQualifiedName>? infixOperators,
        EvaluationConfig evaluationConfig)
    {
        var context =
            new ApplicationContext(
                currentTopLevel: DeclQualifiedName.Create([], ""),
                localBindings: LocalBindingEnvironment.Empty);

        return
            RunTrampoline(
                initialExpression:
                PrepareExpression(ConvertFromConcrete.FromExpression(rootExpression)),
                initialEnv: context,
                initialApplication: null,
                resolveApplication: resolveApplication,
                infixOperators: infixOperators,
                evaluationConfig: evaluationConfig);
    }

    /// <summary>
    /// Invokes the function identified by <paramref name="functionName"/> with the given
    /// <paramref name="arguments"/>, resolving against the supplied <paramref name="declarations"/>
    /// via the combined <see cref="PineBuiltinResolver(Application)"/> /
    /// <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/> resolver.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        DeclQualifiedName functionName,
        IReadOnlyList<ElmValue> arguments,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        InterpretAsElmValue(
            functionName,
            arguments,
            declarations,
            EvaluationConfig.Default);

    /// <summary>
    /// Invokes a declared function with Elm-value arguments and explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> InterpretAsElmValue(
        DeclQualifiedName functionName,
        IReadOnlyList<ElmValue> arguments,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var combined = BuildResolvers(declarations);

        var argumentsInProcess =
            arguments.Select(ToProcess)
            .ToImmutableList();

        var valueInProcessResult =
            Interpret(
                functionName,
                argumentsInProcess,
                combined,
                BuildInfixOperatorMap(declarations),
                evaluationConfig);

        return valueInProcessResult.Map(ToElm);
    }

    /// <summary>
    /// Invokes the function identified by <paramref name="functionName"/> with the given
    /// <paramref name="arguments"/>, resolving against the supplied <paramref name="declarations"/>
    /// via the combined <see cref="PineBuiltinResolver(Application)"/> /
    /// <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/> resolver.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        Interpret(functionName, arguments, declarations, EvaluationConfig.Default);

    /// <summary>
    /// Invokes a declared function with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var combined = BuildResolvers(declarations);

        return
            Interpret(
                functionName,
                arguments,
                combined,
                BuildInfixOperatorMap(declarations),
                evaluationConfig);
    }

    /// <summary>
    /// Invokes the function identified by <paramref name="functionName"/> with the given
    /// <paramref name="arguments"/>, using <paramref name="resolveApplication"/> to resolve
    /// the call (and any further applications reached during evaluation of the body).
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing the runtime failure (with its Elm
    /// call stack) on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        Func<Application, ApplicationResolution> resolveApplication) =>
        Interpret(functionName, arguments, resolveApplication, infixOperators: null);

    /// <summary>
    /// As <see cref="Interpret(DeclQualifiedName, IReadOnlyList{PineValueInProcess}, Func{Application, ApplicationResolution})"/>,
    /// but additionally consults <paramref name="infixOperators"/> for source-defined infix
    /// operator dispatch.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        Func<Application, ApplicationResolution> resolveApplication,
        IReadOnlyDictionary<string, DeclQualifiedName>? infixOperators)
        =>
        Interpret(
            functionName,
            arguments,
            resolveApplication,
            infixOperators,
            EvaluationConfig.Default);

    /// <summary>
    /// Invokes a function through a caller-supplied resolver with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> Interpret(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        Func<Application, ApplicationResolution> resolveApplication,
        IReadOnlyDictionary<string, DeclQualifiedName>? infixOperators,
        EvaluationConfig evaluationConfig)
    {
        var rootContext =
            new ApplicationContext(
                currentTopLevel: functionName,
                localBindings: LocalBindingEnvironment.Empty);

        var application =
            new Application(
                FunctionName: functionName,
                Arguments: [.. arguments],
                Context: rootContext);

        return
            RunTrampoline(
                initialExpression: null,
                initialEnv: rootContext,
                initialApplication: application,
                resolveApplication: resolveApplication,
                infixOperators: infixOperators,
                evaluationConfig: evaluationConfig);
    }

    /// <summary>
    /// Parses <paramref name="rootExpressionText"/> as an Elm expression and interprets it
    /// against the supplied <paramref name="declarations"/> via the combined
    /// <see cref="PineBuiltinResolver(Application)"/> /
    /// <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/> resolver.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing either a parse failure (with an empty
    /// call stack) or a runtime interpretation failure on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, ElmValue> ParseAndInterpretAsElmValue(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        ParseAndInterpretAsElmValue(
            rootExpressionText,
            declarations,
            EvaluationConfig.Default);

    /// <summary>
    /// Parses and interprets an expression with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, ElmValue> ParseAndInterpretAsElmValue(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var parseResult = ParseRootExpression(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return new ElmInterpretationError(parseErr, []);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        return InterpretAsElmValue(rootExpression, declarations, evaluationConfig);
    }

    /// <summary>
    /// Parses <paramref name="rootExpressionText"/> as an Elm expression and interprets it
    /// against the supplied <paramref name="declarations"/> via the combined
    /// <see cref="PineBuiltinResolver(Application)"/> /
    /// <see cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/> resolver.
    /// </summary>
    /// <returns>
    /// A <see cref="Result{ErrT, OkT}"/> containing the evaluated <see cref="ElmValue"/> on success,
    /// or an <see cref="ElmInterpretationError"/> describing either a parse failure (with an empty
    /// call stack) or a runtime interpretation failure on the error branch.
    /// </returns>
    public static Result<ElmInterpretationError, PineValueInProcess> ParseAndInterpret(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        ParseAndInterpret(
            rootExpressionText,
            declarations,
            EvaluationConfig.Default);

    /// <summary>
    /// Parses and interprets an expression with explicit evaluation quotas.
    /// </summary>
    public static Result<ElmInterpretationError, PineValueInProcess> ParseAndInterpret(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var parseResult = ParseRootExpression(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return new ElmInterpretationError(parseErr, []);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        return Interpret(rootExpression, declarations, evaluationConfig);
    }

    /// <summary>
    /// Builds an operator-symbol → function-name map from any
    /// <see cref="Concrete.Declaration.InfixDeclaration"/> entries in
    /// <paramref name="declarations"/>. The function name is materialized as a
    /// <see cref="DeclQualifiedName"/> in the same namespace as the infix declaration so
    /// the resolver dispatches it like any other top-level call.
    /// </summary>
    private static IReadOnlyDictionary<string, DeclQualifiedName> BuildInfixOperatorMap(
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
    {
        return BuildInfixOperatorMap(GetOrConvertDeclarations(declarations));
    }

    /// <summary>
    /// Builds an operator-symbol → function-name map from any
    /// <see cref="Concrete.Declaration.InfixDeclaration"/> entries in
    /// <paramref name="declarations"/>. The function name is materialized as a
    /// <see cref="DeclQualifiedName"/> in the same namespace as the infix declaration so
    /// the resolver dispatches it like any other top-level call.
    /// </summary>
    private static IReadOnlyDictionary<string, DeclQualifiedName> BuildInfixOperatorMap(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations) =>
        s_infixOperatorMaps.GetValue(declarations, static source => CreateInfixOperatorMap(source));

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration>,
        IReadOnlyDictionary<string, DeclQualifiedName>>
        s_infixOperatorMaps = [];

    private static IReadOnlyDictionary<string, DeclQualifiedName> CreateInfixOperatorMap(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations)
    {
        var map = new Dictionary<string, DeclQualifiedName>();

        foreach (var name in s_builtinFunctionResolvers.Keys)
            map[name.FullName] = name;

        foreach (var (declName, declaration) in declarations)
        {
            // Syntax-preserving canonicalization qualifies operator targets without introducing an application node.
            if (declaration is PreparedDeclaration.FunctionDeclaration)
                map[declName.FullName] = declName;

            if (declaration is PreparedDeclaration.InfixDeclaration infixDecl)
            {
                map[infixDecl.Infix.Operator] =
                    DeclQualifiedName.Create(
                        namespaces: declName.Namespaces,
                        declName: infixDecl.Infix.FunctionName);
            }
        }

        return map;
    }

    /// <summary>
    /// As <see cref="ParseAndInterpret(string, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>,
    /// but additionally returns an <see cref="ElmSyntaxInterpreterEvalWorkCounters"/>
    /// snapshot describing how much work the interpreter performed.
    /// </summary>
    /// <returns>
    /// A tuple of the usual interpretation <see cref="Result{ErrT, OkT}"/> and the
    /// counters snapshot. Parse failures yield zero counters because the trampoline never ran.
    /// </returns>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations)
        =>
        ParseAndInterpretWithCounters(
            rootExpressionText,
            declarations,
            EvaluationConfig.Default);

    /// <summary>
    /// Parses and interprets an expression with counters and explicit evaluation quotas.
    /// </summary>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        EvaluationConfig evaluationConfig)
    {
        var parseResult = ParseRootExpression(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return (new ElmInterpretationError(parseErr, []), default);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        var invocationCounter = new InvocationCounter();

        var combined =
            new DefaultApplicationResolver(
                CombineResolvers(
                    [
                    DebugResolver,
                    app => PineBuiltinResolverCounting(app, invocationCounter),
                    app => UserDefinedResolver(app, declarations),
                    ]),
                new Prepared(GetOrConvertDeclarations(declarations)),
                enableDefaultBuiltins: false).Resolve;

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
                infixOperators: BuildInfixOperatorMap(declarations),
                invocationLogger: invocationCounter,
                evaluationConfig: evaluationConfig);

        return (result, invocationCounter.ToReadOnly());
    }

    /// <summary>
    /// As <see cref="ParseAndInterpretWithCounters(string, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>,
    /// but additionally invokes <paramref name="onApplication"/> on every direct or
    /// function-value function application observed by the interpreter. The default
    /// counting <see cref="IInvocationLogger"/> implementation is constructed with this
    /// delegate so all counter updates AND the per-application callback are forwarded
    /// from a single sink — the returned counters and the entries observed by
    /// <paramref name="onApplication"/> are therefore guaranteed to agree.
    /// </summary>
    /// <param name="rootExpressionText">The Elm expression text to parse and evaluate.</param>
    /// <param name="declarations">User-defined declarations available to the root expression.</param>
    /// <param name="onApplication">
    /// Callback invoked once for each <see cref="ApplicationLogEntry"/> the interpreter
    /// dispatches. Tests typically supply <c>list.Add</c> here to capture a trace they
    /// can later search or render.
    /// </param>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        Action<ApplicationLogEntry> onApplication)
        =>
        ParseAndInterpretWithCounters(
            rootExpressionText,
            declarations,
            onApplication,
            EvaluationConfig.Default);

    /// <summary>
    /// Parses and interprets an expression with counters, application logging, and explicit
    /// evaluation quotas.
    /// </summary>
    public static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        ParseAndInterpretWithCounters(
        string rootExpressionText,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        Action<ApplicationLogEntry> onApplication,
        EvaluationConfig evaluationConfig)
    {
        var parseResult = ParseRootExpression(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return (new ElmInterpretationError(parseErr, []), default);
        }

        if (parseResult.IsOkOrNull() is not { } rootExpression)
        {
            throw new NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        return InterpretWithCounters(rootExpression, declarations, onApplication, evaluationConfig);
    }

    internal static (Result<ElmInterpretationError, PineValueInProcess> Result, ElmSyntaxInterpreterEvalWorkCounters Counters)
        InterpretWithCounters(
        Concrete.Expression rootExpression,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        Action<ApplicationLogEntry> onApplication,
        EvaluationConfig evaluationConfig)
    {
        var invocationCounter = new InvocationCounter(onApplication);

        var combined =
            new DefaultApplicationResolver(
                CombineResolvers(
                    [
                    DebugResolver,
                    app => PineBuiltinResolverCounting(app, invocationCounter),
                    app => UserDefinedResolver(app, declarations),
                    ]),
                new Prepared(GetOrConvertDeclarations(declarations)),
                enableDefaultBuiltins: false).Resolve;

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
                infixOperators: BuildInfixOperatorMap(declarations),
                invocationLogger: invocationCounter,
                evaluationConfig: evaluationConfig);

        return (result, invocationCounter.ToReadOnly());
    }

    /// <summary>
    /// Parses <paramref name="rootExpressionText"/> as an Elm expression directly via
    /// <see cref="ElmSyntaxParser.ParseExpression(string)"/>. Exposed internally so collaborating
    /// helpers (for example <c>CompareInterpreterWithIntermediateVM</c> in the test assembly) can
    /// decompose the parsed form to extract a top-level function call's arguments.
    /// </summary>
    internal static Result<string, Concrete.Expression> ParseRootExpressionForDecomposition(
        string rootExpressionText) =>
        ParseRootExpression(rootExpressionText);

    /// <summary>
    /// Parses <paramref name="rootExpressionText"/> as an Elm expression directly via
    /// <see cref="ElmSyntaxParser.ParseExpression(string)"/>.
    /// </summary>
    private static Result<string, Concrete.Expression> ParseRootExpression(
        string rootExpressionText)
    {
        var parseResult = ElmSyntaxParser.ParseExpression(rootExpressionText);

        if (parseResult.IsErrOrNull() is { } parseErr)
        {
            return "Failed to parse root expression: " + parseErr;
        }

        if (parseResult.IsOkOrNull() is not { } parsedExpression)
        {
            throw new NotImplementedException(
                "Unexpected parse result type: " + parseResult.GetType().FullName);
        }

        return parsedExpression;
    }

    // ------------------------------------------------------------------------
    // CEK-style trampoline
    //
    // The original interpreter walked the AST by ordinary C# recursion through
    // EvaluateExpression / ResolveFunctionOrValue / DriveResolution. That bounded
    // the interpreter by the .NET thread stack and gave callers no way to
    // surface an Elm-level stack trace for runtime errors.
    //
    // This implementation evaluates expressions via an explicit loop that
    // manipulates:
    //
    //   * a (expression-to-evaluate, environment) state OR a (return-value) state,
    //   * a Stack<Kont> of pending "what to do once the current subexpression
    //     yields a value" continuations,
    //   * a Stack<DeclQualifiedName> recording the currently active Elm call
    //     frames (used to produce stack traces in ElmInterpretationException).
    //
    // Each continuation tag represents pending work after a subexpression returns.
    // Entering a user-defined function body pushes
    // a Kont.CallFrame so the trace can be captured at any point of evaluation.
    // If the top continuation is already a CallFrame, the new call is in tail
    // position and replaces it, keeping tail-recursive execution at bounded depth.
    // Evaluation quotas bound the number of loop iterations and live
    // continuations so non-terminating programs return an Elm-level error
    // instead of exhausting process resources.
    // ------------------------------------------------------------------------

    /// <summary>
    /// Entry point of the trampoline. At most one of <paramref name="initialExpression"/>
    /// and <paramref name="initialApplication"/> is non-null:
    /// expression-evaluation starts from <paramref name="initialExpression"/>; direct-call
    /// entry points (<see cref="Interpret(DeclQualifiedName, IReadOnlyList{PineValueInProcess}, Func{Application, ApplicationResolution})"/>)
    /// start by resolving <paramref name="initialApplication"/>.
    /// </summary>
    private static Result<ElmInterpretationError, PineValueInProcess> RunTrampoline(
        PreparedExpression? initialExpression,
        ApplicationContext initialEnv,
        Application? initialApplication,
        Func<Application, ApplicationResolution> resolveApplication,
        IReadOnlyDictionary<string, DeclQualifiedName>? infixOperators,
        IInvocationLogger? invocationLogger = null,
        EvaluationConfig? evaluationConfig = null)
    {
        var kstack = new Stack<Kont>();
        invocationLogger ??= s_ambientInvocationLogger.Value ?? new InvocationCounter();
        evaluationConfig ??= EvaluationConfig.Default;
        evaluationConfig.CancellationToken.ThrowIfCancellationRequested();

        if (evaluationConfig.ExpressionObservers is not null && evaluationConfig.ExpressionObserver is not null)
        {
            throw new ArgumentException(
                "ExpressionObservers and ExpressionObserver cannot both be configured.",
                nameof(evaluationConfig));
        }

        var expressionObservers = evaluationConfig.ExpressionObservers;
        var expressionObserver = evaluationConfig.ExpressionObserver;
        var hasObservers = expressionObservers is { Count: > 0 } || expressionObserver is not null;

        var applicationCache = CreateApplicationCacheExecution(resolveApplication, evaluationConfig);

        var nullaryValues = CreateNullaryValueCacheExecution(resolveApplication, infixOperators, evaluationConfig);

        var directResolver =
            applicationCache is null &&
            resolveApplication.Target is DefaultApplicationResolver defaultOwner &&
            defaultOwner.SupportsDirectResolution &&
            resolveApplication.GetInvocationList().Length is 1
            ?
            defaultOwner
            :
            null;

        var fastCounter =
            invocationLogger is InvocationCounter counter && !counter.NeedsApplicationLog
            ?
            counter
            :
            null;

        long instructionCount = 0;

        // Either: (currentExpr, currentEnv) is the next thing to evaluate ("Eval" mode),
        // or currentValue holds the value about to be returned to the top kont ("Return" mode).
        var currentExpr = initialExpression;
        var currentEnv = initialEnv;
        PineValueInProcess? currentValue = null;

        if (initialApplication is not null)
        {
            // Direct-call entry: we start in an unusual state – no expression yet, we need to
            // resolve the top-level application first. Applying the initial application may
            // either immediately produce a value (Resolved) or switch us into evaluating a
            // function body (ContinueWithFunction, which pushes a CallFrame).

            var applyCallResult =
                ApplyResolvedCall(
                    application: initialApplication,
                    resolveApplication: resolveApplication,
                    kstack: kstack,
                    invocationLogger: invocationLogger,
                    nullaryValues: nullaryValues,
                    applicationCache: applicationCache,
                    expressionObserver: expressionObserver);

            if (applyCallResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is { } applyErr)
                return applyErr;

            if (currentExpr is null && kstack.Count is 0)
                return currentValue!;
        }
        else if (initialExpression is null)
        {
            throw new ArgumentException(
                "RunTrampoline requires either initialExpression or initialApplication.");
        }

        while (true)
        {
            evaluationConfig.CancellationToken.ThrowIfCancellationRequested();

            invocationLogger.OnInstructionLoop();
            instructionCount++;

            if (evaluationConfig.InstructionCountLimit is { } instructionCountLimit &&
                instructionCount > instructionCountLimit)
            {
                return
                    MakeQuotaExhaustedError(
                        EvaluationQuotaKind.InstructionCount,
                        instructionCountLimit,
                        instructionCount,
                        kstack);
            }

            if (evaluationConfig.ContinuationDepthLimit is { } continuationDepthLimit &&
                kstack.Count > continuationDepthLimit)
            {
                return
                    MakeQuotaExhaustedError(
                        EvaluationQuotaKind.ContinuationDepth,
                        continuationDepthLimit,
                        kstack.Count,
                        kstack);
            }

            if (currentExpr is not null)
            {
                if (hasObservers)
                {
                    if (expressionObservers is not null)
                    {
                        if (expressionObservers.TryGetValue(currentExpr, out var observer))
                            kstack.Push(new Kont.ObserveResult(observer));
                    }
                    else if (expressionObserver!.ShouldObserve(currentExpr))
                    {
                        kstack.Push(new Kont.ObserveExpression(expressionObserver, currentExpr));
                    }
                }

                // ---- Eval mode ------------------------------------------------

                switch (currentExpr)
                {
                    case PreparedExpression.ValueLiteral literal:
                        currentValue = literal.Value;
                        currentExpr = null;
                        break;

                    case PreparedExpression.Negation negation:
                        kstack.Push(new Kont.Negate());
                        currentExpr = negation.Expression;
                        break;

                    case PreparedExpression.ListExpr listExpr:
                        {
                            var nodes = listExpr.Elements;

                            if (nodes.Count is 0)
                            {
                                currentValue = PineValueInProcess.EmptyList;
                                currentExpr = null;
                                break;
                            }

                            var accumulated = new PineValueInProcess[nodes.Count];

                            kstack.Push(
                                new Kont.BuildList(
                                    Elements: nodes,
                                    NextIndex: 0,
                                    Accumulated: accumulated,
                                    Env: currentEnv));

                            currentExpr = nodes[0];
                            break;
                        }

                    case PreparedExpression.TupledExpression tupledExpression:
                        {
                            var nodes = tupledExpression.Elements;

                            if (nodes.Count is 0)
                            {
                                currentValue = PineValueInProcess.EmptyList;
                                currentExpr = null;
                                break;
                            }

                            var accumulated = new PineValueInProcess[nodes.Count];

                            kstack.Push(
                                new Kont.BuildList(
                                    Elements: nodes,
                                    NextIndex: 0,
                                    Accumulated: accumulated,
                                    Env: currentEnv));

                            currentExpr = nodes[0];
                            break;
                        }

                    case PreparedExpression.IfBlock ifBlock:
                        kstack.Push(
                            new Kont.IfBranch(
                                ThenBranch: ifBlock.ThenBlock,
                                ElseBranch: ifBlock.ElseBlock,
                                Env: currentEnv));

                        currentExpr = ifBlock.Condition;
                        break;

                    case PreparedExpression.RecordExpr recordExpr:
                        {
                            var fields = recordExpr.Fields;

                            if (fields.Count is 0)
                            {
                                currentValue = BuildRecordValue([]);
                                currentExpr = null;
                                break;
                            }

                            var accumulated =
                                new (string FieldName, PineValue FieldNameValue, PineValueInProcess FieldValue)[fields.Count];

                            kstack.Push(
                                new Kont.BuildRecord(
                                    Fields: fields,
                                    NextIndex: 0,
                                    Accumulated: accumulated,
                                    Env: currentEnv));

                            currentExpr = fields[0].Value;
                            break;
                        }

                    case PreparedExpression.Identifier functionOrValue:
                        {
                            // Bare name lookup. If it resolves to a local binding, return it directly;
                            // otherwise it's a nullary application which is handled by the same path
                            // as a full application with zero arguments.
                            if (functionOrValue.QualifiedName.Namespaces.Count is 0
                                && currentEnv.LocalBindings.TryGetValue(
                                    functionOrValue.QualifiedName.DeclName,
                                    out var localValue))
                            {
                                currentValue = localValue;
                                currentExpr = null;
                                break;
                            }

                            var applyResult =
                                ApplyDirectOrFallback(
                                    functionName: functionOrValue.QualifiedName,
                                    arguments: [],
                                    env: currentEnv,
                                    resolveApplication: resolveApplication,
                                    directResolver: directResolver,
                                    fastCounter: fastCounter,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    nullaryValues: nullaryValues,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (applyResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is { } error)
                                return error;

                            break;
                        }

                    case PreparedExpression.Application application:
                        {
                            var functionExpression = application.Function;

                            var args = application.Arguments;

                            if (args.Count is 0)
                            {
                                // Degenerate: an Application node with zero arguments. Reduce to
                                // evaluating the function expression in the current environment;
                                // if it happens to be a bare FunctionOrValue, the next iteration's
                                // FunctionOrValue branch handles local-binding lookup and resolver
                                // dispatch consistently.
                                currentExpr = functionExpression;
                                break;
                            }

                            var accumulated = new PineValueInProcess[args.Count];

                            if (functionExpression is PreparedExpression.Identifier fnOrVal)
                            {
                                kstack.Push(
                                    new Kont.BuildArgs(
                                        FunctionOrValue: fnOrVal,
                                        Arguments: args,
                                        NextIndex: 0,
                                        Accumulated: accumulated,
                                        Env: currentEnv));
                            }
                            else
                            {
                                // Function position is an arbitrary expression (e.g. a lambda,
                                // an `if`, a record-field access). Evaluate the arguments first
                                // (matching the BuildArgs path's left-to-right argument order),
                                // then evaluate the function expression and apply its value.
                                kstack.Push(
                                    new Kont.BuildArgsForValue(
                                        FunctionExpr: functionExpression,
                                        Arguments: args,
                                        NextIndex: 0,
                                        Accumulated: accumulated,
                                        Env: currentEnv));
                            }

                            currentExpr = args[0];
                            break;
                        }

                    case PreparedExpression.LambdaExpression lambdaExpression:
                        {
                            // A lambda evaluates to a closure value capturing the current local
                            // bindings (so any free variables in the body resolve to their values
                            // at the moment the lambda was reached, not at the moment the closure
                            // is finally invoked) and the surrounding top-level declaration name
                            // (so post-invocation stack traces remain coherent).
                            currentValue =
                                new ElmClosureInProcess(
                                    source: new ElmClosureInProcess.SourceRef.Lambda(lambdaExpression),
                                    parameterCount: lambdaExpression.Arguments.Count,
                                    argumentsAlreadyCollected: [],
                                    capturedBindings: currentEnv.LocalBindingEnvironment.Snapshot(),
                                    capturedTopLevel: currentEnv.CurrentTopLevel);

                            currentExpr = null;
                            break;
                        }

                    case PreparedExpression.LetExpression letExpression:
                        {
                            var decls = letExpression.Declarations;

                            if (decls.Count is 0)
                            {
                                currentExpr = letExpression.Expression;
                                break;
                            }

                            var extended = new Dictionary<string, PineValueInProcess>();

                            var letBindings =
                                currentEnv.LocalBindingEnvironment.CreateMutableChild(extended);

                            // Implements Elm's letrec semantics: every binding in the let
                            // group is mutually visible, regardless of source order. Pre-build
                            // closures for parameterised LetFunction bindings (their bodies
                            // are not yet evaluated, so they can freely reference any sibling
                            // through the shared mutable let layer), then evaluate
                            // non-function bindings in dependency order.

                            var prepareResult =
                                PrepareLetGroupAndSortNonFunctionDecls(
                                    letExpression: letExpression,
                                    letBindings: letBindings,
                                    extended: extended,
                                    outerTopLevel: currentEnv.CurrentTopLevel,
                                    kstack: kstack);

                            if (prepareResult.IsOkOrNull() is { } sortedNonFunctionDecls)
                            {
                                if (sortedNonFunctionDecls.Count is 0)
                                {
                                    currentEnv =
                                        new ApplicationContext(
                                            currentTopLevel: currentEnv.CurrentTopLevel,
                                            localBindings: letBindings);

                                    currentExpr = letExpression.Expression;
                                    break;
                                }

                                // Start evaluating the first non-function let binding's RHS.
                                var beginNextResult =
                                    BeginNextLetDecl(
                                        decls: sortedNonFunctionDecls,
                                        nextIndex: 0,
                                        extended: extended,
                                        body: letExpression.Expression,
                                        outerEnv:
                                        new ApplicationContext(
                                            currentTopLevel: currentEnv.CurrentTopLevel,
                                            localBindings: letBindings),
                                        kstack: kstack);

                                if (beginNextResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                    { } beginNextErr)
                                {
                                    return beginNextErr;
                                }

                                break;
                            }
                            else
                            {
                                if (prepareResult.IsErrOrNull() is { } prepareErr)
                                {
                                    return prepareErr;
                                }

                                throw new NotImplementedException(
                                    "Unexpected type of result: " + prepareResult.GetType().FullName);
                            }
                        }

                    case PreparedExpression.CaseExpression caseExpression:
                        kstack.Push(
                            new Kont.MatchCase(
                                Dispatch: caseExpression.Dispatch,
                                Env: currentEnv,
                                ScrutineeExpr: caseExpression.Expression));

                        currentExpr = caseExpression.Expression;
                        break;

                    case PreparedExpression.RecordAccess recordAccess:
                        {
                            // Push a continuation that, once the record-position expression
                            // produces a value, looks up the requested field on it.
                            kstack.Push(
                                new Kont.AccessRecordField(
                                    FieldName: recordAccess.FieldName,
                                    FieldNameValue: recordAccess.FieldNameValue));

                            currentExpr = recordAccess.Record;
                            break;
                        }

                    case PreparedExpression.RecordAccessFunction recordAccessFunction:
                        {
                            currentValue =
                                ElmRecordAccessChainInProcess.CreateFromFieldNames([recordAccessFunction.FieldName]);

                            currentExpr = null;
                            break;
                        }

                    case PreparedExpression.RecordUpdateExpression recordUpdate:
                        {
                            var fields = recordUpdate.Fields;

                            if (fields.Count is 0)
                            {
                                return
                                    MakeRuntimeError(
                                        "Record update with no field assignments.",
                                        kstack);
                            }

                            var accumulated = new (string, PineValue, PineValueInProcess)[fields.Count];

                            if (currentEnv.LocalBindings.TryGetValue(recordUpdate.RecordName, out var localRecord))
                            {
                                if (GetRecordUpdateTargetError(localRecord, kstack) is { } targetError)
                                    return targetError;

                                kstack.Push(
                                    new Kont.BuildRecordUpdate(
                                        OriginalRecord: localRecord,
                                        Fields: fields,
                                        NextIndex: 0,
                                        Accumulated: accumulated,
                                        Env: currentEnv));

                                currentExpr = fields[0].Value;
                                break;
                            }

                            kstack.Push(
                                new Kont.BuildRecordUpdate(
                                    OriginalRecord: null,
                                    Fields: fields,
                                    NextIndex: -1,
                                    Accumulated: accumulated,
                                    Env: currentEnv));

                            var recordResult =
                                ApplyDirectOrFallback(
                                    functionName: DeclQualifiedName.CreateOwned([], recordUpdate.RecordName),
                                    arguments: [],
                                    env: currentEnv,
                                    resolveApplication: resolveApplication,
                                    directResolver: directResolver,
                                    fastCounter: fastCounter,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    nullaryValues: nullaryValues,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (recordResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } recordError)
                            {
                                return recordError;
                            }

                            break;
                        }

                    case PreparedExpression.OperatorApplication operatorApplication:
                        {
                            // Translate the operator into the corresponding source-defined
                            // function call directly via a continuation frame so we never
                            // allocate synthetic AST nodes or probe expression observers for them.
                            var opSymbol = operatorApplication.Operator;

                            if (infixOperators is null
                                || !infixOperators.TryGetValue(opSymbol, out var opFunctionName))
                            {
                                return
                                    MakeRuntimeError(
                                        "No infix declaration found for operator '" + opSymbol + "'.",
                                        kstack);
                            }

                            kstack.Push(
                                new Kont.BuildOperatorArgs(
                                    FunctionName: opFunctionName,
                                    Right: operatorApplication.Right,
                                    LeftValue: null,
                                    Env: currentEnv));

                            currentExpr = operatorApplication.Left;
                            break;
                        }

                    case PreparedExpression.PrefixOperator prefixOperator:
                        {
                            // The `(<op>)` prefix form denotes the function value referenced
                            // by the operator's infix declaration. Dispatch directly without
                            // allocating a synthetic Identifier AST node.
                            var opSymbol = prefixOperator.Operator;

                            if (infixOperators is null
                                || !infixOperators.TryGetValue(opSymbol, out var opFunctionName))
                            {
                                return
                                    MakeRuntimeError(
                                        "No infix declaration found for operator '" + opSymbol + "'.",
                                        kstack);
                            }

                            if (opFunctionName.Namespaces.Count is 0
                                && currentEnv.LocalBindings.TryGetValue(opFunctionName.DeclName, out var localOpValue))
                            {
                                currentValue = localOpValue;
                                currentExpr = null;
                                break;
                            }

                            var prefixResult =
                                ApplyDirectOrFallback(
                                    functionName: opFunctionName,
                                    arguments: [],
                                    env: currentEnv,
                                    resolveApplication: resolveApplication,
                                    directResolver: directResolver,
                                    fastCounter: fastCounter,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    nullaryValues: nullaryValues,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (prefixResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } prefixError)
                            {
                                return prefixError;
                            }

                            break;
                        }

                    case PreparedExpression.GLSLExpression:
                        throw new NotImplementedException(
                            "RunTrampoline does not handle expression variant: " + currentExpr.GetType().Name);

                    default:
                        throw new NotImplementedException(
                            "RunTrampoline does not handle expression variant: " + currentExpr.GetType().Name);
                }
            }
            else
            {
                // ---- Return mode ---------------------------------------------

                if (kstack.Count is 0)
                {
                    if (currentValue is null)
                    {
                        throw new InvalidOperationException(
                            "Trampoline terminated without a value.");
                    }

                    return currentValue;
                }

                var top = kstack.Pop();
                var value = currentValue!;

                switch (top.Tag)
                {
                    case Kont.Kind.ObserveResult:
                        {
                            var observe = top.AsObserveResult;

                            if (nullaryValues is null)
                                observe.Observer(value);

                            else
                                nullaryValues.Observe(observe.Observer, value);

                            break;
                        }

                    case Kont.Kind.ObserveExpression:
                        {
                            var observe = top.AsObserveExpression;

                            if (nullaryValues is null)
                                observe.Observer.OnResult(observe.Expression, value);

                            else
                                nullaryValues.ObserveExpression(observe.Observer, observe.Expression, value);

                            break;
                        }

                    case Kont.Kind.MemoizeResult:
                        nullaryValues!.Complete(top.AsMemoizeResult.Entry, value);
                        break;

                    case Kont.Kind.CacheApplicationResult:
                        applicationCache!.Complete(top.AsCacheApplicationResult.Entries, value);
                        break;

                    case Kont.Kind.Negate:
                        {
                            if (!ContainsOpaque(value) && value.AsInteger() is { } intValue)
                            {
                                currentValue = MakeInteger(-intValue);
                                break;
                            }

                            if (!ContainsOpaque(value) && value.GetLength() is 4 &&
                                PineValueInProcess.AreEqual(value.GetElementAt(1), ElmValue.ElmFloatTypeTagNameAsValue) &&
                                value.GetElementAt(2).AsInteger() is { } numerator)
                            {
                                currentValue =
                                    ElmValueInProcess.CreateChoice(
                                        s_elmFloatTagName,
                                        [PineValueInProcess.CreateInteger(-numerator), value.GetElementAt(3)]);

                                break;
                            }

                            return
                                MakeRuntimeError(
                                    "Negation requires an integer or float value, got "
                                    + RenderArgumentForError(value).rendered,
                                    kstack);
                        }

                    case Kont.Kind.BuildList:
                        {
                            var buildList = top.AsBuildList;
                            buildList.Accumulated[buildList.NextIndex] = value;
                            var next = buildList.NextIndex + 1;

                            if (next == buildList.Elements.Count)
                            {
                                currentValue = PineValueInProcess.CreateList(buildList.Accumulated);
                                break;
                            }

                            kstack.Push(buildList with { NextIndex = next });
                            currentExpr = buildList.Elements[next];
                            currentEnv = buildList.Env;
                            currentValue = null;
                            break;
                        }

                    case Kont.Kind.IfBranch:
                        {
                            var ifBranch = top.AsIfBranch;
                            var conditionIsTrue = IsElmTrue(value);

                            currentExpr =
                                conditionIsTrue
                                ?
                                ifBranch.ThenBranch
                                :
                                ifBranch.ElseBranch;

                            currentEnv = ifBranch.Env;
                            currentValue = null;
                            break;
                        }

                    case Kont.Kind.BuildRecord:
                        {
                            var buildRecord = top.AsBuildRecord;
                            /*
                             * The record expressions in the Elm syntax model must already come sorted,
                             * so we dont sort the fields here.
                             * */

                            var fieldName = buildRecord.Fields[buildRecord.NextIndex].FieldName;
                            var fieldNameValue = buildRecord.Fields[buildRecord.NextIndex].FieldNameValue;

                            buildRecord.Accumulated[buildRecord.NextIndex] = (fieldName, fieldNameValue, value);

                            var next = buildRecord.NextIndex + 1;

                            if (next == buildRecord.Fields.Count)
                            {
                                currentValue = BuildRecordValue(buildRecord.Accumulated);
                                break;
                            }

                            kstack.Push(buildRecord with { NextIndex = next });
                            currentExpr = buildRecord.Fields[next].Value;
                            currentEnv = buildRecord.Env;
                            currentValue = null;
                            break;
                        }

                    case Kont.Kind.BuildArgs:
                        {
                            var buildArgs = top.AsBuildArgs;
                            buildArgs.Accumulated[buildArgs.NextIndex] = value;
                            var next = buildArgs.NextIndex + 1;

                            if (next < buildArgs.Arguments.Count)
                            {
                                kstack.Push(buildArgs with { NextIndex = next });
                                currentExpr = buildArgs.Arguments[next];
                                currentEnv = buildArgs.Env;
                                currentValue = null;
                                break;
                            }

                            // All arguments evaluated: dispatch the call.
                            //
                            // Unqualified names are first tried as local bindings: if the binding
                            // holds an ElmFunction value (a closure created by partial application
                            // or a lambda), the call is dispatched against that closure rather
                            // than the resolver. This is what makes a let-bound partial
                            // application like `let addTen = add 10 in addTen 32` apply against
                            // the local closure instead of trying to look up `addTen` as a
                            // top-level declaration.
                            if (buildArgs.FunctionOrValue.QualifiedName.Namespaces.Count is 0
                                && buildArgs.Env.LocalBindings.TryGetValue(
                                    buildArgs.FunctionOrValue.QualifiedName.DeclName,
                                    out var localFnValue))
                            {
                                var localResult =
                                    ApplyFunctionValue(
                                        functionValue: localFnValue,
                                        functionRenderForError: buildArgs.FunctionOrValue.QualifiedName.DeclName,
                                        newArguments: buildArgs.Accumulated,
                                        callerEnv: buildArgs.Env,
                                        kstack: kstack,
                                        invocationLogger: invocationLogger,
                                        applicationCache: applicationCache,
                                        expressionObserver: expressionObserver);

                                if (localResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                    { } localErr)
                                {
                                    return localErr;
                                }

                                break;
                            }

                            var applyResult =
                                ApplyDirectOrFallback(
                                    functionName: buildArgs.FunctionOrValue.QualifiedName,
                                    arguments: buildArgs.Accumulated,
                                    env: buildArgs.Env,
                                    resolveApplication: resolveApplication,
                                    directResolver: directResolver,
                                    fastCounter: fastCounter,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    nullaryValues: nullaryValues,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (applyResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is { } applyErr)
                                return applyErr;

                            break;
                        }

                    case Kont.Kind.BuildOperatorArgs:
                        {
                            var buildOp = top.AsBuildOperatorArgs;

                            if (buildOp.LeftValue is null)
                            {
                                kstack.Push(buildOp with { LeftValue = value });
                                currentExpr = buildOp.Right;
                                currentEnv = buildOp.Env;
                                currentValue = null;
                                break;
                            }

                            PineValueInProcess[] opArgs = [buildOp.LeftValue, value];

                            if (buildOp.FunctionName.Namespaces.Count is 0
                                && buildOp.Env.LocalBindings.TryGetValue(
                                    buildOp.FunctionName.DeclName,
                                    out var localOpFn))
                            {
                                var localOpResult =
                                    ApplyFunctionValue(
                                        functionValue: localOpFn,
                                        functionRenderForError: buildOp.FunctionName.DeclName,
                                        newArguments: opArgs,
                                        callerEnv: buildOp.Env,
                                        kstack: kstack,
                                        invocationLogger: invocationLogger,
                                        applicationCache: applicationCache,
                                        expressionObserver: expressionObserver);

                                if (localOpResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                    { } localOpErr)
                                {
                                    return localOpErr;
                                }

                                break;
                            }

                            var opApplyResult =
                                ApplyDirectOrFallback(
                                    functionName: buildOp.FunctionName,
                                    arguments: opArgs,
                                    env: buildOp.Env,
                                    resolveApplication: resolveApplication,
                                    directResolver: directResolver,
                                    fastCounter: fastCounter,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    nullaryValues: nullaryValues,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (opApplyResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } opApplyErr)
                            {
                                return opApplyErr;
                            }

                            break;
                        }

                    case Kont.Kind.BuildArgsForValue:
                        {
                            var buildArgsForValue = top.AsBuildArgsForValue;
                            buildArgsForValue.Accumulated[buildArgsForValue.NextIndex] = value;
                            var next = buildArgsForValue.NextIndex + 1;

                            if (next < buildArgsForValue.Arguments.Count)
                            {
                                kstack.Push(buildArgsForValue with { NextIndex = next });
                                currentExpr = buildArgsForValue.Arguments[next];
                                currentEnv = buildArgsForValue.Env;
                                currentValue = null;
                                break;
                            }

                            // All arguments evaluated. Now evaluate the function expression and
                            // apply its value via the ApplyEvaluatedFunction continuation.
                            kstack.Push(
                                new Kont.ApplyEvaluatedFunction(
                                    Arguments: buildArgsForValue.Accumulated,
                                    Env: buildArgsForValue.Env));

                            currentExpr = buildArgsForValue.FunctionExpr;
                            currentEnv = buildArgsForValue.Env;
                            currentValue = null;
                            break;
                        }

                    case Kont.Kind.ApplyEvaluatedFunction:
                        {
                            var applyEvaluatedFunction = top.AsApplyEvaluatedFunction;

                            var applyResult =
                                ApplyFunctionValue(
                                    functionValue: value,
                                    functionRenderForError: null,
                                    newArguments: applyEvaluatedFunction.Arguments,
                                    callerEnv: applyEvaluatedFunction.Env,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (applyResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is { } applyErr)
                                return applyErr;

                            break;
                        }

                    case Kont.Kind.AfterCall:
                        {
                            var afterCall = top.AsAfterCall;
                            // The body of a saturated call has produced a value; if extra args
                            // remain (over-application), apply them to the returned value.
                            var afterCallApplyResult =
                                ApplyFunctionValue(
                                    functionValue: value,
                                    functionRenderForError: null,
                                    newArguments: afterCall.ExtraArgs,
                                    callerEnv: afterCall.Env,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (afterCallApplyResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } afterCallApplyErr)
                            {
                                return afterCallApplyErr;
                            }

                            break;
                        }

                    case Kont.Kind.LetBindFunction:
                        {
                            var letBindFunction = top.AsLetBindFunction;
                            letBindFunction.Extended[letBindFunction.BindingName] = value;

                            var beginNextResult =
                                BeginNextLetDecl(
                                    decls: letBindFunction.Remaining,
                                    nextIndex: letBindFunction.NextIndex + 1,
                                    extended: letBindFunction.Extended,
                                    body: letBindFunction.Body,
                                    outerEnv: letBindFunction.Outer,
                                    kstack: kstack);

                            if (beginNextResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } beginNextErr)
                            {
                                return beginNextErr;
                            }

                            break;
                        }

                    case Kont.Kind.LetBindDestructure:
                        {
                            var letBindDestructure = top.AsLetBindDestructure;

                            try
                            {
                                BindPattern(
                                    letBindDestructure.Pattern,
                                    value,
                                    letBindDestructure.Extended);
                            }
                            catch (Exception ex)
                            {
                                return MakeRuntimeError(ex.Message, kstack);
                            }

                            var beginNextResult =
                                BeginNextLetDecl(
                                    decls: letBindDestructure.Remaining,
                                    nextIndex: letBindDestructure.NextIndex + 1,
                                    extended: letBindDestructure.Extended,
                                    body: letBindDestructure.Body,
                                    outerEnv: letBindDestructure.Outer,
                                    kstack: kstack);

                            if (beginNextResult.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is
                                { } beginNextErr)
                            {
                                return beginNextErr;
                            }

                            break;
                        }

                    case Kont.Kind.CallFrame:

                        // The call has produced its return value. Nothing to do: simply bubble
                        // the value up to the next continuation on the stack.
                        break;

                    case Kont.Kind.MatchCase:
                        {
                            var matchCase = top.AsMatchCase;
                            var matched = false;
                            var steps = matchCase.Dispatch.Steps;

                            for (var stepIndex = 0; stepIndex < steps.Count; stepIndex++)
                            {
                                var step = steps[stepIndex];

                                switch (step)
                                {
                                    case PreparedCaseDispatchSegment.ConstantValuePatterns constantCases:
                                        {
                                            PreparedExpression? matchedExpression = null;
                                            var cases = constantCases.Cases;

                                            for (var caseIndex = 0; caseIndex < cases.Count; caseIndex++)
                                            {
                                                var constantCase = cases[caseIndex];

                                                if (PineValueInProcess.AreEqual(value, constantCase.Value))
                                                {
                                                    matchedExpression = constantCase.Expression;
                                                    break;
                                                }
                                            }

                                            if (matchedExpression is null)
                                                break;

                                            currentEnv = matchCase.Env;
                                            currentExpr = matchedExpression;
                                            currentValue = null;
                                            matched = true;
                                            break;
                                        }

                                    case PreparedCaseDispatchSegment.DiscardCase discardCase:
                                        currentEnv = matchCase.Env;
                                        currentExpr = discardCase.Expression;
                                        currentValue = null;
                                        matched = true;
                                        break;

                                    case PreparedCaseDispatchSegment.PatternCase patternCase:
                                        {
                                            if (!PreparedParameterBindingLayout.ForPattern(patternCase.Pattern)
                                                .TryMatchAndBind(
                                                matchCase.Env.LocalBindingEnvironment,
                                                value,
                                                out var nextLocalBindings))
                                            {
                                                break;
                                            }

                                            currentEnv =
                                                ReferenceEquals(
                                                    nextLocalBindings,
                                                    matchCase.Env.LocalBindingEnvironment)
                                                ?
                                                matchCase.Env
                                                :
                                                new ApplicationContext(
                                                    currentTopLevel: matchCase.Env.CurrentTopLevel,
                                                    localBindings: nextLocalBindings);

                                            currentExpr = patternCase.Expression;
                                            currentValue = null;
                                            matched = true;
                                            break;
                                        }

                                    default:
                                        throw new NotImplementedException(
                                            "Kont.MatchCase does not handle dispatch step variant: " +
                                            step.GetType().Name);
                                }

                                if (matched)
                                    break;
                            }

                            if (!matched)
                            {
                                var renderedValue =
                                    RenderArgumentForError(value).rendered;

                                var scrutineeExprText =
                                    matchCase.ScrutineeExpr is { } scrutineeExpr
                                    ?
                                    "\nScrutinee expression: " + PreparedExpressionRendering.Render(scrutineeExpr)
                                    :
                                    "";

                                return
                                    MakeRuntimeError(
                                        ElmRuntimeErrorMessages.CaseNoMatch + "\nScrutinee value: "
                                        + renderedValue
                                        + scrutineeExprText,
                                        kstack);
                            }

                            break;
                        }

                    case Kont.Kind.AccessRecordField:
                        {
                            var accessRecordField = top.AsAccessRecordField;

                            try
                            {
                                var fieldValue =
                                    RecordAccess(
                                        value,
                                        fieldName: accessRecordField.FieldName,
                                        fieldNameValue: accessRecordField.FieldNameValue);

                                currentValue = fieldValue;
                            }
                            catch (Exception ex)
                            {
                                return MakeRuntimeError(ex.Message, kstack);
                            }
                        }

                        break;

                    case Kont.Kind.BuildRecordUpdate:
                        {
                            var buildRecordUpdate = top.AsBuildRecordUpdate;

                            if (buildRecordUpdate.NextIndex < 0)
                            {
                                // Just received the original record value.
                                if (GetRecordUpdateTargetError(value, kstack) is { } targetError)
                                    return targetError;

                                kstack.Push(
                                    buildRecordUpdate with
                                    {
                                        OriginalRecord = value,
                                        NextIndex = 0,
                                    });

                                currentExpr = buildRecordUpdate.Fields[0].Value;
                                currentEnv = buildRecordUpdate.Env;
                                currentValue = null;
                                break;
                            }

                            var fieldName =
                                buildRecordUpdate.Fields[buildRecordUpdate.NextIndex].FieldName;

                            var fieldNameValue =
                                buildRecordUpdate.Fields[buildRecordUpdate.NextIndex].FieldNameValue;

                            buildRecordUpdate.Accumulated[buildRecordUpdate.NextIndex] =
                                (fieldName, fieldNameValue, value);

                            var nextIndex = buildRecordUpdate.NextIndex + 1;

                            if (nextIndex < buildRecordUpdate.Fields.Count)
                            {
                                kstack.Push(buildRecordUpdate with { NextIndex = nextIndex });

                                currentExpr =
                                    buildRecordUpdate.Fields[nextIndex].Value;

                                currentEnv = buildRecordUpdate.Env;
                                currentValue = null;
                                break;
                            }

                            // All update values evaluated: build the new record by
                            // overlaying the updates onto the original record's fields.
                            // Elm record-update preserves the original field order (which
                            // for Elm records produced by this interpreter is alphabetical)
                            // and requires every updated field name to exist on the record.

                            if (buildRecordUpdate.OriginalRecord is not { } originalRecord)
                            {
                                return
                                    MakeRuntimeError(
                                        "Internal error: original record value was not set in BuildRecordUpdate continuation.",
                                        kstack);
                            }

                            var newListItems = new PineValueInProcess[originalRecord.GetLength()];

                            var fieldCount = (newListItems.Length - 1) / 2;

                            for (var i = 0; i < newListItems.Length; i++)
                            {
                                newListItems[i] = originalRecord.GetElementAt(i);
                            }

                            for (var i = 0; i < buildRecordUpdate.Accumulated.Length; i++)
                            {
                                var (updateFieldName, updateFieldNameValue, updateValue) =
                                    buildRecordUpdate.Accumulated[i];

                                int? fieldIndex = null;

                                for (var j = 0; j < fieldCount; j++)
                                {
                                    if (PineValueInProcess.AreEqual(
                                        originalRecord.GetElementAt(1 + 2 * j),
                                        updateFieldNameValue))
                                    {
                                        fieldIndex = j;
                                        break;
                                    }
                                }

                                if (fieldIndex is null)
                                {
                                    var renderedRecord =
                                        RenderArgumentForError(originalRecord).rendered;

                                    return
                                        MakeRuntimeError(
                                            ElmRuntimeErrorMessages.RecordUpdateFieldNotFound(updateFieldName) +
                                            "\nRecord value: "
                                            + renderedRecord,
                                            kstack);
                                }

                                newListItems[1 + 2 * fieldIndex.Value + 1] = updateValue;
                            }

                            currentValue = PineValueInProcess.CreateList(newListItems);
                            break;
                        }

                    case Kont.Kind.ListStep:
                        {
                            var listStep = top.AsListStep;

                            var listOutcome =
                                DriveListHigherOrder(
                                    listStep.State,
                                    hasCompletedResult: true,
                                    completedResult: value,
                                    kstack: kstack,
                                    invocationLogger: invocationLogger,
                                    applicationCache: applicationCache,
                                    expressionObserver: expressionObserver);

                            if (listOutcome.MoveTo(ref currentExpr, ref currentEnv, ref currentValue) is { } listErr)
                                return listErr;

                            break;
                        }

                    default:
                        throw new NotImplementedException(
                            "RunTrampoline does not handle continuation kind: " + top.Tag);
                }
            }
        }
    }

    /// <summary>
    /// Shape returned by <see cref="ApplyDirectOrFallback"/> / <see cref="ApplyResolvedCall"/>:
    /// either the call has already produced a fully-resolved value, or the trampoline should
    /// continue by evaluating an expression in an environment, or propagate an error.
    /// Call helpers push a <see cref="Kont.CallFrame"/> before returning a continuation.
    /// </summary>
    private readonly struct ApplyCallOutcome
    {
        private readonly Kind _kind;

        // All payloads are reference types; sharing this slot does not box the outcome.
        private readonly object _valueOrExpressionOrError;

        private readonly ApplicationContext _env;

        private enum Kind
        {
            None,
            ResolvedValue,
            ContinueEvaluating,
            Error
        }

        private ApplyCallOutcome(Kind kind, object valueOrExpressionOrError, ApplicationContext env = default)
        {
            _kind = kind;
            _valueOrExpressionOrError = valueOrExpressionOrError;
            _env = env;
        }

        public static ApplyCallOutcome ResolvedValue(PineValueInProcess value) =>
            new(Kind.ResolvedValue, value);

        public static ApplyCallOutcome ContinueEvaluating(PreparedExpression expression, ApplicationContext env) =>
            new(Kind.ContinueEvaluating, expression, env);

        public static implicit operator ApplyCallOutcome(ElmInterpretationError error) =>
            new(Kind.Error, error);

        public bool TryGetResolvedValue(
            [System.Diagnostics.CodeAnalysis.MaybeNullWhen(false)] out PineValueInProcess value)
        {
            if (_kind is Kind.ResolvedValue)
            {
                value = (PineValueInProcess)_valueOrExpressionOrError;
                return true;
            }

            value = null;
            return false;
        }

        public ElmInterpretationError? MoveTo(
            ref PreparedExpression? expression,
            ref ApplicationContext env,
            ref PineValueInProcess? value)
        {
            switch (_kind)
            {
                case Kind.ResolvedValue:
                    value = (PineValueInProcess)_valueOrExpressionOrError;
                    expression = null;
                    return null;

                case Kind.ContinueEvaluating:
                    expression = (PreparedExpression)_valueOrExpressionOrError;
                    env = _env;
                    value = null;
                    return null;

                case Kind.Error:
                    return (ElmInterpretationError)_valueOrExpressionOrError;

                default:
                    throw new NotImplementedException(
                        "ApplyCallOutcome.MoveTo does not handle outcome kind: " + _kind);
            }
        }
    }

    /// <summary>
    /// Default <see cref="IInvocationLogger"/> implementation. Threaded through
    /// <see cref="ApplyResolvedCall"/> and <see cref="ApplyDirectOrFallback"/> so all function-body entries can
    /// be counted against a single origin. Also accumulates the high-level evaluation work counters surfaced via
    /// <see cref="ElmSyntaxInterpreterEvalWorkCounters"/>, optionally forwarding each
    /// <see cref="ApplicationLogEntry"/> event to a caller-supplied delegate so callers
    /// can build a richer trace without re-implementing the counting logic.
    /// </summary>
    private sealed class InvocationCounter(Action<ApplicationLogEntry>? onApplication) : IInvocationLogger
    {
        /// <summary>
        /// Optional delegate invoked on every direct or function-value application. Receives
        /// the same <see cref="ApplicationLogEntry"/> that a <see cref="RecordingInvocationLogger"/>
        /// would append to its log. Counter updates happen first; this delegate is fired
        /// afterwards so an exception from it leaves the counters in a consistent state.
        /// </summary>
        private readonly Action<ApplicationLogEntry>? _onApplication = onApplication;

        public InvocationCounter()
            : this(onApplication: null)
        {
        }

        /// <summary>Iterations of the trampoline <c>while(true)</c> loop.</summary>
        public long _instructionLoopCount;

        /// <summary>
        /// Number of direct (name-based) function applications dispatched through
        /// <see cref="ApplyDirectOrFallback"/>.
        /// </summary>
        public long _directFunctionApplicationCount;

        /// <summary>
        /// Number of applications of an evaluated function value (closure) dispatched through
        /// <see cref="ApplyFunctionValue"/>.
        /// </summary>
        public long _functionValueApplicationCount;

        /// <summary>
        /// Number of applications resolved by <see cref="PineBuiltinResolver(Application)"/>
        /// (i.e. forwarded to <see cref="BuiltinFunction"/>).
        /// </summary>
        public long _pineBuiltinInvocationCount;

        /// <summary>
        /// Snapshots the accumulated counters as a public, immutable
        /// <see cref="ElmSyntaxInterpreterEvalWorkCounters"/> value.
        /// </summary>
        public ElmSyntaxInterpreterEvalWorkCounters ToReadOnly() =>
            new(
                InstructionLoopCount: _instructionLoopCount,
                DirectFunctionApplicationCount: _directFunctionApplicationCount,
                FunctionValueApplicationCount: _functionValueApplicationCount,
                PineBuiltinInvocationCount: _pineBuiltinInvocationCount);

        public bool NeedsApplicationLog => _onApplication is not null;

        public void OnInstructionLoop() => _instructionLoopCount++;

        public void OnDirectFunctionApplicationFast() => _directFunctionApplicationCount++;

        public void OnDirectFunctionApplication(Application application)
        {
            _directFunctionApplicationCount++;
            _onApplication?.Invoke(new ApplicationLogEntry.Direct(application));
        }

        public void OnFunctionValueApplication(
            PineValueInProcess functionValue,
            IReadOnlyList<PineValueInProcess> newArguments)
        {
            _functionValueApplicationCount++;
            _onApplication?.Invoke(new ApplicationLogEntry.FunctionValue(functionValue, newArguments));
        }

        public void OnPineBuiltinInvocationFast() => _pineBuiltinInvocationCount++;

        public void OnPineBuiltinInvocation(Application application) =>
            _pineBuiltinInvocationCount++;

        public int IncrementUserCallDepth() => 0;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        PreparedFunctionImplementation,
        ElmClosureInProcess>
        s_unappliedDeclaredClosures = [];

    private static ElmClosureInProcess GetOrCreateUnappliedDeclaredClosure(
        DeclQualifiedName functionName,
        DeclQualifiedName bodyTopLevel,
        PreparedFunctionImplementation functionImpl)
    {
        if (ReferenceEquals(functionName, bodyTopLevel) || functionName.Equals(bodyTopLevel))
        {
            if (s_unappliedDeclaredClosures.TryGetValue(functionImpl, out var cached) &&
                cached.CapturedTopLevel.Equals(bodyTopLevel))
            {
                return cached;
            }

            var created =
                new ElmClosureInProcess(
                    new ElmClosureInProcess.SourceRef.Declared(
                        Name: functionName,
                        Implementation: functionImpl),
                    parameterCount: functionImpl.Arguments.Count,
                    argumentsAlreadyCollected: [],
                    capturedBindings: LocalBindingEnvironment.Empty,
                    capturedTopLevel: bodyTopLevel);

            s_unappliedDeclaredClosures.AddOrUpdate(functionImpl, created);
            return created;
        }

        return
            new ElmClosureInProcess(
                new ElmClosureInProcess.SourceRef.Declared(
                    Name: functionName,
                    Implementation: functionImpl),
                parameterCount: functionImpl.Arguments.Count,
                argumentsAlreadyCollected: [],
                capturedBindings: LocalBindingEnvironment.Empty,
                capturedTopLevel: bodyTopLevel);
    }

    private static ApplyCallOutcome ApplyDirectOrFallback(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        ApplicationContext env,
        Func<Application, ApplicationResolution> resolveApplication,
        DefaultApplicationResolver? directResolver,
        InvocationCounter? fastCounter,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        NullaryValueCache? nullaryValues,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver)
    {
        if (directResolver is not null && fastCounter is not null)
        {
            fastCounter.OnDirectFunctionApplicationFast();

            if (directResolver.EnableDefaultBuiltins &&
                functionName.Namespaces.Count is 1 &&
                functionName.Namespaces[0] is "List" &&
                TryApplyHigherOrderListBuiltin(
                    functionName.DeclName,
                    arguments,
                    env,
                    kstack,
                    invocationLogger,
                    applicationCache: null,
                    expressionObserver,
                    out var higherOrderOutcome))
            {
                return higherOrderOutcome;
            }

            PineValueInProcess? resolvedValue;
            ApplicationResolution.ContinueWithFunction? continueWithFunction;

            try
            {
                directResolver.ResolveDirect(
                    functionName,
                    arguments,
                    env,
                    out resolvedValue,
                    out continueWithFunction);
            }
            catch (Exception ex)
            {
                return
                    MakeRuntimeError(
                        "Failed to resolve application of '"
                        + functionName.FullName
                        + "': " + ex.Message,
                        kstack);
            }

            if (resolvedValue is not null)
                return ApplyCallOutcome.ResolvedValue(resolvedValue);

            if (continueWithFunction is not null)
            {
                return
                    ApplyContinueWithFunction(
                        functionName,
                        arguments,
                        env,
                        continueWithFunction,
                        cacheEntry: null,
                        kstack,
                        invocationLogger,
                        nullaryValues,
                        applicationCache: null,
                        expressionObserver);
            }

            throw new NotImplementedException(
                "Direct resolution produced neither a value nor a function continuation.");
        }

        var application =
            new Application(
                FunctionName: functionName,
                Arguments: arguments,
                Context: env);

        invocationLogger.OnDirectFunctionApplication(application);

        return
            ApplyResolvedCall(
                application,
                resolveApplication,
                kstack,
                invocationLogger,
                nullaryValues,
                applicationCache,
                expressionObserver);
    }

    private static ApplyCallOutcome ApplyResolvedCall(
        Application application,
        Func<Application, ApplicationResolution> resolveApplication,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        NullaryValueCache? nullaryValues,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver)
    {
        ApplicationCacheExecution.Entry? cacheEntry = null;

        if (applicationCache is not null)
        {
            cacheEntry = applicationCache.FindNamed(application, out var cached);

            if (cached is not null)
                return ApplyCallOutcome.ResolvedValue(cached);
        }

        if (applicationCache is null &&
            application.FunctionName.Namespaces.Count is 1 &&
            application.FunctionName.Namespaces[0] is "List" &&
            resolveApplication.Target is DefaultApplicationResolver { EnableDefaultBuiltins: true } &&
            resolveApplication.GetInvocationList().Length is 1 &&
            TryApplyHigherOrderListBuiltin(
                application.FunctionName.DeclName,
                application.Arguments,
                application.Context,
                kstack,
                invocationLogger,
                applicationCache: null,
                expressionObserver,
                out var higherOrderOutcome))
        {
            return higherOrderOutcome;
        }

        ApplicationResolution resolution;

        try
        {
            resolution = resolveApplication(application);
        }
        catch (Exception ex)
        {
            return
                MakeRuntimeError(
                    "Failed to resolve application of '"
                    + application.FunctionName.FullName
                    + "': " + ex.Message,
                    kstack);
        }

        switch (resolution)
        {
            case ApplicationResolution.Resolved resolved:
                if (cacheEntry is not null)
                    applicationCache!.Complete([cacheEntry], resolved.Value);

                return ApplyCallOutcome.ResolvedValue(resolved.Value);

            case ApplicationResolution.ContinueWithFunction continueWithFunction:
                return
                    ApplyContinueWithFunction(
                        application.FunctionName,
                        application.Arguments,
                        application.Context,
                        continueWithFunction,
                        cacheEntry,
                        kstack,
                        invocationLogger,
                        nullaryValues,
                        applicationCache,
                        expressionObserver);

            default:
                throw new NotImplementedException(
                    "Unknown application resolution type: " + resolution.GetType().FullName);
        }
    }

    private static ApplyCallOutcome ApplyContinueWithFunction(
        DeclQualifiedName functionName,
        IReadOnlyList<PineValueInProcess> arguments,
        ApplicationContext env,
        ApplicationResolution.ContinueWithFunction continueWithFunction,
        ApplicationCacheExecution.Entry? cacheEntry,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        NullaryValueCache? nullaryValues,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver)
    {
        var functionImpl = continueWithFunction.Function;
        var expectedArity = functionImpl.Arguments.Count;
        var providedCount = arguments.Count;

        var memoize =
            expectedArity is 0 &&
            continueWithFunction.ResolvedName is not null && nullaryValues is not null;

        var memoEntry = memoize ? nullaryValues!.Find(continueWithFunction) : null;

        if (memoEntry?.Completed is { } cachedValue)
        {
            nullaryValues!.Replay(cachedValue);

            if (providedCount > 0)
                kstack.Push(new Kont.AfterCall(arguments, env));

            return ApplyCallOutcome.ResolvedValue(cachedValue.Value);
        }

        // The top-level scope to evaluate the body under. Prefer the resolved
        // declaration's own module-qualified name so that unqualified references inside
        // the body resolve against that module; fall back to the call-site name.
        var bodyTopLevel =
            continueWithFunction.ResolvedName ?? functionName;

        // Under-application: build a closure value capturing the arguments supplied
        // so far. Top-level user-defined functions don't lexically close over the
        // call site's local bindings — their bodies only reference module-scope
        // names, the parameter patterns, and let-bindings local to the body — so
        // the captured environment is empty.
        if (providedCount < expectedArity)
        {
            if (providedCount is 0)
            {
                return
                    ApplyCallOutcome.ResolvedValue(
                        GetOrCreateUnappliedDeclaredClosure(functionName, bodyTopLevel, functionImpl));
            }

            var sourceRef =
                new ElmClosureInProcess.SourceRef.Declared(
                    Name: functionName,
                    Implementation: functionImpl);

            return
                ApplyCallOutcome.ResolvedValue(
                    new ElmClosureInProcess(
                        sourceRef,
                        parameterCount: expectedArity,
                        argumentsAlreadyCollected: [.. arguments],
                        capturedBindings: LocalBindingEnvironment.Empty,
                        capturedTopLevel: bodyTopLevel));
        }

        // Over-application: split the argument list at the declared arity. The first
        // `expectedArity` arguments saturate this call; the remaining arguments are
        // pushed as an AfterCall continuation and applied to whatever value the body
        // returns (which must itself be a function).
        IReadOnlyList<PineValueInProcess> saturatingArgs;
        IReadOnlyList<PineValueInProcess>? extraArgs;

        if (providedCount > expectedArity)
        {
            var saturating = new PineValueInProcess[expectedArity];
            var extra = new PineValueInProcess[providedCount - expectedArity];

            for (var i = 0; i < expectedArity; i++)
                saturating[i] = arguments[i];

            for (var i = 0; i < extra.Length; i++)
                extra[i] = arguments[expectedArity + i];

            saturatingArgs = saturating;
            extraArgs = extra;
        }
        else
        {
            saturatingArgs = arguments;
            extraArgs = null;
        }

        if (applicationCache is not null && providedCount > expectedArity)
        {
            var functionValue =
                new ElmClosureInProcess(
                    new ElmClosureInProcess.SourceRef.Declared(functionName, functionImpl),
                    expectedArity,
                    [],
                    LocalBindingEnvironment.Empty,
                    bodyTopLevel);

            cacheEntry = applicationCache.Find(bodyTopLevel, functionValue, saturatingArgs, out var hit);

            if (hit is not null)
            {
                if (extraArgs is not null)
                    kstack.Push(new Kont.AfterCall(extraArgs, env));

                return ApplyCallOutcome.ResolvedValue(hit);
            }
        }

        LocalBindingEnvironment innerBindings;

        try
        {
            innerBindings =
                PreparedParameterBindingLayout.ForPatterns(functionImpl.Arguments)
                .BindArguments(LocalBindingEnvironment.Empty, saturatingArgs);
        }
        catch (Exception ex)
        {
            return MakeRuntimeError(ex.Message, kstack);
        }

        var innerContext =
            new ApplicationContext(
                currentTopLevel: bodyTopLevel,
                localBindings: innerBindings);

        ReplaceTailCallFrame(kstack);

        if (extraArgs is not null)
        {
            // Push the over-application continuation BEFORE the CallFrame so that
            // when the body finishes, the value bubbles past the CallFrame and into
            // AfterCall, which then re-enters ApplyFunctionValue with the remaining
            // arguments.
            kstack.Push(
                new Kont.AfterCall(
                    ExtraArgs: extraArgs,
                    Env: env));
        }

        // Cache the declaration's value before applying any extra arguments to it.
        // Pending entries remain evaluation-local so recursion still reaches the quotas.
        if (memoize && memoEntry is null)
            kstack.Push(new Kont.MemoizeResult(nullaryValues!.Begin(continueWithFunction)));

        PushApplicationCacheResult(kstack, cacheEntry);

        // Every call — including self-recursion — pushes a fresh CallFrame onto
        // the kont stack so runtime errors retain an Elm-level call stack.
        // ContinuationDepthLimit bounds this retained state.
        kstack.Push(
            new Kont.CallFrame(
                functionName,
                saturatingArgs));

        expressionObserver?.OnEnterFunction(functionImpl);

        return
            ApplyCallOutcome.ContinueEvaluating(
                expression: functionImpl.Expression,
                env: innerContext);
    }

    /// <summary>
    /// Applies <paramref name="functionValue"/> — required to be an
    /// <see cref="ElmClosureInProcess"/> closure — to <paramref name="newArguments"/>. Combines
    /// the closure's previously-collected arguments with the new ones and dispatches:
    /// <list type="bullet">
    /// <item><b>Under-application</b> (combined &lt; arity): produces a new closure carrying the
    /// extended argument list and the same captured environment.</item>
    /// <item><b>Saturation</b> (combined == arity): binds the parameter patterns, restores the
    /// captured environment plus the bound arguments, pushes a <see cref="Kont.CallFrame"/> for
    /// the call, and returns a continuation outcome for the body.</item>
    /// <item><b>Over-application</b> (combined &gt; arity): saturates with the first <c>arity</c>
    /// arguments and pushes a <see cref="Kont.AfterCall"/> with the remainder so that the body's
    /// returned value is in turn applied to those leftover arguments.</item>
    /// </list>
    /// <paramref name="functionRenderForError"/> supplies a name for the runtime error message
    /// raised when <paramref name="functionValue"/> is not callable; it is <c>null</c> for
    /// callable values that have no syntactic name (the result of a sub-expression).
    /// </summary>
    private static ApplyCallOutcome
        ApplyFunctionValue(
        PineValueInProcess functionValue,
        string? functionRenderForError,
        IReadOnlyList<PineValueInProcess> newArguments,
        ApplicationContext callerEnv,
        Stack<Kont> kstack,
        IInvocationLogger invocationLogger,
        ApplicationCacheExecution? applicationCache,
        IExpressionObserver? expressionObserver)
    {
        if (newArguments.Count is 0)
            return ApplyCallOutcome.ResolvedValue(functionValue);

        invocationLogger.OnFunctionValueApplication(functionValue, newArguments);

        if (functionValue is ElmRecordAccessChainInProcess recordAccessChain)
        {
            if (newArguments.Count is not 1)
            {
                return
                    MakeRuntimeError(
                        $"Cannot apply {RenderArgumentForError(recordAccessChain).rendered} to {newArguments.Count} argument(s) (expected 1)",
                        kstack);
            }

            var currentValue = newArguments[0];

            for (var i = 0; i < recordAccessChain.FieldNames.Length; i++)
            {
                try
                {
                    var fieldValue =
                        RecordAccess(
                            currentValue,
                            recordAccessChain.FieldNames[i].FieldName,
                            recordAccessChain.FieldNames[i].FieldNameValue);

                    currentValue = fieldValue;
                }
                catch (Exception ex)
                {
                    return MakeRuntimeError(ex.Message, kstack);
                }
            }

            return ApplyCallOutcome.ResolvedValue(currentValue);
        }

        if (functionValue is ElmChoiceTagConstructorInProcess choiceTagConstructor)
        {
            var remainingArgs = choiceTagConstructor.TotalArity - choiceTagConstructor.Arguments.Count;

            if (newArguments.Count > remainingArgs)
            {
                return
                    MakeRuntimeError(
                        $"Too many arguments provided to choice tag constructor {choiceTagConstructor.TagName}: " +
                        $"expected {remainingArgs} but got {newArguments.Count}",
                        kstack);
            }

            var combinedArgs = choiceTagConstructor.Arguments.AddRange(newArguments);

            remainingArgs = choiceTagConstructor.TotalArity - combinedArgs.Count;

            if (remainingArgs is 0)
            {
                var finalValue =
                    BuildTaggedValue(
                        GetEncodedChoiceTagInProcess(choiceTagConstructor.TagName),
                        combinedArgs);

                return ApplyCallOutcome.ResolvedValue(finalValue);
            }

            if (remainingArgs < 0)
            {
                return
                    MakeRuntimeError(
                        $"Too many arguments provided to choice tag constructor {choiceTagConstructor.TagName}: " +
                        $"expected {remainingArgs} but got {newArguments.Count}",
                        kstack);
            }

            return
                ApplyCallOutcome.ResolvedValue(
                    choiceTagConstructor.WithArgumentsApplied(newArguments));
        }

        if (functionValue is ElmRecordTypeConstructorInProcess recordTypeConstructor)
        {
            var remainingArgs = recordTypeConstructor.FieldNames.Length - recordTypeConstructor.Arguments.Count;

            if (newArguments.Count > remainingArgs)
            {
                return
                    MakeRuntimeError(
                        $"Too many arguments provided to record type constructor {recordTypeConstructor.TypeName}: " +
                        $"expected {remainingArgs} but got {newArguments.Count}",
                        kstack);
            }

            var combinedArgs = recordTypeConstructor.Arguments.AddRange(newArguments);

            remainingArgs = recordTypeConstructor.FieldNames.Length - combinedArgs.Count;

            if (remainingArgs is 0)
            {
                var fields =
                    recordTypeConstructor.FieldNames
                    .Select((name, i) => (name.FieldName, name.FieldNameValue, combinedArgs[i]))
                    .OrderBy(f => f.FieldName, StringComparer.Ordinal);

                var finalValue =
                    BuildRecordValue([.. fields]);

                return ApplyCallOutcome.ResolvedValue(finalValue);
            }

            if (remainingArgs < 0)
            {
                return
                    MakeRuntimeError(
                        $"Too many arguments provided to record type constructor {recordTypeConstructor.TypeName}: " +
                        $"expected {remainingArgs} but got {newArguments.Count}",
                        kstack);
            }

            return
                ApplyCallOutcome.ResolvedValue(
                    recordTypeConstructor.WithArgumentsApplied(newArguments));
        }

        if (functionValue is not ElmClosureInProcess closure)
        {
            if (newArguments.Count is 0)
            {
                // Nothing to apply — pass the value through. This case shouldn't be reachable
                // from the public eval paths but the explicit branch keeps the helper total.
                return ApplyCallOutcome.ResolvedValue(functionValue);
            }

            var rendered =
                RenderArgumentForError(functionValue).rendered;

            var nameSuffix =
                functionRenderForError is null
                ?
                ""
                :
                " bound to '" + functionRenderForError + "'";

            return
                MakeRuntimeError(
                    "Cannot apply " + newArguments.Count
                    + " argument" + (newArguments.Count is 1 ? "" : "s")
                    + " to non-function value" + nameSuffix + ": "
                    + rendered,
                    kstack);
        }

        if (newArguments.Count is 0)
        {
            // No extra arguments supplied: the closure as-is is the result.
            return ApplyCallOutcome.ResolvedValue(closure);
        }

        // Combine previously-collected and newly-supplied arguments.
        var alreadyCount = closure.ArgumentsAlreadyCollected.Count;
        var combinedCount = alreadyCount + newArguments.Count;
        var combined = new PineValueInProcess[combinedCount];

        for (var i = 0; i < alreadyCount; i++)
            combined[i] = closure.ArgumentsAlreadyCollected[i];

        for (var i = 0; i < newArguments.Count; i++)
            combined[alreadyCount + i] = newArguments[i];

        var arity = closure.ParameterCount;

        if (combinedCount < arity)
        {
            // Still under-applied: produce a new closure.
            return
                ApplyCallOutcome.ResolvedValue(
                    closure.With(combined));
        }

        // Either saturated or over-applied: split.
        PineValueInProcess[] saturatingArgs;
        PineValueInProcess[]? extraArgs;

        if (combinedCount > arity)
        {
            saturatingArgs = new PineValueInProcess[arity];
            extraArgs = new PineValueInProcess[combinedCount - arity];

            for (var i = 0; i < arity; i++)
                saturatingArgs[i] = combined[i];

            for (var i = 0; i < extraArgs.Length; i++)
                extraArgs[i] = combined[arity + i];
        }
        else
        {
            saturatingArgs = combined;
            extraArgs = null;
        }

        IReadOnlyList<Pattern> parameterPatterns;
        PreparedExpression bodyExpression;
        DeclQualifiedName callFrameName;

        switch (closure.Source)
        {
            case ElmClosureInProcess.SourceRef.Declared declared:
                parameterPatterns = declared.Implementation.Arguments;
                bodyExpression = declared.Implementation.Expression;
                callFrameName = declared.Name;
                expressionObserver?.OnEnterFunction(declared.Implementation);
                break;

            case ElmClosureInProcess.SourceRef.Lambda lambdaSource:
                parameterPatterns = lambdaSource.LambdaExpression.Arguments;
                bodyExpression = lambdaSource.LambdaExpression.Expression;
                callFrameName = DiagnosticNames(closure.CapturedTopLevel).LambdaName;
                break;

            default:
                throw new NotImplementedException(
                    "Unknown ElmClosureInProcess.SourceRef shape: " + closure.Source.GetType().FullName);
        }

        ApplicationCacheExecution.Entry? cacheEntry = null;

        if (applicationCache is not null)
        {
            cacheEntry = applicationCache.Find(callFrameName, closure, saturatingArgs, out var hit);

            if (hit is not null)
            {
                if (extraArgs is not null)
                    kstack.Push(new Kont.AfterCall(extraArgs, callerEnv));

                return ApplyCallOutcome.ResolvedValue(hit);
            }
        }

        LocalBindingEnvironment bodyBindings;

        try
        {
            bodyBindings =
                PreparedParameterBindingLayout.ForPatterns(parameterPatterns)
                .BindArguments(closure.CapturedBindings, saturatingArgs);
        }
        catch (Exception ex)
        {
            return MakeRuntimeError(ex.Message, kstack);
        }

        var innerContext =
            new ApplicationContext(
                currentTopLevel: closure.CapturedTopLevel,
                localBindings: bodyBindings);

        ReplaceTailCallFrame(kstack);

        if (extraArgs is not null)
        {
            kstack.Push(
                new Kont.AfterCall(
                    ExtraArgs: extraArgs,
                    Env: callerEnv));
        }

        PushApplicationCacheResult(kstack, cacheEntry);

        kstack.Push(
            new Kont.CallFrame(
                callFrameName,
                saturatingArgs));

        return
            ApplyCallOutcome.ContinueEvaluating(
                expression: bodyExpression,
                env: innerContext);
    }

    /// <summary>
    /// Removes the current Elm call frame when no continuation remains above it. In that state,
    /// the pending application is in tail position: its result will be returned directly to the
    /// current function's caller, so retaining the current frame would only consume memory.
    /// </summary>
    private static void ReplaceTailCallFrame(Stack<Kont> kstack)
    {
        if (kstack.TryPeek(out var top) && top.Tag is Kont.Kind.CallFrame)
            kstack.Pop();
    }

    /// <summary>
    /// Advances the <c>let</c>-declaration processing state: if there is another declaration at
    /// <paramref name="nextIndex"/>, pushes the appropriate <see cref="Kont.LetBindFunction"/> /
    /// <see cref="Kont.LetBindDestructure"/> and returns an (expression, env) pair for its
    /// right-hand side. Otherwise returns the pair for the body, evaluated under the extended
    /// environment.
    /// </summary>
    /// <remarks>
    /// <paramref name="decls"/> is the topologically-sorted list of <b>non-function</b> let
    /// bindings (zero-arg <c>LetFunction</c> + <c>LetDestructuring</c>) produced by
    /// <see cref="PrepareLetGroupAndSortNonFunctionDecls"/>. Parameterised
    /// <c>LetFunction</c> bindings have already been materialised as closures in
    /// <paramref name="extended"/> by that helper and are not present in <paramref name="decls"/>.
    /// </remarks>
    private static ApplyCallOutcome BeginNextLetDecl(
        IReadOnlyList<PreparedLetDeclaration> decls,
        int nextIndex,
        Dictionary<string, PineValueInProcess> extended,
        PreparedExpression body,
        ApplicationContext outerEnv,
        Stack<Kont> kstack)
    {
        while (nextIndex < decls.Count)
        {
            var declNode = decls[nextIndex];

            switch (declNode)
            {
                case PreparedLetDeclaration.LetFunction letFunction:
                    {
                        var functionImpl = letFunction.Function.Declaration;

                        // Parameterised LetFunction bindings should have been pre-built as
                        // closures in `extended` by PrepareLetGroupAndSortNonFunctionDecls.
                        // Reaching this branch with a non-empty argument list indicates a
                        // bug in the let-group setup.
                        if (functionImpl.Arguments.Count is not 0)
                        {
                            return
                                MakeRuntimeError(
                                    "Internal interpreter error: parameterised LetFunction reached "
                                    + "non-function evaluation path.",
                                    kstack);
                        }

                        kstack.Push(
                            new Kont.LetBindFunction(
                                BindingName: functionImpl.Name,
                                Remaining: decls,
                                NextIndex: nextIndex,
                                Extended: extended,
                                Body: body,
                                Outer: outerEnv));

                        return ApplyCallOutcome.ContinueEvaluating(functionImpl.Expression, outerEnv);
                    }

                case PreparedLetDeclaration.LetDestructuring letDestructuring:
                    {
                        kstack.Push(
                            new Kont.LetBindDestructure(
                                Pattern: letDestructuring.Pattern,
                                Remaining: decls,
                                NextIndex: nextIndex,
                                Extended: extended,
                                Body: body,
                                Outer: outerEnv));

                        return ApplyCallOutcome.ContinueEvaluating(letDestructuring.Expression, outerEnv);
                    }

                default:
                    throw new NotImplementedException(
                        "Let declaration type not implemented: " + declNode.GetType().FullName);
            }
        }

        // All declarations processed: evaluate the body under the extended environment.
        return ApplyCallOutcome.ContinueEvaluating(body, outerEnv);
    }

    /// <summary>
    /// Prepares a <c>let</c> binding group for evaluation under Elm's letrec semantics:
    /// <list type="number">
    ///   <item>
    ///   For every parameterised <see cref="Concrete.Expression.LetDeclaration.LetFunction"/>,
    ///   immediately materialises an <see cref="ElmClosureInProcess"/> closure into
    ///   <paramref name="extended"/>. The closure captures the same mutable
    ///   <paramref name="extended"/> dictionary used by the rest of the let group; closures
    ///   that are invoked after evaluation of the let group has completed therefore see all
    ///   sibling bindings, supporting full mutual recursion between let-bound functions and
    ///   forward references from any sibling into a function binding.
    ///   </item>
    ///   <item>
    ///   Computes the dependency graph among the remaining non-function bindings (zero-arg
    ///   <see cref="Concrete.Expression.LetDeclaration.LetFunction"/> and every
    ///   <see cref="Concrete.Expression.LetDeclaration.LetDestructuring"/>) and returns
    ///   them in topological order. A cycle in those non-function dependencies surfaces as
    ///   a runtime error (<c>"Cyclic let binding"</c>) — this matches Elm's behaviour where
    ///   only function bindings can participate in mutual recursion.
    ///   </item>
    /// </list>
    /// </summary>
    private static Result<ElmInterpretationError, IReadOnlyList<PreparedLetDeclaration>>
        PrepareLetGroupAndSortNonFunctionDecls(
        PreparedExpression.LetExpression letExpression,
        LocalBindingEnvironment letBindings,
        Dictionary<string, PineValueInProcess> extended,
        DeclQualifiedName outerTopLevel,
        Stack<Kont> kstack)
    {
        // The classification of declarations (parameterised functions vs. non-function
        // bindings) and the topological ordering of the non-function bindings are a pure
        // function of the immutable let AST, so compute them once per let node and reuse
        // the result on every subsequent evaluation (let groups are re-entered every time
        // the enclosing function is called). This avoids rebuilding hash sets, walking the
        // right-hand sides to collect free names, and re-running the topological sort on
        // each evaluation.
        var plan =
            s_letGroupPlanCache.GetValue(
                letExpression,
                static le => ComputeLetGroupPlan(le.Declarations));

        if (plan.CycleErrorMessage is { } cycleErrorMessage)
        {
            return MakeRuntimeError(cycleErrorMessage, kstack);
        }

        // Pre-build closures for every parameterised LetFunction. These do not participate
        // in the dependency ordering; their bodies are not evaluated here.
        foreach (var letFunction in plan.ParameterisedFunctions)
        {
            var functionImpl = letFunction.Function.Declaration;

            var bindingName = functionImpl.Name;

            // Synthesise a DeclQualifiedName for the closure so over-application,
            // stack traces and quota-exhaustion diagnostics surface a useful
            // identifier. The name is namespaced under the surrounding top-level
            // declaration so two let-bound functions of the same simple name from
            // different surrounding functions don't accidentally compare equal.
            var qualifiedName =
                DiagnosticNames(outerTopLevel).LetName(functionImpl);

            extended[bindingName] =
                new ElmClosureInProcess(
                    source:
                    new ElmClosureInProcess.SourceRef.Declared(
                        Name: qualifiedName,
                        Implementation: functionImpl),
                    parameterCount: functionImpl.Arguments.Count,
                    argumentsAlreadyCollected: [],
                    // Capture the live let environment (not a snapshot): future additions to
                    // the mutable let layer as the group is populated will be visible to the
                    // closure when it is later invoked.
                    capturedBindings: letBindings,
                    capturedTopLevel: outerTopLevel);
        }

        return
            Result<ElmInterpretationError, IReadOnlyList<PreparedLetDeclaration>>
            .ok(plan.SortedNonFunctionDecls);
    }

    /// <summary>
    /// Cache of the static (AST-only) analysis produced by <see cref="ComputeLetGroupPlan"/>,
    /// keyed by the <see cref="PreparedExpression.LetExpression"/> node's reference
    /// identity. The plan is independent of the runtime environment, so it is safe to reuse
    /// across every evaluation of the same let node.
    /// </summary>
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        PreparedExpression.LetExpression, LetGroupPlan>
        s_letGroupPlanCache = [];

    /// <summary>
    /// Result of the static analysis of a <c>let</c> binding group. All fields are derived
    /// purely from the immutable let AST and are therefore reusable across evaluations.
    /// </summary>
    /// <param name="ParameterisedFunctions">
    /// The parameterised <see cref="PreparedLetDeclaration.LetFunction"/> bindings, in
    /// source order, for which a closure must be materialised at evaluation time.
    /// </param>
    /// <param name="SortedNonFunctionDecls">
    /// The non-function bindings (zero-arg <c>LetFunction</c> and <c>LetDestructuring</c>) in
    /// dependency (topological) order. Empty when <paramref name="CycleErrorMessage"/> is set.
    /// </param>
    /// <param name="CycleErrorMessage">
    /// Non-null when the non-function bindings contain a dependency cycle; carries the
    /// (static) diagnostic message to surface as a runtime error.
    /// </param>
    private sealed record LetGroupPlan(
        IReadOnlyList<PreparedLetDeclaration.LetFunction> ParameterisedFunctions,
        IReadOnlyList<PreparedLetDeclaration> SortedNonFunctionDecls,
        string? CycleErrorMessage);

    /// <summary>
    /// Computes the reusable <see cref="LetGroupPlan"/> for a <c>let</c> binding group:
    /// <list type="number">
    ///   <item>
    ///   Identifies the parameterised <see cref="Concrete.Expression.LetDeclaration.LetFunction"/>
    ///   bindings, which are materialised as closures at evaluation time (supporting full
    ///   mutual recursion and forward references between let-bound functions and siblings).
    ///   </item>
    ///   <item>
    ///   Computes the dependency graph among the remaining non-function bindings (zero-arg
    ///   <see cref="Concrete.Expression.LetDeclaration.LetFunction"/> and every
    ///   <see cref="Concrete.Expression.LetDeclaration.LetDestructuring"/>) and returns
    ///   them in topological order. A cycle among those non-function dependencies is reported
    ///   via <see cref="LetGroupPlan.CycleErrorMessage"/> — matching Elm's behaviour where only
    ///   function bindings can participate in mutual recursion.
    ///   </item>
    /// </list>
    /// </summary>
    private static LetGroupPlan ComputeLetGroupPlan(
        IReadOnlyList<PreparedLetDeclaration> decls)
    {
        // Collect, per declaration, the set of names it introduces.
        var introducedByDecl = new HashSet<string>[decls.Count];

        for (var i = 0; i < decls.Count; i++)
        {
            var introduced = new HashSet<string>();

            switch (decls[i])
            {
                case PreparedLetDeclaration.LetFunction letFunction:
                    introduced.Add(letFunction.Function.Declaration.Name);
                    break;

                case PreparedLetDeclaration.LetDestructuring letDestructuring:
                    CollectPatternNames(letDestructuring.Pattern, introduced);
                    break;
            }

            introducedByDecl[i] = introduced;
        }

        // Separate the parameterised LetFunction bindings (materialised as closures at
        // evaluation time) from the non-function bindings (which need dependency ordering).
        var parameterisedFunctions =
            new List<PreparedLetDeclaration.LetFunction>();

        var nonFunctionDecls =
            new List<PreparedLetDeclaration>(decls.Count);

        var nonFunctionIntroduced = new List<HashSet<string>>(decls.Count);

        for (var i = 0; i < decls.Count; i++)
        {
            if (decls[i] is PreparedLetDeclaration.LetFunction letFunction
                && letFunction.Function.Declaration.Arguments.Count is not 0)
            {
                parameterisedFunctions.Add(letFunction);
                continue;
            }

            nonFunctionDecls.Add(decls[i]);
            nonFunctionIntroduced.Add(introducedByDecl[i]);
        }

        if (nonFunctionDecls.Count is 0)
        {
            return
                new LetGroupPlan(
                    ParameterisedFunctions: parameterisedFunctions,
                    SortedNonFunctionDecls: nonFunctionDecls,
                    CycleErrorMessage: null);
        }

        // Build the dependency graph among non-function bindings: index i depends on
        // index j when binding i's RHS contains a free reference to a name introduced
        // by binding j. References to names not introduced within this group (function
        // closures and outer bindings) are not dependencies — those are resolvable
        // immediately at evaluation time.
        var nonFunctionNameToIndex = new Dictionary<string, int>();

        for (var i = 0; i < nonFunctionDecls.Count; i++)
        {
            foreach (var name in nonFunctionIntroduced[i])
            {
                nonFunctionNameToIndex[name] = i;
            }
        }

        var dependencies = new HashSet<int>[nonFunctionDecls.Count];

        for (var i = 0; i < nonFunctionDecls.Count; i++)
        {
            var freeNames = new HashSet<string>();

            var rhs =
                nonFunctionDecls[i] switch
                {
                    PreparedLetDeclaration.LetFunction lf =>
                    lf.Function.Declaration.Expression,

                    PreparedLetDeclaration.LetDestructuring ld =>
                    ld.Expression,

                    _ =>
                    throw new InvalidOperationException(
                        "Unexpected let declaration shape in non-function decl list: "
                        + nonFunctionDecls[i].GetType().FullName),
                };

            CollectFreeNames(rhs, shadowed: [], free: freeNames);

            var deps = new HashSet<int>();

            foreach (var name in freeNames)
            {
                if (nonFunctionNameToIndex.TryGetValue(name, out var depIndex)
                    && depIndex != i)
                {
                    deps.Add(depIndex);
                }
            }

            dependencies[i] = deps;
        }

        // Topological sort via DFS, with cycle detection. Tracks visit state per node.
        const byte StateUnvisited = 0;
        const byte StateInProgress = 1;
        const byte StateDone = 2;

        var state = new byte[nonFunctionDecls.Count];

        var sorted =
            new List<PreparedLetDeclaration>(nonFunctionDecls.Count);

        // Iterative DFS to avoid blowing the .NET call stack for large let groups.
        var dfsStack = new Stack<(int node, IEnumerator<int> deps)>();

        for (var start = 0; start < nonFunctionDecls.Count; start++)
        {
            if (state[start] is not StateUnvisited)
                continue;

            state[start] = StateInProgress;
            dfsStack.Push((start, dependencies[start].GetEnumerator()));

            try
            {
                while (dfsStack.Count > 0)
                {
                    var (node, depsEnum) = dfsStack.Peek();

                    if (depsEnum.MoveNext())
                    {
                        var dep = depsEnum.Current;

                        if (state[dep] is StateInProgress)
                        {
                            // Reconstruct the cycle path by walking back through the DFS
                            // stack from the current node down to the back-edge target,
                            // then closing the loop. This surfaces the full cycle for
                            // diagnostics rather than only the two adjacent nodes.
                            var stackFrames = dfsStack.ToArray(); // top-most first
                            var pathNames = new List<string>();
                            var includeFromHere = false;

                            for (var i = 0; i < stackFrames.Length; i++)
                            {
                                var frameNode = stackFrames[i].node;

                                if (frameNode == dep)
                                    includeFromHere = true;

                                if (includeFromHere)
                                {
                                    pathNames.Add(
                                        string.Join("/", nonFunctionIntroduced[frameNode]));
                                }
                            }

                            // Reverse so the path reads "dep -> ... -> node -> dep".
                            pathNames.Reverse();
                            pathNames.Add(string.Join("/", nonFunctionIntroduced[dep]));

                            // Dispose any enumerators still on the stack before returning.
                            while (dfsStack.Count > 0)
                            {
                                dfsStack.Pop().deps.Dispose();
                            }

                            return
                                new LetGroupPlan(
                                    ParameterisedFunctions: parameterisedFunctions,
                                    SortedNonFunctionDecls: [],
                                    CycleErrorMessage:
                                    "Cyclic let binding detected among non-function bindings: "
                                    + string.Join(" -> ", pathNames));
                        }

                        if (state[dep] is StateUnvisited)
                        {
                            state[dep] = StateInProgress;
                            dfsStack.Push((dep, dependencies[dep].GetEnumerator()));
                        }
                    }
                    else
                    {
                        state[node] = StateDone;
                        sorted.Add(nonFunctionDecls[node]);
                        dfsStack.Pop();
                        depsEnum.Dispose();
                    }
                }
            }
            catch
            {
                // Dispose any enumerators still on the stack to avoid leaking IDisposable
                // references on the abnormal-exit path.
                while (dfsStack.Count > 0)
                {
                    dfsStack.Pop().deps.Dispose();
                }

                throw;
            }
        }

        return
            new LetGroupPlan(
                ParameterisedFunctions: parameterisedFunctions,
                SortedNonFunctionDecls: sorted,
                CycleErrorMessage: null);
    }

    /// <summary>
    /// Collects the names introduced by an Elm pattern into <paramref name="sink"/>.
    /// </summary>
    private static void CollectPatternNames(
        Pattern pattern,
        HashSet<string> sink)
    {
        switch (pattern)
        {
            case Pattern.VarPattern varPattern:
                sink.Add(varPattern.Name);
                break;

            case Pattern.AllPattern:
            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
                break;

            case Pattern.AsPattern asPattern:
                CollectPatternNames(asPattern.Pattern, sink);
                sink.Add(asPattern.Name);
                break;

            case Pattern.TuplePattern tuplePattern:
                foreach (var element in tuplePattern.Elements)
                    CollectPatternNames(element, sink);

                break;

            case Pattern.RecordPattern recordPattern:
                foreach (var field in recordPattern.Fields)
                    sink.Add(field.FieldName);

                break;

            case Pattern.UnConsPattern unCons:
                CollectPatternNames(unCons.Head, sink);
                CollectPatternNames(unCons.Tail, sink);
                break;

            case Pattern.ListPattern listPattern:
                foreach (var element in listPattern.Elements)
                    CollectPatternNames(element, sink);

                break;

            case Pattern.NamedPattern namedPattern:
                foreach (var argument in namedPattern.Arguments)
                    CollectPatternNames(argument, sink);

                break;

            default:
                throw new NotImplementedException(
                    "Pattern type not implemented in CollectPatternNames: "
                    + pattern.GetType().FullName);
        }
    }

    /// <summary>
    /// Collects bare-name references (i.e. <see cref="Concrete.Expression.Identifier"/>
    /// nodes with empty module name) appearing free in <paramref name="expression"/> into
    /// <paramref name="free"/>. Names introduced by lambdas, case alternatives, nested let
    /// blocks, or function-parameter patterns shadow outer references and are tracked through
    /// <paramref name="shadowed"/>.
    /// </summary>
    /// <remarks>
    /// Used by <see cref="PrepareLetGroupAndSortNonFunctionDecls"/> to compute the
    /// dependency graph among non-function let bindings. The intent is conservative
    /// over-approximation: it is fine to report a name that is not actually used at
    /// runtime as a dependency, because that just constrains the topological order
    /// — but it must never miss a name that <em>is</em> referenced.
    /// </remarks>
    private static void CollectFreeNames(
        PreparedExpression expression,
        HashSet<string> shadowed,
        HashSet<string> free)
    {
        switch (expression)
        {
            case PreparedExpression.ValueLiteral:
            case PreparedExpression.PrefixOperator:
            case PreparedExpression.RecordAccessFunction:
            case PreparedExpression.GLSLExpression:
                break;

            case PreparedExpression.Negation negation:
                CollectFreeNames(negation.Expression, shadowed, free);
                break;

            case PreparedExpression.ListExpr listExpr:
                foreach (var element in listExpr.Elements)
                    CollectFreeNames(element, shadowed, free);

                break;

            case PreparedExpression.TupledExpression tupledExpression:
                foreach (var element in tupledExpression.Elements)
                    CollectFreeNames(element, shadowed, free);

                break;

            case PreparedExpression.IfBlock ifBlock:
                CollectFreeNames(ifBlock.Condition, shadowed, free);
                CollectFreeNames(ifBlock.ThenBlock, shadowed, free);
                CollectFreeNames(ifBlock.ElseBlock, shadowed, free);
                break;

            case PreparedExpression.RecordExpr recordExpr:
                foreach (var field in recordExpr.Fields)
                    CollectFreeNames(field.Value, shadowed, free);

                break;

            case PreparedExpression.Identifier functionOrValue:
                if (functionOrValue.QualifiedName.Namespaces.Count is 0
                    && !shadowed.Contains(functionOrValue.QualifiedName.DeclName))
                {
                    free.Add(functionOrValue.QualifiedName.DeclName);
                }

                break;

            case PreparedExpression.Application application:
                CollectFreeNames(application.Function, shadowed, free);

                foreach (var argument in application.Arguments)
                    CollectFreeNames(argument, shadowed, free);

                break;

            case PreparedExpression.OperatorApplication operatorApplication:

                // The operator itself resolves through the infix-operator map to a
                // top-level declaration, never to a let-group binding, so it is not
                // a candidate for the local-shadowing analysis.
                CollectFreeNames(operatorApplication.Left, shadowed, free);
                CollectFreeNames(operatorApplication.Right, shadowed, free);
                break;

            case PreparedExpression.LambdaExpression lambdaExpression:
                {
                    var inner = new HashSet<string>(shadowed);

                    foreach (var arg in lambdaExpression.Arguments)
                        CollectPatternNames(arg, inner);

                    CollectFreeNames(lambdaExpression.Expression, inner, free);
                    break;
                }

            case PreparedExpression.CaseExpression caseExpression:
                {
                    CollectFreeNames(caseExpression.Expression, shadowed, free);

                    foreach (var step in caseExpression.Dispatch.Steps)
                    {
                        switch (step)
                        {
                            case PreparedCaseDispatchSegment.ConstantValuePatterns constantCases:
                                foreach (var constantCase in constantCases.Cases)
                                    CollectFreeNames(constantCase.Expression, shadowed, free);

                                break;

                            case PreparedCaseDispatchSegment.DiscardCase discardCase:
                                CollectFreeNames(discardCase.Expression, shadowed, free);
                                break;

                            case PreparedCaseDispatchSegment.PatternCase patternCase:
                                {
                                    var inner = new HashSet<string>(shadowed);
                                    CollectPatternNames(patternCase.Pattern, inner);
                                    CollectFreeNames(patternCase.Expression, inner, free);
                                    break;
                                }

                            default:
                                throw new NotImplementedException(
                                    "CollectFreeNames does not handle case dispatch step variant: " +
                                    step.GetType().Name);
                        }
                    }

                    break;
                }

            case PreparedExpression.LetExpression letExpression:
                {
                    // Names introduced by the nested let block shadow the outer scope
                    // for the purposes of free-name analysis (whether they are
                    // function bindings or value bindings).
                    var inner = new HashSet<string>(shadowed);

                    foreach (var declNode in letExpression.Declarations)
                    {
                        switch (declNode)
                        {
                            case PreparedLetDeclaration.LetFunction nestedLet:
                                inner.Add(nestedLet.Function.Declaration.Name);
                                break;

                            case PreparedLetDeclaration.LetDestructuring nestedDestr:
                                CollectPatternNames(nestedDestr.Pattern, inner);
                                break;
                        }
                    }

                    foreach (var declNode in letExpression.Declarations)
                    {
                        switch (declNode)
                        {
                            case PreparedLetDeclaration.LetFunction nestedLet:
                                {
                                    // The function's own arguments shadow further inside its body.
                                    var bodyShadowed = new HashSet<string>(inner);

                                    foreach (var arg in nestedLet.Function.Declaration.Arguments)
                                        CollectPatternNames(arg, bodyShadowed);

                                    CollectFreeNames(
                                        nestedLet.Function.Declaration.Expression,
                                        bodyShadowed,
                                        free);

                                    break;
                                }

                            case PreparedLetDeclaration.LetDestructuring nestedDestr:
                                CollectFreeNames(nestedDestr.Expression, inner, free);
                                break;
                        }
                    }

                    CollectFreeNames(letExpression.Expression, inner, free);
                    break;
                }

            case PreparedExpression.RecordAccess recordAccess:
                CollectFreeNames(recordAccess.Record, shadowed, free);
                break;

            case PreparedExpression.RecordUpdateExpression recordUpdate:
                if (!shadowed.Contains(recordUpdate.RecordName))
                    free.Add(recordUpdate.RecordName);

                foreach (var field in recordUpdate.Fields)
                    CollectFreeNames(field.Value, shadowed, free);

                break;

            default:

                // Unknown expression shape: be conservative and don't crash. Any names
                // missed here may cause spurious "Cyclic let binding" or unresolved
                // references — both of which are loud failure modes preferable to
                // silent miscompilation, and would be straightforward to fix by
                // extending this switch.
                throw new NotImplementedException(
                    "Expression type not implemented in CollectFreeNames: "
                    + expression.GetType().FullName);
        }
    }

    /// <summary>
    /// Collects the currently-active Elm call frames from the kont stack, innermost first.
    /// Used when raising <see cref="ElmInterpretationException"/> /
    /// <see cref="ElmInterpretationError"/>.
    /// </summary>
    private static IReadOnlyList<ElmCallStackFrame> SnapshotCallStack(Stack<Kont> kstack)
    {
        const int maxFrames = 100;

        var trace = new List<ElmCallStackFrame>();

        foreach (var frame in kstack)
        {
            if (frame.Tag is Kont.Kind.CallFrame)
            {
                var callFrame = frame.AsCallFrame;
                trace.Add(new ElmCallStackFrame(callFrame.FunctionName, callFrame.Arguments));

                if (trace.Count >= maxFrames)
                    break;
            }
        }

        return trace;
    }

    /// <summary>
    /// Constructs an <see cref="ElmInterpretationError"/> with the Elm call stack captured from the current
    /// state of <paramref name="kstack"/>. The trampoline uses this to unwind through arbitrary
    /// C# frames (including user resolver callbacks); the exception is caught at the public
    /// boundary and surfaced as <see cref="Result{ErrT, OkT}.Err"/>.
    /// </summary>
    private static ElmInterpretationError MakeRuntimeError(
        string message,
        Stack<Kont> kstack)
    {
        return new ElmInterpretationError(message, SnapshotCallStack(kstack));
    }

    private static ElmInterpretationError MakeQuotaExhaustedError(
        EvaluationQuotaKind quotaKind,
        long limit,
        long observed,
        Stack<Kont> kstack)
    {
        var quotaDescription =
            quotaKind switch
            {
                EvaluationQuotaKind.InstructionCount =>
                "Instruction count",

                EvaluationQuotaKind.ContinuationDepth =>
                "Continuation depth",

                _ =>
                throw new NotImplementedException(
                    nameof(MakeQuotaExhaustedError) +
                    " does not handle evaluation quota kind: " +
                    quotaKind),
            };

        return
            new ElmInterpretationError(
                quotaDescription + " limit exceeded: " +
                CommandLineInterface.FormatIntegerForDisplay(limit),
                SnapshotCallStack(kstack))
            {
                QuotaExceeded =
                new EvaluationQuotaExceeded(
                    quotaKind,
                    limit,
                    observed)
            };
    }


    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, PineValue> s_encodedChoiceTags =
        new(StringComparer.Ordinal);

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, PineValueInProcess>
        s_encodedChoiceTagsInProcess =
        new(StringComparer.Ordinal);

    private static PineValue GetEncodedChoiceTag(string tagName) =>
        s_encodedChoiceTags.GetOrAdd(tagName, static name => StringEncoding.ValueFromString(name));

    private static PineValueInProcess GetEncodedChoiceTagInProcess(string tagName) =>
        s_encodedChoiceTagsInProcess.GetOrAdd(
            tagName,
            static name => PineValueInProcess.Create(GetEncodedChoiceTag(name)));

    /// <summary>
    /// Attempts to match <paramref name="value"/> against <paramref name="pattern"/>. On a
    /// successful match, any variable bindings introduced by the pattern (including those of
    /// nested patterns and <see cref="Concrete.Pattern.AsPattern"/> aliases) are written into
    /// <paramref name="bindings"/> and the method returns <c>true</c>. On a non-match — including
    /// shape, length, tag-name or literal-equality mismatches — returns <c>false</c> so the
    /// caller can try the next case arm.
    /// <para />
    /// Used by the <c>case … of</c> trampoline continuation to test arms in source order.
    /// Mirrors the runtime semantics of patterns lowered to Pine: each arm reduces to a
    /// boolean condition that is checked at runtime, with no static type guarantees about the
    /// scrutinee's shape.
    /// </summary>
    private static bool TryMatchPattern<TBindings>(
        Pattern pattern,
        PineValueInProcess value,
        ref TBindings bindings)
        where TBindings : struct, IPatternBindingSink
    {
        switch (pattern)
        {
            case Pattern.AllPattern:
                return true;

            case Pattern.VarPattern varPattern:
                bindings.Bind(varPattern.Name, value);
                return true;

            case Pattern.UnitPattern:

                // The unit value is represented as an empty Elm list.
                return PineValueInProcess.AreEqual(value, PineValueInProcess.EmptyList);

            case Pattern.AsPattern asPattern:
                {
                    if (!TryMatchPattern(asPattern.Pattern, value, ref bindings))
                        return false;

                    bindings.Bind(asPattern.Name, value);
                    return true;
                }

            case Pattern.CharPattern charPattern:
                return PineValueInProcess.AreEqual(value, charPattern.ValueAsPineValue);

            case Pattern.StringPattern stringPattern:
                return PineValueInProcess.AreEqual(value, stringPattern.ValueAsPineValue);

            case Pattern.IntPattern intPattern:
                return PineValueInProcess.AreEqual(value, intPattern.ValueAsPineValue);

            case Pattern.FloatPattern floatPattern:
                return
                    PineValueInProcess.AreEqual(
                        value,
                        ElmValueEncoding.ElmValueAsPineValue(
                            ElmValue.ElmFloat.Normalized(floatPattern.Numerator, floatPattern.Denominator)));

            case Pattern.TuplePattern tuplePattern:
                {
                    if (!value.IsList())
                        return false;

                    var elementPatterns = tuplePattern.Elements;

                    for (var i = 0; i < elementPatterns.Count; i++)
                    {
                        if (!TryMatchPattern(elementPatterns[i], value.GetElementAt(i), ref bindings))
                            return false;
                    }

                    return true;
                }

            case Pattern.RecordPattern recordPattern:
                {
                    var firstItem = value.GetElementAt(0);

                    if (!PineValueInProcess.AreEqual(firstItem, s_elmRecordTypeTagNameAsValueInProcess))
                        return false;

                    var fields = recordPattern.Fields;

                    for (var i = 0; i < fields.Length; i++)
                    {
                        var field = fields[i];
                        var fieldValue = RecordAccess(value, field.FieldName, field.FieldNameValue);

                        if (fieldValue is null)
                            return false;

                        bindings.Bind(field.FieldName, fieldValue);
                    }

                    return true;
                }

            case Pattern.UnConsPattern unConsPattern:
                {
                    if (!value.IsList())
                        return false;

                    if (value.GetLength() is 0)
                        return false;

                    var head = value.GetElementAt(0);
                    var tail = PineValueInProcess.Skip(1, value);

                    if (!TryMatchPattern(unConsPattern.Head, head, ref bindings))
                        return false;

                    return TryMatchPattern(unConsPattern.Tail, tail, ref bindings);
                }

            case Pattern.ListPattern listPattern:
                {
                    if (!value.IsList())
                        return false;

                    var itemPatterns = listPattern.Elements;

                    if (value.GetLength() != itemPatterns.Count)
                        return false;

                    if (value.GetLength() >= 2 &&
                        ElmValue.IsFlatChoiceTypeTag(value.GetElementAt(0).EvaluatedOrNull))
                    {
                        return false;
                    }

                    for (var i = 0; i < itemPatterns.Count; i++)
                    {
                        if (!TryMatchPattern(itemPatterns[i], value.GetElementAt(i), ref bindings))
                            return false;
                    }

                    return true;
                }

            case Pattern.NamedPattern namedPattern:
                {
                    if (namedPattern.Name.Name is "True")
                        return PineValueInProcess.AreEqual(value, PineValueInProcess.KernelTrueValue);

                    if (namedPattern.Name.Name is "False")
                        return PineValueInProcess.AreEqual(value, PineValueInProcess.KernelFalseValue);

                    var tagEncoded = GetEncodedChoiceTag(namedPattern.Name.Name);

                    var tagNameItem = value.GetElementAt(1);

                    if (!PineValueInProcess.AreEqual(tagNameItem, tagEncoded))
                    {
                        return false;
                    }

                    for (var i = 0; i < namedPattern.Arguments.Count; i++)
                    {
                        var argumentValue = value.GetElementAt(2 + i);

                        if (!TryMatchPattern(namedPattern.Arguments[i], argumentValue, ref bindings))
                            return false;
                    }

                    return true;
                }

            default:
                throw new NotImplementedException(
                    "Matching pattern of type " + pattern.GetType().FullName + " is not implemented.");
        }
    }

    private static void BindPattern(
        Pattern pattern,
        PineValueInProcess value,
        IDictionary<string, PineValueInProcess> bindings)
    {
        var sink = new DictionaryPatternBindingSink(bindings);

        BindPattern(pattern, value, ref sink);
    }

    private static void BindPattern<TBindings>(
        Pattern pattern,
        PineValueInProcess value,
        ref TBindings bindings)
        where TBindings : struct, IPatternBindingSink
    {
        switch (pattern)
        {
            case Pattern.VarPattern varPattern:
                bindings.Bind(varPattern.Name, value);
                break;

            case Pattern.AllPattern:
                break;

            case Pattern.UnitPattern:
            case Pattern.CharPattern:
            case Pattern.StringPattern:
            case Pattern.IntPattern:
            case Pattern.FloatPattern:
                break;

            case Pattern.AsPattern asPattern:
                BindPattern(asPattern.Pattern, value, ref bindings);
                bindings.Bind(asPattern.Name, value);
                break;

            case Pattern.TuplePattern tuplePattern:
                {
                    var itemPatterns = tuplePattern.Elements;

                    for (var i = 0; i < itemPatterns.Count; i++)
                    {
                        var itemValue = value.GetElementAt(i);

                        BindPattern(itemPatterns[i], itemValue, ref bindings);
                    }

                    break;
                }

            case Pattern.ListPattern listPattern:
                {
                    var itemPatterns = listPattern.Elements;

                    for (var i = 0; i < itemPatterns.Count; i++)
                    {
                        var itemValue = value.GetElementAt(i);
                        BindPattern(itemPatterns[i], itemValue, ref bindings);
                    }

                    break;
                }

            case Pattern.UnConsPattern unConsPattern:
                {
                    var headValue = value.GetElementAt(0);
                    var tailValue = PineValueInProcess.Skip(1, value);

                    BindPattern(unConsPattern.Head, headValue, ref bindings);
                    BindPattern(unConsPattern.Tail, tailValue, ref bindings);

                    break;
                }

            case Pattern.RecordPattern recordPattern:
                {
                    foreach (var field in recordPattern.Fields)
                    {
                        var fieldValue =
                            RecordAccess(
                                value,
                                fieldName: field.FieldName,
                                fieldNameValue: field.FieldNameValue);

                        if (fieldValue is null)
                        {
                            throw new InvalidOperationException(
                                "Record pattern references field '"
                                + field.FieldName
                                + "' which is not present on the value.");
                        }

                        bindings.Bind(field.FieldName, fieldValue);
                    }

                    break;
                }

            case Pattern.NamedPattern namedPattern:
                {
                    if (namedPattern.Name.Name is "True")
                        return;

                    if (namedPattern.Name.Name is "False")
                        return;

                    var tagEncoded = GetEncodedChoiceTag(namedPattern.Name.Name);

                    var tagNameItem = value.GetElementAt(1);

                    if (!PineValueInProcess.AreEqual(tagNameItem, tagEncoded))
                    {
                        throw new InvalidOperationException(
                            "Cannot bind named pattern '"
                            + namedPattern.Name.Name
                            + "' to value of type "
                            + value.GetType().FullName + ".");
                    }

                    for (var i = 0; i < namedPattern.Arguments.Count; i++)
                    {
                        BindPattern(namedPattern.Arguments[i], value.GetElementAt(2 + i), ref bindings);
                    }

                    break;
                }

            default:
                throw new NotImplementedException(
                    "Binding pattern of type " + pattern.GetType().FullName + " is not implemented.");
        }
    }

    private static readonly FrozenSet<string> s_pineBuiltinModuleNamesDefault =
        FrozenSet.Create(["Pine_builtin", "Pine_kernel"]);

    /// <summary>
    /// Default <c>Pine_builtin</c> / <c>Pine_kernel</c> resolver: forwards applications whose
    /// module name is <c>Pine_builtin</c> or <c>Pine_kernel</c> to <see cref="BuiltinFunction.ApplyFunctionGeneric(string, PineValue)"/>.
    /// </summary>
    public static ApplicationResolution? PineBuiltinResolver(
        Application application) =>
        PineBuiltinResolver(application, s_pineBuiltinModuleNamesDefault);

    /// <summary>
    /// Builds an application resolver that dispatches by qualified function name and lets each registered delegate decline handling by returning null.
    /// </summary>
    public static Func<Application, ApplicationResolution?> ApplicationResolver(
        IReadOnlyDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>> functionResolvers)
    {
        ApplicationResolution? TryResolve(Application application)
        {
            if (functionResolvers.TryGetValue(application.FunctionName, out var resolver))
            {
                // A resolver returns null to signal that it does not handle this particular
                // application (for example a builtin that is under- or over-applied, so the
                // application must fall through to the regular currying / user-defined path).
                if (resolver(application.Arguments) is { } returnValue)
                {
                    return new ApplicationResolution.Resolved(returnValue);
                }
            }

            return null;
        }

        return TryResolve;
    }

    /// <summary>
    /// Resolver that forwards applications whose module name matches one of the supplied
    /// <paramref name="pineBuiltinPseudoModuleNames"/> to <see cref="BuiltinFunction.ApplyFunctionGeneric(string, PineValue)"/>.
    /// Each Elm argument is encoded as a <see cref="PineValue"/> prior to the kernel invocation and the
    /// kernel's return value is decoded back to an <see cref="ElmValue"/>.
    /// </summary>
    public static ApplicationResolution? PineBuiltinResolver(
        Application application,
        IReadOnlySet<string> pineBuiltinPseudoModuleNames)
    {
        if (application.FunctionName.Namespaces.Count is not 1)
            return null;

        var moduleName = application.FunctionName.Namespaces[0];

        if (!pineBuiltinPseudoModuleNames.Contains(moduleName))
            return null;

        var functionName = application.FunctionName.DeclName;

        // Pine builtin/kernel functions receive a single argument;
        PineValueInProcess kernelInput;

        if (application.Arguments.Count is 1)
        {
            kernelInput = application.Arguments[0];
        }
        else
        {
            // Multiple arguments are illegal.

            throw new ArgumentException(
                "Unexpected number of arguments for Pine builtin/kernel function application. Function '" +
                application.FunctionName.FullName + "' received " + application.Arguments.Count + " arguments.");
        }

        var resultValue = ApplyPineBuiltinFunction(functionName, kernelInput);

        return new ApplicationResolution.Resolved(resultValue);
    }

    private static PineValueInProcess ApplyPineBuiltinFunction(
        string functionName,
        PineValueInProcess input)
    {
        if (functionName is nameof(BuiltinFunction.equal) && input.IsList())
        {
            var length = input.GetLength();

            if (length is 0)
                return PineValueInProcess.KernelTrueValue;

            var first = input.GetElementAt(0);

            for (var i = 1; i < length; ++i)
            {
                if (!ValuesEqualInProcess(first, input.GetElementAt(i)))
                    return PineValueInProcess.KernelFalseValue;
            }

            return PineValueInProcess.KernelTrueValue;
        }

        if (functionName is nameof(BuiltinFunction.concat))
        {
            return PineValueInProcess.Concat(input);
        }

        if (functionName is nameof(BuiltinFunction.reverse))
        {
            return PineValueInProcess.Reverse(input);
        }

        if (functionName is nameof(BuiltinFunction.head))
        {
            return PineValueInProcess.Head(input);
        }

        if (functionName is nameof(BuiltinFunction.skip))
        {
            if (input.GetLength() is not 2)
            {
                return PineValueInProcess.EmptyList;
            }

            var countInt = input.GetElementAt(0).AsInteger();

            if (!countInt.HasValue)
            {
                return PineValueInProcess.EmptyList;
            }

            var count = countInt.Value;

            var source = input.GetElementAt(1);

            if (count < 0)
            {
                return source;
            }

            if (int.MaxValue < countInt.Value)
            {
                return
                    source.IsBlob()
                    ?
                    PineValueInProcess.EmptyBlob
                    :
                    PineValueInProcess.EmptyList;
            }

            return PineValueInProcess.Skip((int)count, source);
        }

        if (functionName is nameof(BuiltinFunction.take))
        {
            if (input.GetLength() is not 2)
            {
                return PineValueInProcess.EmptyList;
            }

            var countInt = input.GetElementAt(0).AsInteger();

            if (!countInt.HasValue)
            {
                return PineValueInProcess.EmptyList;
            }

            var count = countInt.Value;

            var source = input.GetElementAt(1);

            if (count <= 0)
            {
                return
                    source.IsBlob()
                    ?
                    PineValueInProcess.EmptyBlob
                    :
                    PineValueInProcess.EmptyList;
            }

            if (int.MaxValue < countInt.Value)
            {
                return source;
            }

            return PineValueInProcess.Take((int)count, source);
        }

        if (functionName is nameof(BuiltinFunction.length))
            return MakeInteger(input.GetLength());

        if (functionName is nameof(BuiltinFunction.int_add) && input.IsList())
        {
            var len = input.GetLength();
            var sum = System.Numerics.BigInteger.Zero;

            for (var i = 0; i < len; ++i)
            {
                if (input.GetElementAt(i).AsInteger() is not { } itemInt)
                    return PineValueInProcess.EmptyList;

                sum += itemInt;
            }

            return MakeInteger(sum);
        }

        if (functionName is nameof(BuiltinFunction.int_mul) && input.IsList())
        {
            var len = input.GetLength();
            var prod = System.Numerics.BigInteger.One;

            for (var i = 0; i < len; ++i)
            {
                if (input.GetElementAt(i).AsInteger() is not { } itemInt)
                    return PineValueInProcess.EmptyList;

                prod *= itemInt;
            }

            return MakeInteger(prod);
        }

        if (functionName is nameof(BuiltinFunction.int_is_sorted_asc) && input.IsList())
        {
            var len = input.GetLength();

            if (len is 0)
                return PineValueInProcess.KernelTrueValue;

            if (input.GetElementAt(0).AsInteger() is not { } prev)
                return PineValueInProcess.EmptyList;

            for (var i = 1; i < len; ++i)
            {
                if (input.GetElementAt(i).AsInteger() is not { } curr)
                    return PineValueInProcess.EmptyList;

                if (curr < prev)
                    return PineValueInProcess.KernelFalseValue;

                prev = curr;
            }

            return PineValueInProcess.KernelTrueValue;
        }

        var resultPine = BuiltinFunction.ApplyFunctionGeneric(functionName, input.Evaluate());

        return PineValueInProcess.Create(resultPine);
    }

    /// <summary>
    /// As <see cref="PineBuiltinResolver(Application)"/>, but additionally notifies the
    /// supplied <paramref name="invocationLogger"/> via
    /// <see cref="IInvocationLogger.OnPineBuiltinInvocation(Application)"/> on every successful
    /// resolution. Used by the *<c>WithCounters</c> public entry points to surface the
    /// number of <c>Pine_builtin</c> / <c>Pine_kernel</c> invocations.
    /// </summary>
    private static ApplicationResolution? PineBuiltinResolverCounting(
        Application application,
        IInvocationLogger invocationLogger)
    {
        var resolution = PineBuiltinResolver(application);

        if (resolution is not null)
        {
            invocationLogger.OnPineBuiltinInvocation(application);
        }

        return resolution;
    }

    /// <summary>
    /// Resolver that matches an application against the supplied user-level <paramref name="declarations"/>:
    /// top-level function declarations yield <see cref="ApplicationResolution.ContinueWithFunction"/>,
    /// record type alias constructors and choice type tag constructors with full application yield
    /// <see cref="ApplicationResolution.Resolved"/>. Returns <c>null</c> when no declaration matches.
    /// <para>
    /// An <em>unqualified</em> reference (empty <see cref="DeclQualifiedName.Namespaces"/>) is resolved
    /// with a preference for the caller's own module: the declaration whose namespaces equal the
    /// calling context's module (<see cref="Application.Context"/>'s <c>CurrentTopLevel.Namespaces</c>)
    /// is tried first, and only if no same-module declaration matches does resolution fall back to a
    /// module-agnostic search over every declaration. This matters for lambda-lifted helpers, which
    /// the compiler emits as unqualified call references (for example <c>map2__lifted__lambda1</c>)
    /// from their home module's body: several modules can define a helper with the same name but
    /// different behaviour (e.g. <c>ParserFast</c> and <c>Parser.Advanced</c> each define
    /// <c>map2__lifted__lambda1</c> whose body matches a <c>Good</c> constructor of different arity).
    /// Without the same-module preference a call would resolve to whichever module's helper appears
    /// first in dictionary iteration order, producing spurious "Case expression did not match any
    /// arm" failures when a value built by one module's constructor reaches the other module's helper.
    /// </para>
    /// </summary>
    public static ApplicationResolution? UserDefinedResolver(
        Application application,
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations) =>
        UserDefinedResolver(application, GetOrConvertDeclarations(declarations));

    /// <summary>
    /// Caches the conversion of a concrete declaration dictionary to its prepared
    /// (<see cref="PreparedDeclaration"/>) representation. The cache is keyed on the
    /// concrete dictionary instance so that repeated resolver invocations during a single
    /// interpretation reuse the <em>same</em> prepared <see cref="PreparedFunctionImplementation"/>
    /// instances. This is required for the interpreter's recursion detection, which compares call
    /// frame source identities by reference.
    /// </summary>
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration>,
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration>>
        s_preparedDeclarationsCache =
        [];

    private static IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> GetOrConvertDeclarations(
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations) =>
        s_preparedDeclarationsCache.GetValue(
            declarations,
            static concrete =>
            {
                var abstractDeclarations =
                    new Dictionary<DeclQualifiedName, Declaration>(concrete.Count);

                foreach (var (name, declaration) in concrete)
                {
                    abstractDeclarations[name] =
                        ConvertFromConcrete.FromDeclaration(declaration);
                }

                return PrepareDeclarations(abstractDeclarations);
            });

    /// <inheritdoc cref="UserDefinedResolver(Application, IReadOnlyDictionary{DeclQualifiedName, Concrete.Declaration})"/>
    public static ApplicationResolution? UserDefinedResolver(
        Application application,
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations)
    {
        var resolverIndex = GetDeclarationResolverIndex(declarations);

        return UserDefinedResolver(application, resolverIndex);
    }

    private static ApplicationResolution? UserDefinedResolver(
        Application application,
        PreparedDeclarationResolverIndex resolverIndex)
    {
        var requestedNamespaces = application.FunctionName.Namespaces;

        // For an unqualified reference, first restrict resolution to the caller's own module so
        // that a lambda-lifted (or otherwise same-named) helper resolves to the home-module
        // declaration rather than a colliding one in another module. Fall back to the
        // module-agnostic search only when the same-module pass finds nothing.
        if (requestedNamespaces.Count is 0)
        {
            var callerNamespaces = application.Context.CurrentTopLevel.Namespaces;

            if (callerNamespaces.Count is not 0)
            {
                var sameModuleResolution =
                    resolverIndex.Resolve(application, callerNamespaces);

                if (sameModuleResolution is not null)
                    return sameModuleResolution;
            }
        }

        return resolverIndex.Resolve(application, requiredNamespaces: null);
    }

    private static PineValueInProcess BuildTaggedValue(
        PineValueInProcess tagValue,
        IReadOnlyList<PineValueInProcess> arguments)
    {
        var taggedValue = ElmValueInProcess.CreateChoice(tagValue, arguments);

        return taggedValue;
    }

    /// <summary>
    /// Builds an in-process Elm record value from already-evaluated field values.
    /// </summary>
    private static PineValueInProcess BuildRecordValue(
        IReadOnlyList<(string FieldName, PineValue FieldNameValue, PineValueInProcess FieldValue)> fields)
    {
        var listItems = new PineValueInProcess[fields.Count * 2 + 1];

        listItems[0] = s_elmRecordTypeTagNameAsValueInProcess;

        for (var i = 0; i < fields.Count; i++)
        {
            var fieldNameValue = fields[i].FieldNameValue;

            listItems[i * 2 + 1] = PineValueInProcess.Create(fieldNameValue);
            listItems[i * 2 + 2] = fields[i].FieldValue;
        }

        return PineValueInProcess.CreateList(listItems);
    }

    private static ElmInterpretationError? GetRecordUpdateTargetError(
        PineValueInProcess value,
        Stack<Kont> kstack)
    {
        var tag = value.GetElementAt(0);

        if (PineValueInProcess.AreEqual(tag, ElmValue.ElmRecordTypeTagNameAsValue) ||
            PineValueInProcess.AreEqual(tag, ElmValue.ElmRecordTypeTagNameAsValue_2026))
        {
            return null;
        }

        return
            MakeRuntimeError(
                ElmRuntimeErrorMessages.RecordUpdateOnNonRecord + "\nValue: " + RenderArgumentForError(value).rendered,
                kstack);
    }

    private static PineValueInProcess RecordAccess(
        PineValueInProcess recordValue,
        string fieldName,
        PineValue fieldNameValue)
    {
        // List item at index 0 must be the record-type tag.

        var firstListItem = recordValue.GetElementAt(0);

        if (!PineValueInProcess.AreEqual(firstListItem, ElmValue.ElmRecordTypeTagNameAsValue) &&
            !PineValueInProcess.AreEqual(firstListItem, ElmValue.ElmRecordTypeTagNameAsValue_2026))
        {
            var renderedValue =
                ElmValue.RenderAsElmExpression(ToElm(recordValue)).expressionString;

            throw new Exception(
                ElmRuntimeErrorMessages.RecordAccessOnNonRecord + "\nValue: "
                + renderedValue);
        }

        // Scan field names until we find a match for the field name.

        for (var fieldIndex = 0; true; fieldIndex++)
        {
            var fieldStartIndex = 1 + fieldIndex * 2;

            var currentFieldNameValue = recordValue.GetElementAt(fieldStartIndex);

            if (!currentFieldNameValue.IsBlob())
            {
                // We've reached the end of the record fields without finding a match.
                break;
            }

            if (PineValueInProcess.AreEqual(currentFieldNameValue, fieldNameValue))
            {
                // We found the field name. The field value is the next item in the list.
                return recordValue.GetElementAt(fieldStartIndex + 1);
            }
        }

        throw new Exception(
            ElmRuntimeErrorMessages.RecordFieldNotFound(fieldName));
    }

    private static bool NamespacesEqual(IReadOnlyList<string> left, IReadOnlyList<string> right)
    {
        if (left.Count != right.Count)
            return false;

        for (var i = 0; i < left.Count; i++)
        {
            if (left[i] != right[i])
                return false;
        }

        return true;
    }

    /// <summary>
    /// Default resolver for applications of named functions.
    /// </summary>
    public static Func<Application, ApplicationResolution> BuildResolvers(
        IReadOnlyDictionary<DeclQualifiedName, Concrete.Declaration> declarations,
        IReadOnlyDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>? customFunctionResolvers = null)
    {
        return BuildResolvers(GetOrConvertDeclarations(declarations), customFunctionResolvers);
    }

    /// <summary>
    /// Default resolver for applications of named functions.
    /// </summary>
    public static Func<Application, ApplicationResolution> BuildResolvers(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations)
    {
        var declarationSnapshot = GetDeclarationSnapshot(declarations);

        return
            BuildDefaultResolvers(
                declarationSnapshot,
                ExtendBuiltinFunctionResolversWithAliases(
                    declarationSnapshot,
                    s_builtinFunctionResolvers),
                allowMemoization: true);
    }

    /// <summary>
    /// Default resolver for applications of named functions.
    /// </summary>
    public static Func<Application, ApplicationResolution> BuildResolvers(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations,
        IReadOnlyDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>? customFunctionResolvers) =>
        BuildDefaultResolvers(declarations, customFunctionResolvers, allowMemoization: customFunctionResolvers is null);

    private static Func<Application, ApplicationResolution> BuildDefaultResolvers(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations,
        IReadOnlyDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>? customFunctionResolvers,
        bool allowMemoization)
    {
        if (allowMemoization)
            declarations = GetDeclarationSnapshot(declarations);

        var resolverIndex = GetDeclarationResolverIndex(declarations);

        var combined =
            CombineResolvers(
                [
                ApplicationResolver(
                    customFunctionResolvers ??
                    ImmutableDictionary<DeclQualifiedName, Func<IReadOnlyList<PineValueInProcess>, PineValueInProcess?>>.Empty),
                app =>
                customFunctionResolvers?.ContainsKey(app.FunctionName) == true ? ResolveNativeFunction(app) : null,
                DebugResolver,
                PineBuiltinResolver,
                app => UserDefinedResolver(app, resolverIndex)
                ]);

        return
            allowMemoization
            ?
            new DefaultApplicationResolver(
                combined,
                new Prepared(declarations),
                resolverIndex,
                customFunctionResolvers,
                enableDefaultBuiltins: customFunctionResolvers is not null).Resolve
            :
            combined;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration>,
        ImmutableDictionary<DeclQualifiedName, PreparedDeclaration>>
        s_declarationSnapshots = [];

    private static ImmutableDictionary<DeclQualifiedName, PreparedDeclaration> GetDeclarationSnapshot(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations) =>
        declarations as ImmutableDictionary<DeclQualifiedName, PreparedDeclaration>
        ??
        s_declarationSnapshots.GetValue(declarations, static source => source.ToImmutableDictionary());

    /// <summary>
    /// Combines multiple fallible resolvers into a single total resolver: each candidate is tried in order;
    /// the first non-null result wins. Throws if no candidate matches.
    /// </summary>
    public static Func<Application, ApplicationResolution> CombineResolvers(
        IReadOnlyList<Func<Application, ApplicationResolution?>> resolvers)
    {
        return
            application =>
            {
                for (var index = 0; index < resolvers.Count; index++)
                {
                    var resolution = resolvers[index](application);

                    if (resolution is not null)
                        return resolution;
                }

                throw new InvalidOperationException(
                    "No resolver matched application of '" + application.FunctionName.FullName + "'.");
            };
    }
}
