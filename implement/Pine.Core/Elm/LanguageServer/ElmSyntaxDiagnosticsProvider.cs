using Pine.Core.Elm.Syntax;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.Core.Elm.LanguageServer;

/// <summary>
/// Reports syntax errors found by the Elm syntax parser as diagnostics for the entry-point
/// document itself.
/// </summary>
/// <param name="documentTextSource">Provides the current text of the document.</param>
/// <param name="sourceParseCache">Optional original syntax shared with other workspace features.</param>
public class ElmSyntaxDiagnosticsProvider(
    IDocumentTextSource documentTextSource,
    ElmSourceParseCache? sourceParseCache = null)
    : IDiagnosticsProvider
{
    /// <inheritdoc/>
    public ValueTask<Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>>
        GetDiagnosticsAsync(
        string entryPointDocumentUri,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();

        if (!entryPointDocumentUri.EndsWith(".elm", StringComparison.OrdinalIgnoreCase))
        {
            return
                ValueTask.FromResult(
                    Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>.ok([]));
        }

        var documentText = documentTextSource.TryGetDocumentText(entryPointDocumentUri);

        if (documentText is null)
        {
            return
                ValueTask.FromResult(
                    Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>.err(
                        new DiagnosticsProviderError(
                            DiagnosticsProviderErrorKind.SourceUnavailable,
                            "No text available for " + entryPointDocumentUri)));
        }

        var diagnostics =
            sourceParseCache is null
            ?
            LanguageServer.ComputeSyntaxErrorDiagnostics(documentText)
            :
            LanguageServer.ComputeSyntaxErrorDiagnostics(
                documentText,
                ElmSyntaxErrorRenderer.CollectErrors(sourceParseCache.Parse(documentText)));

        IReadOnlyList<DocumentDiagnostics> documentDiagnostics =
            diagnostics.Count is 0
            ?
            []
            :
            [new DocumentDiagnostics(entryPointDocumentUri, diagnostics)];

        return
            ValueTask.FromResult(
                Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>.ok(
                    documentDiagnostics));
    }
}

/// <summary>
/// Runs <paramref name="first"/> and only falls back to <paramref name="second"/> when the first
/// provider reported no diagnostics.
/// <para>
/// Used to keep the syntax-first behavior: while a module does not even parse, a compiler report
/// would not add value.
/// </para>
/// </summary>
/// <param name="first">Provider consulted first.</param>
/// <param name="second">Provider consulted when the first one reported no diagnostics.</param>
/// <param name="logDelegate">Optional delegate receiving log messages.</param>
public class CompositeDiagnosticsProvider(
    IDiagnosticsProvider first,
    IDiagnosticsProvider second,
    Action<string>? logDelegate = null)
    : IDiagnosticsProvider
{
    /// <inheritdoc/>
    public async ValueTask<Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>>
        GetDiagnosticsAsync(
        string entryPointDocumentUri,
        CancellationToken cancellationToken)
    {
        Result<DiagnosticsProviderError, IReadOnlyList<DocumentDiagnostics>>? successfulFirstResult = null;

        var firstResult =
            await first.GetDiagnosticsAsync(entryPointDocumentUri, cancellationToken);

        cancellationToken.ThrowIfCancellationRequested();

        if (firstResult.IsErrOrNull() is { } firstError)
        {
            logDelegate?.Invoke(
                "First diagnostics provider failed for " + entryPointDocumentUri + ": " +
                firstError.Kind + ": " + firstError.Message);
        }
        else
        {
            if (firstResult.IsOkOrNull() is not { } firstDiagnostics)
            {
                throw new InvalidOperationException(
                    "Unexpected diagnostics result type: " + firstResult.GetType());
            }

            successfulFirstResult = firstResult;

            var anyDiagnostic = false;

            foreach (var documentDiagnostics in firstDiagnostics)
            {
                if (0 < documentDiagnostics.Diagnostics.Count)
                {
                    anyDiagnostic = true;
                    break;
                }
            }

            if (anyDiagnostic)
            {
                return firstResult;
            }
        }

        var secondResult =
            await second.GetDiagnosticsAsync(entryPointDocumentUri, cancellationToken);

        if (secondResult.IsErrOrNull() is { } secondError &&
            successfulFirstResult is { } firstSuccess)
        {
            /*
             * The first provider authoritatively reported that its previous diagnostics are gone.
             * Preserve that successful result when the fallback fails so the language server can
             * publish an empty list instead of retaining stale syntax diagnostics.
             */
            logDelegate?.Invoke(
                "Second diagnostics provider failed for " + entryPointDocumentUri + ": " +
                secondError.Kind + ": " + secondError.Message);

            return firstSuccess;
        }

        return secondResult;
    }
}
