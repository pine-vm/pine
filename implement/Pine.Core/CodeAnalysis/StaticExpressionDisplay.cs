using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.CodeAnalysis;

/// <summary>
/// Helpers to render <see cref="StaticExpression{TFunctionIdentifier}"/> instances (and contained <see cref="PineValue"/>s)
/// into a stable, human-readable multi-line string form. The rendering aims to:
/// <list type="bullet">
/// <item><description>Be deterministic across platforms (always uses LF line endings).</description></item>
/// <item><description>Preserve enough structure to be useful in tests and diagnostics.</description></item>
/// <item><description>Avoid allocating intermediate large strings when possible by streaming lines.</description></item>
/// </list>
/// The public API offers both a convenience <c>string</c> renderer and an iterator that yields
/// line/indent pairs for callers that need custom composition.
/// </summary>
public static class StaticExpressionDisplay
{
    /// <summary>
    /// Describes how to render an application of a user-defined function.
    /// Produced by the host program so the display layer can obtain canonical ordering and mapping of arguments.
    /// </summary>
    /// <param name="FunctionName">The canonical name to show for the function in the rendered output.</param>
    /// <param name="FunctionInterface">The static interface containing the ordered parameter reference paths used to reconstruct argument expressions.</param>
    public record FunctionApplicationRendering(
        string FunctionName,
        StaticFunctionInterface FunctionInterface);

    /// <summary>
    /// Describes how to render a function application when the caller can derive the displayed argument expressions from the application node.
    /// </summary>
    public record FunctionApplicationRenderingNew<IdentifierT>(
       string FunctionName,
       Func<StaticExpression<IdentifierT>, IReadOnlyList<StaticExpression<IdentifierT>>> FunctionInterface);

    /// <summary>
    /// Builds a renderer that reconstructs function arguments by following the parameter paths declared in a static function interface.
    /// </summary>
    public static Func<StaticExpression<IdentifierT>, IReadOnlyList<StaticExpression<IdentifierT>>> BuildRenderer<IdentifierT>(
        StaticFunctionInterface functionInterface)
    {
        IReadOnlyList<StaticExpression<IdentifierT>> FromArgumentExpr(
            StaticExpression<IdentifierT> fnAppArguments)
        {
            return
                [
                .. functionInterface.ParamsPaths
                .Select(paramPath => StaticExpressionExtension.BuildReducedPathToExpression(paramPath, fnAppArguments))
                ];
        }

        return FromArgumentExpr;
    }

    /// <summary>
    /// Render an expression to a multi-line string with the given indentation string.
    /// Line endings are always <c>LF</c> to ensure consistent rendering across platforms.
    /// </summary>
    /// <param name="expression">Expression to render.</param>
    /// <param name="valueRenderer">Function to render values (receives a <see cref="PineValue"/> and returns the textual form plus a flag indicating if parentheses are needed when embedded).</param>
    /// <param name="functionApplicationRenderer">Function to render function application.</param>
    /// <param name="environmentPathReferenceRenderer">Function to render environment path references.</param>
    /// <param name="indentString">String used for one indentation step (e.g., two spaces).</param>
    /// <param name="indentLevel">Initial indentation level to apply to the root expression.</param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>Formatted string representation using only <c>\n</c> as line terminators.</returns>
    public static string RenderToString<TFunctionName>(
        this StaticExpression<TFunctionName> expression,
        Func<PineValue, (string exprText, bool needsParens)> valueRenderer,
        Func<TFunctionName, FunctionApplicationRendering> functionApplicationRenderer,
        Func<IReadOnlyList<int>, string?> environmentPathReferenceRenderer,
        string indentString,
        int indentLevel = 0,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        var result = new System.Text.StringBuilder();

        string? ReplaceExprWithIdentifier(StaticExpression<TFunctionName> expr)
        {
            if (StaticExpressionExtension.TryParseAsPathToExpression(
                expr,
                StaticExpression<TFunctionName>.EnvironmentInstance) is { } path)
            {
                return environmentPathReferenceRenderer(path);
            }

            return null;
        }

        FunctionApplicationRenderingNew<TFunctionName> FunctionRenderer(TFunctionName functionName)
        {
            var rendering = functionApplicationRenderer(functionName);

            return
                new FunctionApplicationRenderingNew<TFunctionName>(
                    FunctionName: rendering.FunctionName,
                    FunctionInterface: BuildRenderer<TFunctionName>(rendering.FunctionInterface));
        }

        return
            RenderToString(
                expression,
                valueRenderer,
                FunctionRenderer,
                ReplaceExprWithIdentifier,
                indentString,
                indentLevel,
                kernelApplicationPrefix);
    }

    /// <summary>
    /// Render an expression to a multi-line string with the given indentation string.
    /// Line endings are always <c>LF</c> to ensure consistent rendering across platforms.
    /// </summary>
    /// <param name="expression">Expression to render.</param>
    /// <param name="valueRenderer">Function to render values (receives a <see cref="PineValue"/> and returns the textual form plus a flag indicating if parentheses are needed when embedded).</param>
    /// <param name="functionApplicationRenderer">Function to render function application.</param>
    /// <param name="replaceExprWithIdentifier">Function to render environment path references.</param>
    /// <param name="indentString">String used for one indentation step (e.g., two spaces).</param>
    /// <param name="indentLevel">Initial indentation level to apply to the root expression.</param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>Formatted string representation using only <c>\n</c> as line terminators.</returns>
    public static string RenderToString<TFunctionName>(
        this StaticExpression<TFunctionName> expression,
        Func<PineValue, (string exprText, bool needsParens)> valueRenderer,
        Func<TFunctionName, FunctionApplicationRenderingNew<TFunctionName>> functionApplicationRenderer,
        Func<StaticExpression<TFunctionName>, string?> replaceExprWithIdentifier,
        string indentString,
        int indentLevel = 0,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        var result = new System.Text.StringBuilder();

        foreach (var (indent, text) in
            RenderToLines(
                expression,
                valueRenderer: valueRenderer,
                functionApplicationRenderer,
                replaceExprWithIdentifier,
                indentLevel,
                containerDelimits: true,
                kernelApplicationPrefix: kernelApplicationPrefix))
        {
            for (var i = 0; i < indent; ++i)
            {
                result.Append(indentString);
            }

            // Always use LF as line break to ensure consistent rendering across platforms
            result.Append(text);
            result.Append('\n');
        }

        return result.ToString();
    }

    /// <summary>
    /// Render an expression to a sequence of lines, where each element carries the indentation level
    /// and the line text as produced by the renderer.
    /// </summary>
    /// <param name="expression">Expression to render.</param>
    /// <param name="valueRenderer">Function to render values.</param>
    /// <param name="functionApplicationRenderer">Function to render function application.</param>
    /// <param name="replaceExprWithIdentifier">Function to render environment path references.</param>
    /// <param name="indentLevel">Indentation level for the first rendered line of the <paramref name="expression"/>.</param>
    /// <param name="containerDelimits">
    /// If <c>true</c>, the renderer assumes the container (caller) handles delimiters for grouped constructs.
    /// If <c>false</c>, the renderer wraps grouped constructs in parentheses where applicable.
    /// </param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>Sequence of pairs (indent, text) that together form the full rendering.</returns>
    public static IEnumerable<(int indent, string text)> RenderToLines<TFunctionName>(
        StaticExpression<TFunctionName> expression,
        Func<PineValue, (string exprText, bool needsParens)> valueRenderer,
        Func<TFunctionName, FunctionApplicationRenderingNew<TFunctionName>> functionApplicationRenderer,
        Func<StaticExpression<TFunctionName>, string?> replaceExprWithIdentifier,
        int indentLevel,
        bool containerDelimits,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        if (replaceExprWithIdentifier(expression) is { } overrideIdent)
        {
            yield return (indentLevel, overrideIdent);
            yield break;
        }

        switch (expression)
        {
            case StaticExpression<TFunctionName>.Literal literal:
                {
                    var (valueText, needsParens) = valueRenderer(literal.Value);

                    if (needsParens && !containerDelimits)
                    {
                        yield return (indentLevel, "(" + valueText + ")");
                    }
                    else
                    {
                        yield return (indentLevel, valueText);
                    }

                    yield break;
                }

            case StaticExpression<TFunctionName>.List list:
                {
                    if (list.Items.Count is 0)
                    {
                        yield return (indentLevel, "[]");
                    }
                    else
                    {
                        for (var i = 0; i < list.Items.Count; ++i)
                        {
                            var item = list.Items[i];

                            var itemPrefixChar = i is 0 ? "[" : ",";

                            // Render item starting at the same indent level as the list line.
                            var itemLines =
                                RenderToLines(
                                    item,
                                    valueRenderer,
                                    functionApplicationRenderer,
                                    replaceExprWithIdentifier,
                                    indentLevel,
                                    containerDelimits: true,
                                    kernelApplicationPrefix: kernelApplicationPrefix)
                                .ToList();

                            var isChildAList = item is StaticExpression<TFunctionName>.List;

                            for (var itemLineIndex = 0; itemLineIndex < itemLines.Count; ++itemLineIndex)
                            {
                                var (itemIndent, itemText) = itemLines[itemLineIndex];

                                if (itemLineIndex is 0)
                                {
                                    // Prefix the first line of the item with '[' or ',' at the list's indent level.
                                    yield return (indentLevel, $"{itemPrefixChar} {itemText}");
                                }
                                else
                                {
                                    // For multi-line items in lists, indent continuation lines by two spaces so
                                    // they hang under the "[ " or ", " prefix. We already did this for nested
                                    // lists; extend to any continuation line that would otherwise align with
                                    // the list's indent (e.g., 'then'/'else' in conditionals).
                                    if (itemText.Length > 0 && (isChildAList || itemIndent == indentLevel))
                                    {
                                        yield return (itemIndent, "  " + itemText);
                                    }
                                    else
                                    {
                                        // Subsequent lines retain the indentation produced by the child renderer.
                                        yield return (itemIndent, itemText);
                                    }
                                }
                            }
                        }

                        yield return (indentLevel, "]");
                    }

                    yield break;
                }

            case StaticExpression<TFunctionName>.KernelApplication kernel:
                {
                    var prefix = containerDelimits ? string.Empty : "(";

                    // Function name on its own line, input indented beneath
                    yield return (indentLevel, prefix + kernelApplicationPrefix + "." + kernel.Function);

                    foreach (var line in RenderToLines(
                        kernel.Input,
                        valueRenderer,
                        functionApplicationRenderer,
                        replaceExprWithIdentifier,
                        indentLevel + 1,
                        containerDelimits: false,
                        kernelApplicationPrefix: kernelApplicationPrefix))
                    {
                        yield return line;
                    }

                    if (!containerDelimits)
                    {
                        // Closing parenthesis at the same indent level as the function name
                        yield return (indentLevel, ")");
                    }

                    yield break;
                }

            case StaticExpression<TFunctionName>.FunctionApplication fnApp:
                {
                    var applicationInfo = functionApplicationRenderer(fnApp.FunctionName);

                    var functionNameString = applicationInfo.FunctionName;

                    var argumentsExprs =
                        applicationInfo.FunctionInterface(fnApp.Arguments)
                        .ToList();

                    var argumentsLines =
                        argumentsExprs
                        .SelectMany(
                            arg =>
                            RenderToLines(
                                arg,
                                valueRenderer,
                                functionApplicationRenderer,
                                replaceExprWithIdentifier,
                                indentLevel + 1,
                                containerDelimits: false,
                                kernelApplicationPrefix: kernelApplicationPrefix))
                        .ToList();

                    if (argumentsLines.Count is 0)
                    {
                        // No arguments: render on a single line
                        yield return (indentLevel, functionNameString);
                        yield break;
                    }

                    var prefix = containerDelimits ? string.Empty : "(";

                    // Function name on its own line
                    yield return (indentLevel, prefix + fnApp.FunctionName);

                    if (containerDelimits)
                    {
                        foreach (var line in argumentsLines)
                        {
                            yield return line;
                        }
                    }
                    else
                    {
                        var lastLine = argumentsLines.Last();

                        for (var lineIndex = 0; lineIndex < argumentsLines.Count - 1; lineIndex++)
                        {
                            var (lIndent, lText) = argumentsLines[lineIndex];
                            // Regular line, just indent as produced by the child renderer.
                            yield return (lIndent, lText);
                        }

                        yield return (lastLine.indent, lastLine.text + ")");
                    }

                    yield break;
                }

            case StaticExpression<TFunctionName>.Conditional cond:
                {
                    // First: render the head if/then
                    yield return (indentLevel, "if");

                    foreach (var line in RenderToLines(
                        cond.Condition,
                        valueRenderer,
                        functionApplicationRenderer,
                        replaceExprWithIdentifier,
                        indentLevel + 1,
                        containerDelimits: true,
                        kernelApplicationPrefix: kernelApplicationPrefix))
                    {
                        yield return line;
                    }

                    yield return (indentLevel, "then");

                    foreach (var line in RenderToLines(
                        cond.TrueBranch,
                        valueRenderer,
                        functionApplicationRenderer,
                        replaceExprWithIdentifier,
                        indentLevel + 1,
                        containerDelimits: true,
                        kernelApplicationPrefix: kernelApplicationPrefix))
                    {
                        yield return line;
                    }

                    // Render an if/else-if/else chain where nested conditionals in the false branch are folded into
                    // "else if" at the same line to improve readability.

                    // Handle zero or more else-if branches
                    var falseBranch = cond.FalseBranch;

                    while (falseBranch is StaticExpression<TFunctionName>.Conditional nested)
                    {
                        // empty line between then and else-if
                        yield return (0, string.Empty);

                        // else if
                        yield return (indentLevel, "else if");

                        foreach (var line in RenderToLines(
                            nested.Condition,
                            valueRenderer,
                            functionApplicationRenderer,
                            replaceExprWithIdentifier,
                            indentLevel + 1,
                            containerDelimits: true,
                            kernelApplicationPrefix: kernelApplicationPrefix))
                        {
                            yield return line;
                        }

                        yield return (indentLevel, "then");

                        foreach (var line in RenderToLines(
                            nested.TrueBranch,
                            valueRenderer,
                            functionApplicationRenderer,
                            replaceExprWithIdentifier,
                            indentLevel + 1,
                            containerDelimits: true,
                            kernelApplicationPrefix: kernelApplicationPrefix))
                        {
                            yield return line;
                        }

                        falseBranch = nested.FalseBranch;
                    }

                    // Final else
                    yield return (0, string.Empty);
                    yield return (indentLevel, "else");

                    foreach (var line in RenderToLines(
                        falseBranch,
                        valueRenderer,
                        functionApplicationRenderer,
                        replaceExprWithIdentifier,
                        indentLevel + 1,
                        containerDelimits: true,
                        kernelApplicationPrefix: kernelApplicationPrefix))
                    {
                        yield return line;
                    }

                    yield break;
                }

            case StaticExpression<TFunctionName>.CrashingParseAndEval:
                yield return (indentLevel, "<always_crash>");
                yield break;

            case StaticExpression<TFunctionName>.Environment:
                yield return (indentLevel, "<environment>");
                yield break;

            default:
                throw new NotImplementedException(
                    $"Rendering of static expression type {expression.GetType()} is not implemented yet.");
        }
    }

    /// <summary>
    /// Render a <see cref="PineValue"/> into an Elm-like expression string.
    /// This attempts to reuse existing Elm value encodings; if the value decodes to a known Elm value
    /// it uses <see cref="ElmValue.RenderAsElmExpression(ElmValue)"/>. Otherwise, list values are rendered
    /// recursively and blobs are delegated to <paramref name="blobRenderer"/>.
    /// <para />
    /// <see cref="ElmValue.ElmPineBlob"/> values produced by the decoding step are rendered using
    /// <see cref="ElmValue.DefaultPineBlobRenderer"/>. Use the overload accepting a <c>pineBlobRenderer</c>
    /// to customise that.
    /// </summary>
    /// <param name="value">The value to render.</param>
    /// <param name="blobRenderer">Renderer for raw <see cref="PineValue.BlobValue"/> instances that did not
    /// decode to an Elm value.</param>
    /// <returns>A tuple where <c>exprText</c> is the textual representation and <c>needsParens</c> indicates if parentheses are required when embedding.</returns>
    /// <exception cref="NotImplementedException">Thrown if a Pine value type is not supported.</exception>
    public static (string exprText, bool needsParens) RenderValueAsExpression(
        PineValue value,
        Func<PineValue.BlobValue, (string exprText, bool needsParens)> blobRenderer) =>
        RenderValueAsExpression(value, blobRenderer, ElmValue.DefaultPineBlobRenderer);

    /// <summary>
    /// Variant of <see cref="RenderValueAsExpression(PineValue, Func{PineValue.BlobValue, ValueTuple{string, bool}})"/>
    /// that also threads a <paramref name="pineBlobRenderer"/> through the underlying
    /// <see cref="ElmValue.RenderAsElmExpression(ElmValue, Func{ReadOnlyMemory{byte}, string})"/> call so
    /// nested <see cref="ElmValue.ElmPineBlob"/> nodes are rendered consistently.
    /// </summary>
    /// <param name="value">The value to render.</param>
    /// <param name="blobRenderer">Renderer for raw <see cref="PineValue.BlobValue"/> instances that did not decode to an Elm value.</param>
    /// <param name="pineBlobRenderer">Renderer applied to the bytes of every <see cref="ElmValue.ElmPineBlob"/> node encountered while rendering the decoded Elm value.</param>
    public static (string exprText, bool needsParens) RenderValueAsExpression(
        PineValue value,
        Func<PineValue.BlobValue, (string exprText, bool needsParens)> blobRenderer,
        Func<ReadOnlyMemory<byte>, string> pineBlobRenderer)
    {
        return
            RenderValueAsExpression(
                value,
                listItemRenderer: item => RenderValueAsExpression(item, blobRenderer, pineBlobRenderer),
                blobRenderer: blobRenderer,
                pineBlobRenderer: pineBlobRenderer);
    }

    /// <summary>
    /// Render a <see cref="PineValue"/> into an Elm-like expression string with caller-provided renderers
    /// for list items and blob values.
    /// </summary>
    /// <remarks>
    /// The method first tries to decode <paramref name="value"/> into an Elm value via
    /// <see cref="ElmValueEncoding.PineValueAsElmValue"/>.
    /// If that succeeds, it delegates to <see cref="ElmValue.RenderAsElmExpression(ElmValue)"/> and returns the
    /// resulting expression string and parentheses requirement. Otherwise:
    /// - If the value is a blob, <paramref name="blobRenderer"/> is used.
    /// - If the value is a list, each element is rendered using <paramref name="listItemRenderer"/> and combined with square brackets.
    /// </remarks>
    /// <param name="value">The value to render.</param>
    /// <param name="listItemRenderer">Renderer invoked for each element when <paramref name="value"/> is a list.</param>
    /// <param name="blobRenderer">Renderer invoked when <paramref name="value"/> is a blob and cannot be represented as a built-in Elm value.</param>
    public static (string exprText, bool needsParens) RenderValueAsExpression(
        PineValue value,
        Func<PineValue, (string exprText, bool needsParens)> listItemRenderer,
        Func<PineValue.BlobValue, (string exprText, bool needsParens)> blobRenderer) =>
        RenderValueAsExpression(value, listItemRenderer, blobRenderer, ElmValue.DefaultPineBlobRenderer);

    /// <summary>
    /// Variant of
    /// <see cref="RenderValueAsExpression(PineValue, Func{PineValue, ValueTuple{string, bool}}, Func{PineValue.BlobValue, ValueTuple{string, bool}})"/>
    /// that also accepts a <paramref name="pineBlobRenderer"/> applied to every nested
    /// <see cref="ElmValue.ElmPineBlob"/> node.
    /// </summary>
    public static (string exprText, bool needsParens) RenderValueAsExpression(
        PineValue value,
        Func<PineValue, (string exprText, bool needsParens)> listItemRenderer,
        Func<PineValue.BlobValue, (string exprText, bool needsParens)> blobRenderer,
        Func<ReadOnlyMemory<byte>, string> pineBlobRenderer)
    {
        if (ElmValueEncoding.PineValueAsElmValue(
            value,
            additionalReusableDecodings: null,
            reportNewDecoding: null).IsOkOrNull() is { } elmValue)
        {
            var asExpression = ElmValue.RenderAsElmExpression(elmValue, pineBlobRenderer);

            return (asExpression.expressionString, asExpression.needsParens);
        }

        if (value is PineValue.BlobValue blobValue)
        {
            return blobRenderer(blobValue);
        }

        if (value is PineValue.ListValue listValue)
        {
            if (listValue.Items.Length is 0)
            {
                return ("[]", false);
            }

            var itemsRenderingsTexts = new string[listValue.Items.Length];

            for (var i = 0; i < itemsRenderingsTexts.Length; i++)
            {
                var item = listValue.Items.Span[i];

                var itemRendering = listItemRenderer(item);

                itemsRenderingsTexts[i] = itemRendering.exprText;
            }

            var combinedText =
                "[" + string.Join(", ", itemsRenderingsTexts) + "]";

            return (combinedText, false);
        }

        throw new NotImplementedException(
            "Rendering of Pine value type " + value.GetType() + " is not implemented yet: " + value);
    }

    /// <summary>
    /// Default renderer for blob values producing a short hex form prefixed with <c>Blob 0x</c>.
    /// Parentheses are marked as required to avoid accidental concatenation when embedded.
    /// </summary>
    /// <param name="blobValue">The blob value instance.</param>
    /// <returns>A tuple containing the expression text and a flag indicating parentheses should be used when embedded.</returns>
    public static (string exprText, bool needsParens) DefaultBlobRenderer(PineValue.BlobValue blobValue) =>
        DefaultBlobRenderer(blobValue.Bytes);

    /// <summary>
    /// Default renderer for blob bytes used both for raw <see cref="PineValue.BlobValue"/> instances and for
    /// <see cref="ElmValue.ElmPineBlob"/> nodes when threading rendering through
    /// <see cref="ElmValue.RenderAsElmExpression(ElmValue, Func{ReadOnlyMemory{byte}, string})"/>.
    /// <para />
    /// Mirrors <see cref="DefaultBlobRenderer(PineValue.BlobValue)"/>: when the bytes form a valid Elm tag
    /// name interpreted as UTF-32 they are rendered as the tag name; otherwise they are rendered as a
    /// lowercase hex blob like <c>Blob 0x...</c>.
    /// </summary>
    public static (string exprText, bool needsParens) DefaultBlobRenderer(ReadOnlyMemory<byte> bytes)
    {
        if (3 < bytes.Length)
        {
            var asStringResult = StringEncoding.StringFromBlobValue(bytes);

            if (asStringResult.IsOkOrNull() is { } asString && ElmValueEncoding.StringIsValidTagName(asString))
            {
                // Render as tag name, as in Elm syntax

                return (asString, false);
            }
        }

        return ("Blob 0x" + Convert.ToHexStringLower(bytes.Span), true);
    }

    /// <summary>
    /// Default renderer for the bytes of an <see cref="ElmValue.ElmPineBlob"/> when used by the static-program
    /// rendering helpers. Returns just the rendered text (without the <c>needsParens</c> flag) using the same
    /// heuristics as <see cref="DefaultBlobRenderer(ReadOnlyMemory{byte})"/>.
    /// </summary>
    public static string DefaultPineBlobRenderer(ReadOnlyMemory<byte> bytes) =>
        DefaultBlobRenderer(bytes).exprText;

    /// <summary>
    /// Render a whole <see cref="StaticProgram{TFuncId}"/> by rendering each named function in lexicographical order
    /// and joining them with a blank line between definitions.
    /// </summary>
    /// <param name="staticProgram">The static program to render.</param>
    /// <param name="functionMetadata">Metadata dictionary providing function interfaces for each declaration.</param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>A textual representation of the program using LF line endings.</returns>
    public static string RenderStaticProgram(
        StaticProgram<DeclQualifiedName> staticProgram,
        IReadOnlyDictionary<DeclQualifiedName, StaticProgramFunctionMetadata> functionMetadata,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        static string? SubstituteEnvironmentPath(IReadOnlyList<int> path, string leafExpr)
        {
            if (path.Count is 0)
            {
                return null;
            }
            else
            {
                return leafExpr + string.Concat(path.Select(offset => "[" + offset.ToString() + "]"));
            }
        }

        return RenderStaticProgram(staticProgram, functionMetadata, SubstituteEnvironmentPath, kernelApplicationPrefix);
    }

    /// <summary>
    /// Render a whole <see cref="StaticProgram{TFuncId}"/>, allowing a custom substitution for environment path references.
    /// </summary>
    /// <param name="staticProgram">The static program to render.</param>
    /// <param name="functionMetadata">Metadata dictionary providing function interfaces for each declaration.</param>
    /// <param name="substituteEnvironmentPath">
    /// Optional callback to customize how references into the environment are rendered when they extend beyond
    /// declared parameter paths. The callback receives the remaining tail path and the already rendered text for the
    /// matched parameter prefix (e.g., "param_0"). It should return a replacement string to use, or <see langword="null"/>
    /// to fall back to the default rendering. Signature: <c>(IReadOnlyList&lt;int&gt; pathTail, string leafExpr) =&gt; string?</c>.
    /// </param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>A textual representation of the program using LF line endings.</returns>
    public static string RenderStaticProgram(
        StaticProgram<DeclQualifiedName> staticProgram,
        IReadOnlyDictionary<DeclQualifiedName, StaticProgramFunctionMetadata> functionMetadata,
        Func<IReadOnlyList<int>, string, string?>? substituteEnvironmentPath,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        FunctionApplicationRendering GetFunctionApplicationRendering(DeclQualifiedName functionName)
        {
            if (functionMetadata.TryGetValue(functionName, out var meta))
            {
                return
                    new FunctionApplicationRendering(
                        FunctionName: functionName.ToString()!,
                        FunctionInterface: meta.Interface);
            }

            throw new KeyNotFoundException($"Function '{functionName}' not found in function metadata.");
        }

        IReadOnlyList<string> namedFunctionsTexts =
            [
            ..staticProgram.NamedFunctions
            .OrderBy(kvp => kvp.Key.FullName)
            .Select(
                kvp =>
                RenderNamedFunction(
                    kvp.Key,
                    kvp.Value,
                    GetFunctionApplicationRendering,
                    substituteEnvironmentPath: substituteEnvironmentPath,
                    kernelApplicationPrefix: kernelApplicationPrefix))
            ];

        var wholeProgramText =
            string.Join(
                "\n\n",
                namedFunctionsTexts);

        return wholeProgramText;
    }

    /// <summary>
    /// Render a single named function, including its header with parameter placeholders and its body.
    /// The parameter names are inferred from the function interface returned by the program.
    /// </summary>
    /// <param name="functionName">The name of the function to render.</param>
    /// <param name="functionBody">The static expression representing the function body.</param>
    /// <param name="getFunctionApplicationRendering">Callback to get rendering metadata for function applications.</param>
    /// <param name="substituteEnvironmentPath">
    /// Optional callback to customize how references into the environment are rendered when they extend beyond
    /// declared parameter paths. The callback receives the remaining tail path and the already rendered text for the
    /// matched parameter prefix (e.g., "param_0"). It should return a replacement string to use, or <c>null</c> to
    /// fall back to the default rendering. Signature: <c>(IReadOnlyList&lt;int&gt; pathTail, string leafExpr) =&gt; string?</c>.
    /// </param>
    /// <param name="kernelApplicationPrefix">
    /// Prefix to use when rendering kernel applications (e.g., <c>"Pine_kernel"</c> or <c>"Pine_builtin"</c>).
    /// Defaults to <c>"Pine_kernel"</c>.
    /// </param>
    /// <returns>The full function definition text.</returns>
    public static string RenderNamedFunction(
        DeclQualifiedName functionName,
        StaticExpression<DeclQualifiedName> functionBody,
        Func<DeclQualifiedName, FunctionApplicationRendering> getFunctionApplicationRendering,
        Func<IReadOnlyList<int>, string, string?>? substituteEnvironmentPath,
        string kernelApplicationPrefix = "Pine_kernel")
    {
        var functionInterface =
            getFunctionApplicationRendering(functionName).FunctionInterface;

        var functionParameters = functionInterface.ParamsPaths;

        var headerText =
            (functionName + " " + string.Join(" ", functionParameters.Select(RenderParamRef))).Trim() + " =";

        string? RenderParamRefCombined(IReadOnlyList<int> path)
        {
            if (substituteEnvironmentPath is not null)
            {
                // Find longest tail handled by 'RenderParamRef'

                for (var tailStartIndex = 0; tailStartIndex < path.Count; tailStartIndex++)
                {
                    if (RenderParamRef(functionInterface)([.. path.SkipLast(tailStartIndex)]) is { } tailExpr)
                    {
                        if (substituteEnvironmentPath([.. path.TakeLast(tailStartIndex)], tailExpr) is { } substituted)
                        {
                            return substituted;
                        }
                        else
                        {
                            break;
                        }
                    }
                }
            }

            return RenderParamRef(functionInterface)(path);
        }

        return
            headerText +
            "\n" +
            RenderToString(
                functionBody,
                valueRenderer: val => RenderValueAsExpression(val, DefaultBlobRenderer, DefaultPineBlobRenderer),
                functionApplicationRenderer: getFunctionApplicationRendering,
                environmentPathReferenceRenderer: RenderParamRefCombined,
                indentString: "    ",
                indentLevel: 1,
                kernelApplicationPrefix: kernelApplicationPrefix);
    }

    /// <summary>
    /// Create a renderer that turns environment path references into parameter identifiers for a given function interface.
    /// Returns <c>null</c> for paths that are not parameters in the provided interface.
    /// </summary>
    /// <param name="functionInterface">The static function interface containing the parameter paths.</param>
    /// <returns>A function mapping int-paths to parameter identifier strings, or <c>null</c> when the path is not a parameter.</returns>
    public static Func<IReadOnlyList<int>, string?> RenderParamRef(StaticFunctionInterface functionInterface)
    {
        return
            path =>
            {
                if (functionInterface.ParamsPaths.Contains(path, IntPathEqualityComparer.Instance))
                {
                    return RenderParamRef(path);
                }

                return null;
            };
    }

    private static string RenderParamRef(IReadOnlyList<int> path)
    {
        return "param" + string.Concat(path.Select(i => "_" + i));
    }
}
