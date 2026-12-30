using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using Microsoft.CodeAnalysis.Text;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.DotNet;

/// <summary>
/// New C# formatter using a multi-pass convergence loop architecture.
/// Each pass formats the syntax tree, converts to text, re-parses, and compares
/// with the previous text. The loop stops when text is identical between passes
/// (convergence) or after a maximum number of iterations.
/// <para>
/// All methods are static and pure — no mutable instance state.
/// </para>
/// <para>
/// For the formatting specifications, see 'csharp-coding-guidelines.md'
/// </para>
/// </summary>
public static class FormatCSharpFile
{
    private const int MaxPasses = 10;

    private const int IndentSize = 4;

    internal const int MaximumLineLength = 120;

    /// <summary>Cached line-feed trivia token.</summary>
    private static readonly SyntaxTrivia s_lineFeed = SyntaxFactory.LineFeed;

    /// <summary>Cached single-space trivia token.</summary>
    private static readonly SyntaxTrivia s_space = SyntaxFactory.Space;

    private static readonly SyntaxTrivia[] s_indents = CreateIndents();

    private static readonly SyntaxTriviaList s_statementLineEnd = new(s_lineFeed);

    /// <summary>
    /// Carries indentation context through the formatting tree.
    /// <see cref="IndentLevel"/> is the logical nesting depth (0 for top-level).
    /// <see cref="EffectiveColumn"/> is the column where the node will appear on its output line.
    /// </summary>
    private readonly record struct FormatContext(int IndentLevel, int EffectiveColumn)
    {
        /// <summary>Creates a context from an indent level, defaulting effective column to indent × <see cref="IndentSize"/>.</summary>
        public static FormatContext FromIndent(int indent) =>
            new(indent, indent * IndentSize);

        /// <summary>Returns a new context with the indent level incremented by one.</summary>
        public FormatContext Indented() =>
            FromIndent(IndentLevel + 1);

        /// <summary>Returns a new context with the given effective column but the same indent level.</summary>
        public FormatContext WithColumn(int column) =>
            new(IndentLevel, column);
    }

    // ──────────────────────────────────────────────────────────
    // Public entry point
    // ──────────────────────────────────────────────────────────

    /// <summary>
    /// Describes a formatting cycle: the multi-pass formatter detected that the output
    /// after some pass matched a previous pass, meaning the formatter will never converge.
    /// </summary>
    /// <param name="CycleFirstString">
    /// The text that was first produced and later re-produced, closing the cycle.
    /// </param>
    /// <param name="CycleLastString">
    /// The text produced in the pass immediately before the cycle was detected
    /// (i.e. the last unique state before looping back to <see cref="CycleFirstString"/>).
    /// </param>
    public record CycleError(string CycleFirstString, string CycleLastString);

    /// <summary>
    /// Formats a syntax tree using multi-pass convergence until stable.
    /// Returns <c>Ok</c> when the formatting converges, or <c>Err</c> with a
    /// <see cref="CycleError"/> when a cycle is detected (any period).
    /// </summary>
    public static Result<CycleError, SyntaxTree> FormatSyntaxTree(SyntaxTree syntaxTree)
    {
        // Keep every state string seen so far to detect cycles of any length.
        var seenTexts = new HashSet<string>();
        var previousText = syntaxTree.GetRoot().ToFullString();
        seenTexts.Add(previousText);

        for (var pass = 0; pass < MaxPasses; pass++)
        {
            var formatted = FormatSinglePass(syntaxTree);
            var formattedText = formatted.GetRoot().ToFullString();

            if (formattedText == previousText)
                return formatted;

            // If we have seen this exact text in any earlier pass, we have a cycle.
            if (!seenTexts.Add(formattedText))
            {
                return
                    new CycleError(
                        CycleFirstString: formattedText,
                        CycleLastString: previousText);
            }

            previousText = formattedText;
            syntaxTree = formatted;
        }

        return
            new CycleError(
                CycleFirstString: syntaxTree.GetRoot().ToFullString(),
                CycleLastString: previousText);
    }

    /// <summary>Runs one formatting pass over the entire syntax tree.</summary>
    private static SyntaxTree FormatSinglePass(SyntaxTree syntaxTree)
    {
        var root = syntaxTree.GetRoot();
        var formattedRoot = FormatNode(root, 0);
        return syntaxTree.WithRootAndOptions(formattedRoot, syntaxTree.Options);
    }

    // ──────────────────────────────────────────────────────────
    // Helpers
    // ──────────────────────────────────────────────────────────

    /// <summary>Creates whitespace trivia for the given indentation level.</summary>
    private static SyntaxTrivia Indent(int level) =>
        level < s_indents.Length
        ?
        s_indents[Math.Max(0, level)]
        :
        SyntaxFactory.Whitespace(new string(' ', level * IndentSize));

    private static SyntaxTrivia[] CreateIndents()
    {
        var indents = new SyntaxTrivia[32];

        for (var level = 0; level < indents.Length; level++)
            indents[level] = SyntaxFactory.Whitespace(new string(' ', level * IndentSize));

        return indents;
    }

    /// <summary>Returns true if the trivia is an end-of-line token.</summary>
    private static bool IsLineBreak(SyntaxTrivia t) =>
        t.IsKind(SyntaxKind.EndOfLineTrivia);

    /// <summary>Returns true if the trivia is a whitespace token.</summary>
    private static bool IsWhitespace(SyntaxTrivia t) =>
        t.IsKind(SyntaxKind.WhitespaceTrivia);

    /// <summary>Returns true if the trivia is a comment (single-line or multi-line).</summary>
    private static bool IsComment(SyntaxTrivia t) =>
        t.IsKind(SyntaxKind.SingleLineCommentTrivia) || t.IsKind(SyntaxKind.MultiLineCommentTrivia);

    /// <summary>Returns true if the trivia text ends with a line break.</summary>
    private static bool EndsWithLineBreak(SyntaxTrivia trivia)
    {
        var text = trivia.ToFullString();
        return text.EndsWith('\n') || text.EndsWith('\r');
    }

    /// <summary>Returns true if the trivia is a preprocessor directive.</summary>
    private static bool IsDirectiveTrivia(SyntaxTrivia t) =>
        t.GetStructure() is DirectiveTriviaSyntax;

    /// <summary>Returns true if the trivia is a <c>#region</c> or <c>#endregion</c> directive.</summary>
    private static bool IsRegionDirective(SyntaxTrivia t) =>
        t.GetStructure() is RegionDirectiveTriviaSyntax or EndRegionDirectiveTriviaSyntax;

    /// <summary>
    /// Returns true when the trivia list contains a comment followed by a blank line
    /// (2+ line breaks before the next non-whitespace trivia or end of list).
    /// </summary>
    private static bool HasBlankLineAfterLastComment(SyntaxTriviaList trivia)
    {
        var lastCommentIdx = -1;

        for (var i = 0; i < trivia.Count; i++)
        {
            if (IsComment(trivia[i]))
                lastCommentIdx = i;
        }

        if (lastCommentIdx < 0)
            return false;

        var lineBreaksAfter = 0;

        for (var j = lastCommentIdx + 1; j < trivia.Count; j++)
        {
            if (IsLineBreak(trivia[j]))
                lineBreaksAfter++;

            else if (!IsWhitespace(trivia[j]))
                break;
        }

        return lineBreaksAfter >= 2;
    }

    /// <summary>
    /// Checks if the node's own text (excluding leading trivia, but including trailing)
    /// spans multiple lines. This avoids counting preceding comments as part of the node.
    /// </summary>
    private static bool SpansMultipleLines(SyntaxNode node)
    {
        var loc = node.GetLocation();

        if (loc != Location.None)
        {
            var span = loc.GetLineSpan();
            return span.EndLinePosition.Line > span.StartLinePosition.Line;
        }
        // Fallback for nodes not part of a SyntaxTree (e.g. modified via .With...())
        var text = node.ToFullString();

        var nl = text.IndexOf('\n');
        return nl >= 0 && nl < text.Length - 1;
    }

    /// <summary>Checks if the given text spans multiple lines.</summary>
    private static bool SpansMultipleLines(string text)
    {
        var nl = text.IndexOf('\n');
        return nl >= 0 && nl < text.Length - 1;
    }

    /// <summary>Returns the column length of the line where the node starts, or 0 if not available.</summary>
    private static int LineEndColumn(SyntaxNode node)
    {
        var loc = node.GetLocation();

        if (loc == Location.None)
            return 0;

        var lineSpan = loc.GetLineSpan();
        var src = node.SyntaxTree.GetText();
        return src.Lines[lineSpan.StartLinePosition.Line].ToString().TrimEnd().Length;
    }

    private static int TrailingDelimitersWidth(SyntaxNode node)
    {
        var last = node.GetLastToken();
        var end = last.Span.End;

        for (var next = last.GetNextToken();
            next.SpanStart == end && next.Kind() is
                SyntaxKind.CloseParenToken or SyntaxKind.CloseBracketToken or SyntaxKind.CommaToken or SyntaxKind.SemicolonToken;
            next = next.GetNextToken())
        {
            end = next.Span.End;
        }

        return end - last.Span.End;
    }

    /// <summary>Returns the start line number of the given token.</summary>
    private static int LineOf(SyntaxToken t) =>
        t.GetLocation().GetLineSpan().StartLinePosition.Line;

    /// <summary>Returns the start line number of the given node.</summary>
    private static int LineOf(SyntaxNode n) =>
        n.GetLocation().GetLineSpan().StartLinePosition.Line;

    /// <summary>Returns the end line number of the given node.</summary>
    private static int EndLineOf(SyntaxNode n) =>
        n.GetLocation().GetLineSpan().EndLinePosition.Line;

    /// <summary>
    /// True when the original node has a single-line block body like <c>{ }</c> or <c>{ return; }</c>.
    /// </summary>
    private static bool IsSingleLineBlock(BlockSyntax block)
    {
        var openLine = LineOf(block.OpenBraceToken);
        var closeLine = LineOf(block.CloseBraceToken);
        return openLine == closeLine;
    }

    /// <summary>
    /// Count consecutive EndOfLineTrivia in a trivia list.
    /// </summary>
    private static int CountLineBreaks(SyntaxTriviaList trivia)
    {
        var count = 0;

        foreach (var item in trivia)
        {
            if (IsLineBreak(item))
                count++;
        }

        return count;
    }

    private static bool HasLineBreak(SyntaxTriviaList trivia)
    {
        foreach (var item in trivia)
        {
            if (IsLineBreak(item))
                return true;
        }

        return false;
    }

    /// <summary>Counts line breaks after the last comment in a trivia list.</summary>
    private static int CountBreaksAfterLastComment(SyntaxTriviaList trivia)
    {
        var count = 0;
        var foundComment = false;

        for (var i = trivia.Count - 1; i >= 0; i--)
        {
            if (IsComment(trivia[i]))
            {
                foundComment = true;
                break;
            }

            if (IsLineBreak(trivia[i]))
                count++;
        }

        return foundComment ? count : 0;
    }

    /// <summary>Counts explicit line breaks after the last non-whitespace trivia item.</summary>
    private static int CountBreaksAfterLastNonWhitespaceTrivia(SyntaxTriviaList trivia)
    {
        var lastNonWhitespaceIndex = -1;

        for (var i = 0; i < trivia.Count; i++)
        {
            if (!IsWhitespace(trivia[i]) && !IsLineBreak(trivia[i]))
                lastNonWhitespaceIndex = i;
        }

        if (lastNonWhitespaceIndex < 0)
            return 0;

        var count = 0;

        for (var i = lastNonWhitespaceIndex + 1; i < trivia.Count; i++)
        {
            if (IsLineBreak(trivia[i]))
                count++;
        }

        return count;
    }

    /// <summary>Counts explicit line breaks before the first non-whitespace trivia item.</summary>
    private static int CountLeadingBreaksBeforeFirstContent(SyntaxTriviaList trivia)
    {
        var count = 0;

        foreach (var t in trivia)
        {
            if (IsLineBreak(t))
                count++;

            else if (!IsWhitespace(t))
                break;
        }

        return count;
    }

    /// <summary>
    /// Rebuild leading trivia: preserve all comments/structured trivia, 
    /// replace whitespace with correct indent, ensure correct number of leading line breaks.
    /// </summary>
    private static SyntaxTriviaList RebuildLeading(SyntaxTriviaList orig, int indent, int? tokenIndent = null)
    {
        if (orig.Count is 0 || orig.Count is 1 && IsWhitespace(orig[0]))
            return new SyntaxTriviaList(Indent(tokenIndent ?? indent));

        var r = new List<SyntaxTrivia>(orig.Count + 1);
        var atLineStart = true;
        var originalIndentOnCurrentLine = 0;

        foreach (var t in orig)
        {
            if (IsLineBreak(t))
            {
                r.Add(s_lineFeed);
                atLineStart = true;
                originalIndentOnCurrentLine = 0;
            }
            else if (IsWhitespace(t))
            {
                // skip — we re-add indent as needed
                if (atLineStart)
                    originalIndentOnCurrentLine += t.FullSpan.Length;
            }
            else if (t.IsKind(SyntaxKind.DisabledTextTrivia))
            {
                r.Add(t);
                atLineStart = EndsWithLineBreak(t);
                originalIndentOnCurrentLine = 0;
            }
            else if (t.HasStructure)
            {
                // Structured trivia (doc comments, preprocessor directives)
                // They contain their own internal newlines.
                // Preprocessor directives stay at column 0, except region directives
                // which are indented to match their scope.
                if (atLineStart && (!IsDirectiveTrivia(t) || IsRegionDirective(t)))
                    r.Add(Indent(indent));

                r.Add(t);
                // Structured trivia like doc comments end with a newline internally,
                // so the next token starts at beginning of line
                atLineStart = true;
                originalIndentOnCurrentLine = 0;
            }
            else
            {
                // non-whitespace: single-line comment, etc.
                if (atLineStart)
                    r.Add(Indent(indent));

                r.Add(
                    atLineStart
                    ?
                    ShiftMultiLineCommentPreservingRelativeIndent(
                        t,
                        originalIndentOnCurrentLine,
                        indent * IndentSize)
                    :
                    t);

                atLineStart = false;
                originalIndentOnCurrentLine = 0;
            }
        }

        // Final indent for the token itself
        if (atLineStart)
            r.Add(Indent(tokenIndent ?? indent));

        return [.. r];
    }

    /// <summary>
    /// Shifts the internal lines of a multi-line comment by the same amount as the
    /// comment's outer indentation changed, preserving relative indentation within
    /// the comment body.
    /// </summary>
    private static SyntaxTrivia ShiftMultiLineCommentPreservingRelativeIndent(
        SyntaxTrivia trivia,
        int originalIndent,
        int targetIndent)
    {
        if (!trivia.IsKind(SyntaxKind.MultiLineCommentTrivia))
            return trivia;

        var delta = targetIndent - originalIndent;

        if (delta is 0)
            return trivia;

        var text = trivia.ToFullString();

        if (!text.Contains('\n'))
            return trivia;

        var lines = text.Split('\n');

        if (lines.Length <= 1)
            return trivia;

        var sb = new System.Text.StringBuilder();
        sb.Append(lines[0]);

        for (var i = 1; i < lines.Length; i++)
        {
            sb.Append('\n');

            if (delta > 0)
                sb.Append(' ', delta).Append(lines[i]);

            else
            {
                var stripCount = Math.Min(-delta, lines[i].TakeWhile(c => c is ' ').Count());
                sb.Append(lines[i][stripCount..]);
            }
        }

        return SyntaxFactory.Comment(sb.ToString());
    }

    /// <summary>
    /// Build leading trivia with at least <paramref name="minBreaks"/> line breaks,
    /// preserving any comments from the original trivia.
    /// </summary>
    private static SyntaxTriviaList EnsureLeadingBreaks(SyntaxTriviaList orig, int minBreaks, int indent)
    {
        // Collect all non-whitespace trivia (comments, preprocessor, etc.) together
        // with their original indentation so multiline comments can move as a unit.
        var preserved = new List<(SyntaxTrivia Trivia, int OriginalIndent)>();
        var atLineStart = true;
        var originalIndent = 0;

        foreach (var t in orig)
        {
            if (IsLineBreak(t))
            {
                atLineStart = true;
                originalIndent = 0;
            }
            else if (IsWhitespace(t))
            {
                if (atLineStart)
                    originalIndent += t.ToFullString().Length;
            }
            else
            {
                preserved.Add((t, originalIndent));
                atLineStart = t.HasStructure;
                originalIndent = 0;
            }
        }

        var r = new List<SyntaxTrivia>();

        for (var i = 0; i < minBreaks; i++)
        {
            r.Add(s_lineFeed);
        }

        foreach (var (t, originalTriviaIndent) in preserved)
        {
            // Preprocessor directives stay at column 0, except region directives
            // which are indented to match their scope.
            if ((!IsDirectiveTrivia(t) || IsRegionDirective(t)) && !t.IsKind(SyntaxKind.DisabledTextTrivia))
                r.Add(Indent(indent));

            r.Add(
                ShiftMultiLineCommentPreservingRelativeIndent(
                    t,
                    originalTriviaIndent,
                    indent * IndentSize));
            // Doc comments include their own trailing newline; others need one
            if (!t.HasStructure && !EndsWithLineBreak(t))
                r.Add(s_lineFeed);
        }

        if (preserved.Count > 0 && IsDirectiveTrivia(preserved[^1].Trivia))
        {
            r.Add(s_lineFeed);
        }

        r.Add(Indent(indent));
        return [.. r];
    }

    /// <summary>
    /// Rebuilds leading trivia preserving the blank-line distribution around any
    /// comments or directives present in <paramref name="orig"/>. Each "gap" of
    /// consecutive line breaks (between the previous token and the first comment,
    /// between adjacent comments, and after the last comment) is preserved with
    /// a minimum of 1 line break. Each comment is emitted at
    /// <paramref name="indent"/>. The result lands at the given indent ready
    /// for the next token.
    /// </summary>
    /// <remarks>
    /// Unlike <see cref="EnsureLeadingBreaks"/>, this helper does not collapse
    /// all leading line breaks before the first comment — it preserves the
    /// position of blank lines around each comment so that, for example, a
    /// comment that originally had a blank line after it keeps that blank line
    /// after formatting instead of having all blanks moved before it.
    /// </remarks>
    private static SyntaxTriviaList RebuildLeadingTriviaPreservingBlanks(
        SyntaxTriviaList orig, int extraFirstGapBreaks, int indent)
    {
        var gaps = new List<int>();
        var preserved = new List<SyntaxTrivia>();
        var preservedIndents = new List<int>();
        var currentBreaks = 0;
        var atLineStart = true;
        var originalIndent = 0;

        foreach (var t in orig)
        {
            if (IsLineBreak(t))
            {
                currentBreaks++;
                atLineStart = true;
                originalIndent = 0;
            }
            else if (IsWhitespace(t))
            {
                if (atLineStart)
                    originalIndent += t.ToFullString().Length;
            }
            else
            {
                gaps.Add(currentBreaks);
                preserved.Add(t);
                preservedIndents.Add(originalIndent);
                currentBreaks = 0;
                atLineStart = t.HasStructure;
                originalIndent = 0;
            }
        }

        var trailingGap = currentBreaks;
        var r = new List<SyntaxTrivia>();

        if (preserved.Count is 0)
        {
            // No preserved items: emit at least one line break + indent.
            // Preserve the original blank-line count from the combined gap.
            var n = Math.Max(1, extraFirstGapBreaks + trailingGap);

            for (var k = 0; k < n; k++)
            {
                r.Add(s_lineFeed);
            }

            r.Add(Indent(indent));
            return [.. r];
        }

        // Combine the (stripped) separator trailing breaks into the first gap
        // so the visual gap before the first comment is preserved.
        gaps[0] += extraFirstGapBreaks;

        for (var k = 0; k < preserved.Count; k++)
        {
            var lineBreaksToEmit =
                k is 0
                ?
                Math.Max(1, gaps[k])
                :
                !preserved[k - 1].HasStructure
                ?
                Math.Max(0, Math.Max(1, gaps[k]) - 1)
                :
                EndsWithLineBreak(preserved[k - 1])
                ?
                gaps[k]
                :
                Math.Max(1, gaps[k]);

            for (var j = 0; j < lineBreaksToEmit; j++)
            {
                r.Add(s_lineFeed);
            }

            var t = preserved[k];

            // Preprocessor directives stay at column 0, except region directives
            // which are indented to match their scope.
            if (!IsDirectiveTrivia(t) || IsRegionDirective(t))
                r.Add(Indent(indent));

            r.Add(
                ShiftMultiLineCommentPreservingRelativeIndent(
                    t,
                    preservedIndents[k],
                    indent * IndentSize));

            // Doc comments include their own trailing newline; others need one
            if (!t.HasStructure)
                r.Add(s_lineFeed);
        }

        // Account for the line break emitted by unstructured trivia or by the
        // final-directive handling below.
        var finalGap =
            IsDirectiveTrivia(preserved[^1])
            ?
            Math.Max(0, Math.Max(1, trailingGap) - 1)
            :
            !preserved[^1].HasStructure
            ?
            Math.Max(0, Math.Max(1, trailingGap) - 1)
            :
            EndsWithLineBreak(preserved[^1])
            ?
            trailingGap
            :
            Math.Max(1, trailingGap);

        for (var j = 0; j < finalGap; j++)
        {
            r.Add(s_lineFeed);
        }

        if (IsDirectiveTrivia(preserved[^1]))
        {
            // Match EnsureLeadingBreaks: directives get an extra trailing newline.
            r.Add(s_lineFeed);
        }

        r.Add(Indent(indent));
        return [.. r];
    }

    /// <summary>
    /// Removes whitespace and line-break trivia from a trivia list,
    /// but preserves line breaks that follow single-line comments (they are required).
    /// </summary>
    private static SyntaxTriviaList StripWhitespace(SyntaxTriviaList trivia)
    {
        List<SyntaxTrivia>? kept = null;
        var lastWasComment = false;

        foreach (var t in trivia)
        {
            if (IsLineBreak(t))
            {
                if (lastWasComment)
                    (kept ??= new(trivia.Count)).Add(t);

                lastWasComment = false;
            }
            else if (IsWhitespace(t))
            {
                lastWasComment = false;
            }
            else
            {
                (kept ??= new(trivia.Count)).Add(t);
                lastWasComment = t.IsKind(SyntaxKind.SingleLineCommentTrivia);
            }
        }

        return kept is null ? default : [.. kept];
    }

    /// <summary>
    /// Given a trivia list (typically from <see cref="StripWhitespace"/>), ensures a space
    /// exists before each comment and strips trailing line breaks so that the next token's
    /// leading trivia provides the break.
    /// </summary>
    private static SyntaxTriviaList EnsureSpaceBeforeComments(SyntaxTriviaList stripped)
    {
        var hasComment = false;

        foreach (var t in stripped)
        {
            if (IsComment(t))
            {
                hasComment = true;
                break;
            }
        }

        if (!hasComment)
            return stripped;

        var adjusted = new List<SyntaxTrivia>();

        foreach (var t in stripped)
        {
            if (IsComment(t))
                adjusted.Add(s_space);

            if (!IsLineBreak(t))
                adjusted.Add(t);
        }

        return [.. adjusted];
    }

    private static SyntaxToken FormatComma(SyntaxToken original) =>
        SyntaxFactory.Token(SyntaxKind.CommaToken)
        .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(original.TrailingTrivia)));

    // A comma cannot be moved onto a line ending in a // comment. Keep
    // comments and directives between the preceding element and comma too.
    private static bool NeedsLeadingComma(SyntaxToken comma) =>
        comma.LeadingTrivia.Any(t => !IsWhitespace(t) && !IsLineBreak(t)) ||
        comma.GetPreviousToken().TrailingTrivia.Any(SyntaxKind.SingleLineCommentTrivia);

    private static bool FollowsLeadingComma(SyntaxToken comma, SyntaxNode element) =>
        LineOf(comma) == LineOf(element) && NeedsLeadingComma(comma);

    private static void SetRowItem<T>(
        SyntaxNodeOrToken[] items,
        SeparatedSyntaxList<T> original,
        int index,
        T item,
        int indent)
        where T : SyntaxNode
    {
        items[2 * index] = item;

        if (index >= original.SeparatorCount)
            return;

        var comma = original.GetSeparator(index);
        var formatted = FormatComma(comma);

        if (NeedsLeadingComma(comma))
        {
            formatted =
                formatted.WithLeadingTrivia(RebuildLeadingTriviaPreservingBlanks(comma.LeadingTrivia, 0, indent));
        }

        items[2 * index + 1] = formatted;
    }

    private static SyntaxNodeOrToken[] SeparatedItems(int count, bool trailingComma = false) =>
        count is 0 ? [] : new SyntaxNodeOrToken[2 * count - (trailingComma ? 0 : 1)];

    private static void SetSeparatedItem<T>(
        SyntaxNodeOrToken[] items,
        SeparatedSyntaxList<T> original,
        int index,
        T item)
        where T : SyntaxNode
    {
        items[2 * index] = item;

        if (index + 1 < original.Count)
            items[2 * index + 1] = FormatComma(original.GetSeparator(index));
    }

    private static ReadOnlySpan<char> FirstLine(ReadOnlySpan<char> text)
    {
        var end = text.IndexOf('\n');
        return end < 0 ? text : text[..end];
    }


    // ──────────────────────────────────────────────────────────
    // Main dispatch
    // ──────────────────────────────────────────────────────────

    /// <summary>Dispatches a syntax node to the appropriate formatting method.</summary>
    private static SyntaxNode FormatNode(SyntaxNode node, int indent) =>
        FormatNode(node, FormatContext.FromIndent(indent));

    /// <summary>
    /// Dispatches a syntax node to the appropriate formatting method.
    /// <see cref="FormatContext.EffectiveColumn"/> is the column where the node will appear
    /// on its output line. This is used for accurate line-length checks that do not
    /// rely on the (possibly stale) original source position.
    /// </summary>
    private static SyntaxNode FormatNode(SyntaxNode node, FormatContext ctx)
    {
        return
            node switch
            {
                CompilationUnitSyntax n => FormatCompilationUnit(n, ctx.IndentLevel),

                // Declarations
                FileScopedNamespaceDeclarationSyntax n => FormatFileScopedNamespace(n, ctx),
                NamespaceDeclarationSyntax n => FormatNamespaceDeclaration(n, ctx),
                ClassDeclarationSyntax n => FormatTypeDeclaration(n, ctx),
                StructDeclarationSyntax n => FormatTypeDeclaration(n, ctx),
                RecordDeclarationSyntax n => FormatTypeDeclaration(n, ctx),
                InterfaceDeclarationSyntax n => FormatTypeDeclaration(n, ctx),
                EnumDeclarationSyntax n => FormatEnumDeclaration(n, ctx),
                DelegateDeclarationSyntax => node,
                MethodDeclarationSyntax n => FormatMethodDeclaration(n, ctx),
                ConstructorDeclarationSyntax n => FormatConstructorDeclaration(n, ctx),
                DestructorDeclarationSyntax => node,
                OperatorDeclarationSyntax => node,
                ConversionOperatorDeclarationSyntax => node,
                PropertyDeclarationSyntax n => FormatPropertyDeclaration(n, ctx),
                IndexerDeclarationSyntax => node,
                EventDeclarationSyntax => node,
                EventFieldDeclarationSyntax => node,
                FieldDeclarationSyntax n => FormatFieldDeclaration(n, ctx),
                LocalFunctionStatementSyntax n => FormatLocalFunctionStatement(n, ctx),

                // Statements
                BlockSyntax n => FormatBlock(n, ctx),
                LocalDeclarationStatementSyntax n => FormatLocalDeclarationStatement(n, ctx),
                ExpressionStatementSyntax n => FormatExpressionStatement(n, ctx),
                ReturnStatementSyntax n => FormatReturnStatement(n, ctx),
                IfStatementSyntax n => FormatIfStatement(n, ctx),
                ElseClauseSyntax n => FormatElseClause(n, ctx),
                WhileStatementSyntax n => FormatWhileStatement(n, ctx),
                ForStatementSyntax n => FormatForStatement(n, ctx),
                ForEachStatementSyntax n => FormatForEachStatement(n, ctx),
                ForEachVariableStatementSyntax n => FormatForEachVariableStatement(n, ctx),
                DoStatementSyntax n => FormatDoStatement(n, ctx),
                SwitchStatementSyntax n => FormatSwitchStatement(n, ctx),
                TryStatementSyntax n => FormatTryStatement(n, ctx),
                ThrowStatementSyntax n => FormatThrowStatement(n, ctx),
                UsingStatementSyntax n => FormatUsingStatement(n, ctx),
                LockStatementSyntax n => FormatLockStatement(n, ctx),
                BreakStatementSyntax => node,
                ContinueStatementSyntax => node,
                YieldStatementSyntax => node,
                EmptyStatementSyntax => node,

                LabeledStatementSyntax n => FormatLabeledStatement(n, ctx),

                GotoStatementSyntax => node,
                CheckedStatementSyntax => node,
                UnsafeStatementSyntax => node,
                FixedStatementSyntax n => FormatFixedStatement(n, ctx),
                GlobalStatementSyntax n => FormatGlobalStatement(n, ctx),

                // Expressions
                InvocationExpressionSyntax n => FormatInvocationExpression(n, ctx),
                ObjectCreationExpressionSyntax n => FormatObjectCreationExpression(n, ctx),
                ImplicitObjectCreationExpressionSyntax n => FormatImplicitObjectCreationExpression(n, ctx),
                ImplicitArrayCreationExpressionSyntax n => FormatImplicitArrayCreationExpression(n, ctx),
                ArrayCreationExpressionSyntax n => FormatArrayCreationExpression(n, ctx),
                AnonymousObjectCreationExpressionSyntax n => FormatAnonymousObjectCreationExpression(n, ctx),
                MemberAccessExpressionSyntax n => FormatMemberAccessExpression(n, ctx),
                ConditionalExpressionSyntax n => FormatConditionalExpression(n, ctx),
                SwitchExpressionSyntax n => FormatSwitchExpression(n, ctx),
                CollectionExpressionSyntax n => FormatCollectionExpression(n, ctx),
                InitializerExpressionSyntax n => FormatInitializerExpression(n, ctx),
                AssignmentExpressionSyntax n => FormatAssignmentExpression(n, ctx),
                ParenthesizedLambdaExpressionSyntax n => FormatParenthesizedLambdaExpression(n, ctx),
                SimpleLambdaExpressionSyntax n => FormatSimpleLambdaExpression(n, ctx),
                AnonymousMethodExpressionSyntax n => FormatAnonymousMethodExpression(n, ctx),
                BinaryExpressionSyntax n => FormatBinaryExpression(n, ctx),
                IsPatternExpressionSyntax n => FormatIsPatternExpression(n, ctx),
                PrefixUnaryExpressionSyntax n => n.WithOperand((ExpressionSyntax)FormatNode(n.Operand, ctx)),

                WithExpressionSyntax n => FormatWithExpression(n, ctx),

                ThrowExpressionSyntax n => FormatThrowExpression(n, ctx),

                ParenthesizedExpressionSyntax n =>
                n.WithExpression(
                    (ExpressionSyntax)FormatNode(n.Expression, ctx.WithColumn(ctx.EffectiveColumn + 1))),

                ConditionalAccessExpressionSyntax n => FormatConditionalAccessExpression(n, ctx),

                CastExpressionSyntax n => FormatCastExpression(n, ctx),
                AwaitExpressionSyntax n => n.WithExpression((ExpressionSyntax)FormatNode(n.Expression, ctx)),

                // Argument/Parameter lists
                ArgumentListSyntax n => FormatArgumentList(n, ctx),
                BracketedArgumentListSyntax => node,
                ParameterListSyntax n => FormatParameterList(n, ctx),
                BracketedParameterListSyntax => node,
                TypeParameterListSyntax => node,

                // Arrow expression and equals value
                ArrowExpressionClauseSyntax n => FormatArrowExpressionClause(n, ctx),
                EqualsValueClauseSyntax n => FormatEqualsValueClause(n, ctx),

                // Switch parts
                SwitchExpressionArmSyntax n => FormatSwitchExpressionArm(n, ctx),
                SwitchSectionSyntax n => FormatSwitchSection(n, ctx),

                // Patterns
                BinaryPatternSyntax n => FormatBinaryPattern(n, ctx),

                // Catch/finally
                CatchClauseSyntax n => FormatCatchClause(n, ctx),
                FinallyClauseSyntax n => FormatFinallyClause(n, ctx),

                // Tuples
                TupleExpressionSyntax n => FormatTupleExpression(n, ctx),

                // Using directives
                UsingDirectiveSyntax => node,

                // Leaf types — return as-is
                PredefinedTypeSyntax or IdentifierNameSyntax or GenericNameSyntax or
                QualifiedNameSyntax or AliasQualifiedNameSyntax or NullableTypeSyntax or
                ArrayTypeSyntax or TupleTypeSyntax or PointerTypeSyntax or RefTypeSyntax or
                OmittedTypeArgumentSyntax or FunctionPointerTypeSyntax or ScopedTypeSyntax or
                LiteralExpressionSyntax or ThisExpressionSyntax or BaseExpressionSyntax or
                DefaultExpressionSyntax or TypeOfExpressionSyntax or SizeOfExpressionSyntax or
                InterpolatedStringExpressionSyntax or ElementAccessExpressionSyntax or
                StackAllocArrayCreationExpressionSyntax or ImplicitStackAllocArrayCreationExpressionSyntax or
                RefExpressionSyntax or DeclarationExpressionSyntax or
                CheckedExpressionSyntax or MakeRefExpressionSyntax or
                RefTypeExpressionSyntax or RefValueExpressionSyntax or PostfixUnaryExpressionSyntax or
                RangeExpressionSyntax or
                QueryExpressionSyntax or OmittedArraySizeExpressionSyntax or
                BaseObjectCreationExpressionSyntax or
                ConstantPatternSyntax or DeclarationPatternSyntax or DiscardPatternSyntax or
                RecursivePatternSyntax or VarPatternSyntax or TypePatternSyntax or
                RelationalPatternSyntax or UnaryPatternSyntax or
                ParenthesizedPatternSyntax or ListPatternSyntax or SlicePatternSyntax or
                WhenClauseSyntax or CatchDeclarationSyntax or CatchFilterClauseSyntax or
                ArgumentSyntax or ParameterSyntax or TypeParameterSyntax or TypeArgumentListSyntax or
                AttributeListSyntax or AttributeArgumentListSyntax or BaseListSyntax or
                SimpleBaseTypeSyntax or PrimaryConstructorBaseTypeSyntax or
                TypeParameterConstraintClauseSyntax or
                CaseSwitchLabelSyntax or CasePatternSwitchLabelSyntax or DefaultSwitchLabelSyntax or
                VariableDeclarationSyntax or VariableDeclaratorSyntax or
                AccessorListSyntax or AccessorDeclarationSyntax or
                ExpressionElementSyntax or SpreadElementSyntax or
                InterpolationSyntax or IncompleteMemberSyntax or ExternAliasDirectiveSyntax or
                ConstructorInitializerSyntax or ImplicitElementAccessSyntax =>
                node,

                // Require an explicit branch for each variant
                _ =>
                throw new NotImplementedException(
                    $"Formatting not implemented for node type: {node.GetType().Name}")
            };
    }

    // ──────────────────────────────────────────────────────────
    // Compilation Unit
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a compilation unit, including usings and top-level members.</summary>
    public static CompilationUnitSyntax FormatCompilationUnit(CompilationUnitSyntax node, int indent)
    {
        var ctx = FormatContext.FromIndent(indent);
        var usings = FormatUsingDirectives(node.Usings);
        var members = FormatMemberList(node.Members, ctx);

        // Ensure blank line between usings and first member
        // The last using has empty trailing trivia, so we need 2 linebreaks:
        // one for the newline after the using, and one for the blank line.
        if (usings.Count > 0 && members.Count > 0)
        {
            var first = members[0];
            var leading = first.GetLeadingTrivia();

            var extraLeadingBreaks =
                Math.Max(0, 2 - CountLeadingBreaksBeforeFirstContent(leading));

            members =
                members.Replace(
                    first,
                    first.WithLeadingTrivia(
                        RebuildLeadingTriviaPreservingBlanks(
                            leading,
                            extraLeadingBreaks,
                            indent)));
        }

        // Ensure file ends with exactly one newline
        if (members.Count > 0)
        {
            var last = members.Last();
            var lastComments = StripWhitespace(last.GetTrailingTrivia());

            if (lastComments.Any(IsComment))
            {
                // Preserve trailing comments, ending with a single newline
                members =
                    members.Replace(
                        last,
                        last.WithTrailingTrivia(EnsureSpaceBeforeComments(lastComments).Add(s_lineFeed)));
            }
            else
            {
                members = members.Replace(last, last.WithTrailingTrivia(s_lineFeed));
            }
        }
        else if (usings.Count > 0)
        {
            var last = usings.Last();
            usings = usings.Replace(last, last.WithTrailingTrivia(s_lineFeed));
        }

        return node.WithUsings(usings).WithMembers(members);
    }

    // ──────────────────────────────────────────────────────────
    // Using Directives
    // ──────────────────────────────────────────────────────────

    /// <summary>Sorts and groups using directives by kind (regular, alias, static).</summary>
    private static SyntaxList<UsingDirectiveSyntax> FormatUsingDirectives(SyntaxList<UsingDirectiveSyntax> usings)
    {
        if (usings.Count is 0)
            return usings;

        var regular = new List<UsingDirectiveSyntax>();
        var statics = new List<UsingDirectiveSyntax>();
        var aliases = new List<UsingDirectiveSyntax>();

        foreach (var u in usings)
        {
            if (u.Alias is not null)
                aliases.Add(u);

            else if (u.StaticKeyword != default)
                statics.Add(u);

            else
                regular.Add(u);
        }

        regular = [.. regular.OrderBy(u => u.Name?.ToString() ?? "", StringComparer.OrdinalIgnoreCase)];
        statics = [.. statics.OrderBy(u => u.Name?.ToString() ?? "", StringComparer.OrdinalIgnoreCase)];

        var result = new List<UsingDirectiveSyntax>();

        void AddGroup(List<UsingDirectiveSyntax> group)
        {
            if (group.Count is 0)
                return;

            for (var i = 0; i < group.Count; i++)
            {
                var u = group[i];

                // Preserve any comments from the original leading trivia
                // (skip line breaks — they are re-added by the leading break logic below)
                var origComments =
                    StripWhitespace(u.GetLeadingTrivia())
                    .Where(t => !IsLineBreak(t)).ToList();

                if (result.Count is 0 && i is 0)
                {
                    // First using overall: preserve the file-level leading trivia
                    u = u.WithLeadingTrivia(usings[0].GetLeadingTrivia());
                }
                else if (i is 0)
                {
                    // First of a subsequent group: blank line before group
                    var leading = new List<SyntaxTrivia> { s_lineFeed, s_lineFeed };

                    foreach (var c in origComments)
                    {
                        leading.Add(c);

                        if (!c.HasStructure)
                            leading.Add(s_lineFeed);
                    }

                    // Preserve blank line between last comment and the using directive
                    if (origComments.Count > 0)
                    {
                        var breaksAfterLastComment = CountBreaksAfterLastComment(u.GetLeadingTrivia());

                        if (breaksAfterLastComment >= 2)
                            leading.Add(s_lineFeed);
                    }

                    u = u.WithLeadingTrivia(new SyntaxTriviaList(leading));
                }
                else
                {
                    // Subsequent usings within a group.
                    // Preserve blank lines from the original source.
                    var prevTrailingBreaks = CountLineBreaks(group[i - 1].GetTrailingTrivia());
                    var currLeadingBreaks = CountLineBreaks(u.GetLeadingTrivia());
                    var totalOrigBreaks = prevTrailingBreaks + currLeadingBreaks;

                    var leadingBreaks = totalOrigBreaks >= 2 ? 2 : 1;
                    var leading = new List<SyntaxTrivia>();

                    for (var j = 0; j < leadingBreaks; j++)
                    {
                        leading.Add(s_lineFeed);
                    }

                    foreach (var c in origComments)
                    {
                        leading.Add(c);

                        if (!c.HasStructure)
                            leading.Add(s_lineFeed);
                    }

                    u = u.WithLeadingTrivia(new SyntaxTriviaList(leading));
                }

                u = u.WithTrailingTrivia();
                result.Add(u);
            }
        }

        AddGroup(regular);
        AddGroup(aliases);
        AddGroup(statics);

        return SyntaxFactory.List(result);
    }

    // ──────────────────────────────────────────────────────────
    // Member list formatting
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a list of member declarations with correct spacing and indentation.</summary>
    private static SyntaxList<MemberDeclarationSyntax> FormatMemberList(
        SyntaxList<MemberDeclarationSyntax> members,
        FormatContext ctx)
    {
        if (members.Count is 0)
            return members;

        var result = new List<MemberDeclarationSyntax>();

        for (var i = 0; i < members.Count; i++)
        {
            var orig = members[i];
            var fmt = (MemberDeclarationSyntax)FormatNode(orig, ctx);

            if (i > 0)
            {
                var prev = members[i - 1];
                var needsOneBlank = NeedsOneBlankLine(prev, orig);
                // The previous member already has a trailing \n.
                // So for 1 blank line we need 1 more \n in the leading trivia.
                var minLeadingBreaks = needsOneBlank ? 1 : 0;

                // If the previous member's last token has a region directive in its
                // leading trivia, that directive's internal newline already provides
                // one break of separation, so reduce the required leading breaks.
                if (minLeadingBreaks > 0 && result[^1].GetLastToken().LeadingTrivia.Any(IsRegionDirective))
                    minLeadingBreaks--;

                var leading = fmt.GetLeadingTrivia();
                // Count existing leading line breaks (not including prev member's trailing)
                var existingBreaks = CountLineBreaks(leading);

                if (existingBreaks < minLeadingBreaks)
                    fmt = fmt.WithLeadingTrivia(EnsureLeadingBreaks(leading, minLeadingBreaks, ctx.IndentLevel));

                else
                    fmt = fmt.WithLeadingTrivia(RebuildLeading(leading, ctx.IndentLevel));
            }
            else
            {
                fmt = fmt.WithLeadingTrivia(RebuildLeading(fmt.GetLeadingTrivia(), ctx.IndentLevel));
            }

            var trailingComments = StripWhitespace(fmt.GetTrailingTrivia());
            var trailingList = new List<SyntaxTrivia>();

            foreach (var c in trailingComments)
            {
                if (IsComment(c))
                {
                    trailingList.Add(s_space);
                    trailingList.Add(c);
                }
            }

            trailingList.Add(s_lineFeed);
            fmt = fmt.WithTrailingTrivia(new SyntaxTriviaList(trailingList));
            result.Add(fmt);
        }

        return SyntaxFactory.List(result);
    }

    /// <summary>Determines if one blank line is needed between two adjacent members.</summary>
    private static bool NeedsOneBlankLine(MemberDeclarationSyntax prev, MemberDeclarationSyntax current)
    {
        // In script mode, consecutive single-line statements may be parsed as a mix
        // of GlobalStatementSyntax and FieldDeclarationSyntax. Don't insert blank
        // lines between them when neither spans multiple lines.
        if (prev is GlobalStatementSyntax && !SpansMultipleLines(prev) &&
            current is FieldDeclarationSyntax && !SpansMultipleLines(current))
        {
            return false;
        }

        if (prev is FieldDeclarationSyntax && !SpansMultipleLines(prev) &&
            current is GlobalStatementSyntax && !SpansMultipleLines(current))
        {
            return false;
        }

        if (current is
            BaseTypeDeclarationSyntax or MethodDeclarationSyntax or
            ConstructorDeclarationSyntax or PropertyDeclarationSyntax or
            EventDeclarationSyntax or IndexerDeclarationSyntax or
            OperatorDeclarationSyntax or ConversionOperatorDeclarationSyntax or
            DelegateDeclarationSyntax or EnumDeclarationSyntax or DestructorDeclarationSyntax or
            FieldDeclarationSyntax)
        {
            return true;
        }

        if (prev is
            BaseTypeDeclarationSyntax or MethodDeclarationSyntax or
            ConstructorDeclarationSyntax or PropertyDeclarationSyntax or
            EventDeclarationSyntax or IndexerDeclarationSyntax or
            OperatorDeclarationSyntax or ConversionOperatorDeclarationSyntax or
            DelegateDeclarationSyntax or EnumDeclarationSyntax or DestructorDeclarationSyntax or
            FieldDeclarationSyntax)
        {
            return true;
        }
        // Global statements: check if either spans multiple lines
        if (prev is GlobalStatementSyntax && SpansMultipleLines(prev))
            return true;

        if (current is GlobalStatementSyntax && SpansMultipleLines(current))
            return true;

        return false;
    }

    // ──────────────────────────────────────────────────────────
    // Namespace
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a file-scoped namespace declaration and its members.</summary>
    private static FileScopedNamespaceDeclarationSyntax FormatFileScopedNamespace(
        FileScopedNamespaceDeclarationSyntax node,
        FormatContext ctx)
    {
        var members = FormatMemberList(node.Members, ctx);
        var usings = FormatUsingDirectives(node.Usings);

        // Ensure blank line between usings and first member (matches CompilationUnit behavior)
        if (usings.Count > 0 && members.Count > 0)
        {
            var first = members[0];
            var leading = first.GetLeadingTrivia();

            var extraLeadingBreaks =
                Math.Max(0, 2 - CountLeadingBreaksBeforeFirstContent(leading));

            members =
                members.Replace(
                    first,
                    first.WithLeadingTrivia(
                        RebuildLeadingTriviaPreservingBlanks(
                            leading,
                            extraLeadingBreaks,
                            ctx.IndentLevel)));
        }
        else if (members.Count > 0)
        {
            var first = members[0];
            var leading = first.GetLeadingTrivia();
            var existingBreaks = CountLineBreaks(leading);

            // Only add breaks if FormatMemberList didn't already provide enough
            if (existingBreaks < 1)
            {
                members =
                    members.Replace(
                        first,
                        first.WithLeadingTrivia(
                            EnsureLeadingBreaks(leading, 1, ctx.IndentLevel)));
            }
        }

        return node.WithUsings(usings).WithMembers(members);
    }

    /// <summary>Formats a braced namespace declaration and its members.</summary>
    private static NamespaceDeclarationSyntax FormatNamespaceDeclaration(
        NamespaceDeclarationSyntax node,
        FormatContext ctx)
    {
        var members = FormatMemberList(node.Members, ctx.Indented());
        var usings = FormatUsingDirectives(node.Usings);
        var open = FormatOpenBrace(node.OpenBraceToken, ctx);

        var close =
            node.CloseBraceToken
            .WithLeadingTrivia(Indent(ctx.IndentLevel)).WithTrailingTrivia();

        return
            node.WithUsings(usings).WithMembers(members)
            .WithOpenBraceToken(open).WithCloseBraceToken(close);
    }

    // ──────────────────────────────────────────────────────────
    // Type Declaration
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a class, struct, record, or interface declaration.</summary>
    private static TypeDeclarationSyntax FormatTypeDeclaration(TypeDeclarationSyntax node, FormatContext ctx)
    {
        var members = FormatMemberList(node.Members, ctx.Indented());
        var open = FormatOpenBrace(node.OpenBraceToken, ctx);
        // Preserve comments in close brace leading trivia at block content indent level
        var closeLeading = RebuildLeading(node.CloseBraceToken.LeadingTrivia, ctx.IndentLevel + 1, ctx.IndentLevel);
        var close = node.CloseBraceToken.WithLeadingTrivia(closeLeading).WithTrailingTrivia();

        return
            node
            .WithKeyword(node.Keyword.WithTrailingTrivia(s_space))
            .WithIdentifier(node.Identifier.WithLeadingTrivia())
            .WithMembers(members).WithOpenBraceToken(open).WithCloseBraceToken(close);
    }

    /// <summary>Formats an enum declaration with correct brace placement.</summary>
    private static EnumDeclarationSyntax FormatEnumDeclaration(EnumDeclarationSyntax node, FormatContext ctx)
    {
        if (node.BaseList is { } baseList)
        {
            if (node.Identifier.TrailingTrivia.All(IsWhitespace) &&
                baseList.ColonToken.LeadingTrivia.All(IsWhitespace))
            {
                node = node.WithIdentifier(node.Identifier.WithTrailingTrivia(s_space));
                baseList = baseList.WithColonToken(baseList.ColonToken.WithLeadingTrivia());
            }

            if (baseList.Types.Count > 0 &&
                baseList.ColonToken.TrailingTrivia.All(IsWhitespace) &&
                baseList.Types[0].GetLeadingTrivia().All(IsWhitespace))
            {
                var firstType = baseList.Types[0];

                baseList =
                    baseList
                    .WithColonToken(baseList.ColonToken.WithTrailingTrivia(s_space))
                    .WithTypes(baseList.Types.Replace(firstType, firstType.WithLeadingTrivia()));
            }

            if (baseList.Types.Count > 0)
            {
                var lastTypeToken = baseList.Types[^1].GetLastToken();

                if (lastTypeToken.TrailingTrivia.All(IsWhitespace))
                    baseList = baseList.ReplaceToken(lastTypeToken, lastTypeToken.WithTrailingTrivia());
            }

            node = node.WithBaseList(baseList);
        }
        else if (node.Identifier.TrailingTrivia.All(IsWhitespace))
        {
            node = node.WithIdentifier(node.Identifier.WithTrailingTrivia());
        }

        if (node.Members.Count > 0)
        {
            var first = node.Members[0];

            node =
                node.WithMembers(
                    node.Members.Replace(
                        first,
                        first.WithLeadingTrivia(RebuildLeading(first.GetLeadingTrivia(), ctx.IndentLevel + 1))));

            var lastToken = node.CloseBraceToken.GetPreviousToken();

            if (lastToken.TrailingTrivia.All(IsWhitespace))
                node = node.ReplaceToken(lastToken, lastToken.WithTrailingTrivia());
        }

        var open = FormatOpenBrace(node.OpenBraceToken, ctx);
        var closeLeading = node.CloseBraceToken.LeadingTrivia;

        var close =
            node.CloseBraceToken
            .WithLeadingTrivia(
                node.Members.Count is 0 ||
                HasLineBreak(node.CloseBraceToken.GetPreviousToken().TrailingTrivia) ||
                HasLineBreak(closeLeading)
                ?
                RebuildLeading(closeLeading, ctx.IndentLevel)
                :
                EnsureLeadingBreaks(closeLeading, 1, ctx.IndentLevel))
            .WithTrailingTrivia();

        return node.WithOpenBraceToken(open).WithCloseBraceToken(close);
    }

    /// <summary>Formats an opening brace token with correct leading newline and indent.</summary>
    private static SyntaxToken FormatOpenBrace(SyntaxToken brace, FormatContext ctx)
    {
        var prev = brace.GetPreviousToken();
        var prevHasNewline = HasLineBreak(prev.TrailingTrivia);

        // Preserve any comments from the brace's original leading trivia
        var hasComments =
            brace.LeadingTrivia.Any(
                t =>
                !IsWhitespace(t) && !IsLineBreak(t));

        if (hasComments)
        {
            var leading = RebuildLeading(brace.LeadingTrivia, ctx.IndentLevel);
            // Ensure at least one newline before the indent
            if (leading.Count is 0 || !IsLineBreak(leading[0]))
            {
                if (!prevHasNewline)
                    leading = new SyntaxTriviaList(s_lineFeed).AddRange(leading);
            }

            return brace.WithLeadingTrivia(leading).WithTrailingTrivia(s_lineFeed);
        }

        return
            prevHasNewline
            ?
            brace.WithLeadingTrivia(Indent(ctx.IndentLevel)).WithTrailingTrivia(s_lineFeed)
            :
            brace.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel)).WithTrailingTrivia(s_lineFeed);
    }

    /// <summary>
    /// Ensures the block's open brace has a leading newline.
    /// FormatOpenBrace relies on GetPreviousToken() which sees the original tree,
    /// but control-flow formatters (if/while/for/foreach) later strip the close-paren
    /// trailing trivia. This helper patches the brace's leading trivia when needed.
    /// </summary>
    private static BlockSyntax EnsureBraceNewline(BlockSyntax block, int indent)
    {
        var brace = block.OpenBraceToken;

        if (HasLineBreak(brace.LeadingTrivia))
            return block;

        return
            block.WithOpenBraceToken(
                brace.WithLeadingTrivia(
                    new SyntaxTriviaList(s_lineFeed).AddRange(RebuildLeading(brace.LeadingTrivia, indent)))
                .WithTrailingTrivia(s_lineFeed));
    }

    // ──────────────────────────────────────────────────────────
    // Method/Constructor/Property/Field
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a method declaration, including body, expression body, and parameters.</summary>
    private static MethodDeclarationSyntax FormatMethodDeclaration(MethodDeclarationSyntax node, FormatContext ctx)
    {
        var r = node;

        if (r.Body is not null)
            r = r.WithBody(FormatBlock(r.Body, ctx));

        if (r.ExpressionBody is not null)
            r = r.WithExpressionBody(FormatArrowExpressionClause(r.ExpressionBody, ctx));

        r = r.WithParameterList(FormatParameterList(r.ParameterList, ctx));
        return r;
    }

    /// <summary>Formats a constructor declaration, including body and parameters.</summary>
    private static ConstructorDeclarationSyntax FormatConstructorDeclaration(
        ConstructorDeclarationSyntax node,
        FormatContext ctx)
    {
        var r = node;

        if (r.Body is not null)
            r = r.WithBody(FormatBlock(r.Body, ctx));

        r = r.WithParameterList(FormatParameterList(r.ParameterList, ctx));
        return r;
    }

    /// <summary>Formats a property declaration, including expression body and initializer.</summary>
    private static PropertyDeclarationSyntax FormatPropertyDeclaration(
        PropertyDeclarationSyntax node,
        FormatContext ctx)
    {
        var r = node;

        if (r.ExpressionBody is not null)
            r = r.WithExpressionBody(FormatArrowExpressionClause(r.ExpressionBody, ctx));

        if (r.Initializer is not null)
            r = r.WithInitializer(FormatEqualsValueClause(r.Initializer, ctx));

        return r;
    }

    /// <summary>Formats a field declaration, including its initializer if present.</summary>
    private static FieldDeclarationSyntax FormatFieldDeclaration(FieldDeclarationSyntax node, FormatContext ctx)
    {
        var decl = node.Declaration;
        var firstVariable = decl.Variables.FirstOrDefault();
        var declarationEnd = firstVariable?.Initializer?.EqualsToken ?? firstVariable?.Identifier ?? default;

        var headerExceedsLine =
            declarationEnd != default &&
            LineOf(node) == LineOf(declarationEnd) &&
            ctx.EffectiveColumn + declarationEnd.Span.End - node.SpanStart > MaximumLineLength;

        if (decl.Variables.Count > 0 && decl.Variables[0].Initializer is { } init)
        {
            var fmtInit = FormatEqualsValueClause(init, ctx);

            var newVar =
                decl.Variables[0]
                .WithIdentifier(decl.Variables[0].Identifier.WithTrailingTrivia(s_space))
                .WithInitializer(fmtInit);

            decl = decl.WithVariables(decl.Variables.Replace(decl.Variables[0], newVar));
        }
        // If the declared type itself spans multiple lines (e.g. a generic type
        // distributed across rows), or the identifier was already on a separate
        // line, put the variable identifier on its own line indented one level
        // deeper than the field declaration. Otherwise put a single space between
        // the type and the identifier.
        if (decl.Variables.Count > 0 &&
            (headerExceedsLine || SpansMultipleLines(decl.Type) ||
            LineOf(decl.Variables[0].Identifier) > EndLineOf(decl.Type)))
        {
            decl = decl.WithType(decl.Type.WithTrailingTrivia());
            var firstVar = decl.Variables[0];
            firstVar = firstVar.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel + 1));
            decl = decl.WithVariables(decl.Variables.Replace(decl.Variables[0], firstVar));
        }
        else
        {
            decl = decl.WithType(decl.Type.WithTrailingTrivia(s_space));
        }

        return node.WithDeclaration(decl);
    }

    /// <summary>Formats a local function statement, including body and parameters.</summary>
    private static LocalFunctionStatementSyntax FormatLocalFunctionStatement(
        LocalFunctionStatementSyntax node,
        FormatContext ctx)
    {
        var r = node;

        if (r.Body is not null)
            r = r.WithBody(FormatBlock(r.Body, ctx));

        if (r.ExpressionBody is not null)
            r = r.WithExpressionBody(FormatArrowExpressionClause(r.ExpressionBody, ctx));

        r = r.WithParameterList(FormatParameterList(r.ParameterList, ctx));
        return r;
    }

    // ──────────────────────────────────────────────────────────
    // Block and statement list
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a block with correct brace placement and statement indentation.</summary>
    private static BlockSyntax FormatBlock(BlockSyntax node, FormatContext ctx)
    {
        // Preserve completely empty single-line blocks like { } 
        if (IsSingleLineBlock(node) && node.Statements.Count is 0)
        {
            return node;
        }

        var stmts = FormatStatementList(node.Statements, ctx.Indented());
        var open = FormatOpenBrace(node.OpenBraceToken, ctx);
        // Preserve comments in close brace leading trivia at block content indent level
        var closeLeading = RebuildLeading(node.CloseBraceToken.LeadingTrivia, ctx.IndentLevel + 1, ctx.IndentLevel);
        var close = node.CloseBraceToken.WithLeadingTrivia(closeLeading).WithTrailingTrivia();
        return node.WithOpenBraceToken(open).WithCloseBraceToken(close).WithStatements(stmts);
    }

    /// <summary>Formats a list of statements with correct indentation and blank-line separation.</summary>
    private static SyntaxList<StatementSyntax> FormatStatementList(
        SyntaxList<StatementSyntax> stmts,
        FormatContext ctx)
    {
        if (stmts.Count is 0)
            return stmts;

        var result = new StatementSyntax[stmts.Count];
        bool? previousFormattedMultiline = null;

        for (var i = 0; i < stmts.Count; i++)
        {
            var orig = stmts[i];
            var fmt = (StatementSyntax)FormatNode(orig, ctx);

            // Labeled statements are placed flush left (column 0), matching the
            // editorconfig setting csharp_indent_labels = flush_left and the
            // behavior of dotnet format. All other statements use the block's
            // indent level.
            var stmtIndent = orig is LabeledStatementSyntax ? 0 : ctx.IndentLevel;

            // Preserve trailing comments
            var trailingComments = StripWhitespace(fmt.GetTrailingTrivia());

            List<SyntaxTrivia>? trailingList = null;

            foreach (var c in trailingComments)
            {
                // Skip line breaks: StripWhitespace preserves LineFeeds after single-line
                // comments, but we always add our own terminating LineFeed below.
                if (IsLineBreak(c))
                    continue;

                (trailingList ??= new(trailingComments.Count * 2 + 1)).Add(s_space);
                trailingList.Add(c);
            }

            trailingList?.Add(s_lineFeed);

            fmt =
                fmt.WithTrailingTrivia(trailingList is null ? s_statementLineEnd : new SyntaxTriviaList(trailingList));

            // Handle leading trivia: rebuild with correct indent and blank line
            bool? formattedMultiline = null;

            if (i > 0)
            {
                var needsBlank =
                    NeedBlankBetweenStatements(stmts[i - 1], orig)
                    // Also check formatted versions: formatting may break a single-line
                    // statement to multi-line (e.g. due to line-length), which requires
                    // blank line separation even though the original was single-line.
                    // Use ToString() to exclude trivia (comments) that would make
                    // single-line statements appear multi-line.
                    || (previousFormattedMultiline ?? SpansMultipleLines(result[i - 1].ToString().Trim()))
                    || (formattedMultiline = SpansMultipleLines(fmt.ToString().Trim())).Value;

                if (needsBlank)
                {
                    // Add blank line in leading trivia (prev stmt already has trailing \n)
                    var leading = fmt.GetLeadingTrivia();

                    var existingBreaks = CountLineBreaks(leading);

                    if (existingBreaks < 1)
                        fmt = fmt.WithLeadingTrivia(EnsureLeadingBreaks(leading, 1, stmtIndent));

                    else
                        fmt = fmt.WithLeadingTrivia(RebuildLeading(leading, stmtIndent));
                }
                else
                {
                    fmt = fmt.WithLeadingTrivia(RebuildLeading(fmt.GetLeadingTrivia(), stmtIndent));
                }
            }
            else
            {
                fmt = fmt.WithLeadingTrivia(RebuildLeading(fmt.GetLeadingTrivia(), stmtIndent));
            }

            result[i] = fmt;
            previousFormattedMultiline = formattedMultiline;
        }

        return SyntaxFactory.List(result);
    }

    /// <summary>Determines if a blank line is needed between two adjacent statements.</summary>
    private static bool NeedBlankBetweenStatements(StatementSyntax current, StatementSyntax next)
    {
        // Multi-line statements need blank line separation
        if (SpansMultipleLines(current) || SpansMultipleLines(next))
            return true;
        // Preserve existing blank lines
        var nextBreaks = CountLineBreaks(next.GetLeadingTrivia());

        if (nextBreaks >= 2)
            return true;

        return false;
    }

    // ──────────────────────────────────────────────────────────
    // Control flow
    // ──────────────────────────────────────────────────────────

    private static LabeledStatementSyntax FormatLabeledStatement(LabeledStatementSyntax node, FormatContext ctx)
    {
        if (node.Statement is EmptyStatementSyntax)
            return node;

        var statement = (StatementSyntax)FormatNode(node.Statement, ctx);
        var indent = node.Statement is LabeledStatementSyntax ? 0 : ctx.IndentLevel;

        return
            node.WithColonToken(
                node.ColonToken.WithTrailingTrivia(
                    EnsureSpaceBeforeComments(StripWhitespace(node.ColonToken.TrailingTrivia))))
            .WithStatement(statement.WithLeadingTrivia(EnsureLeadingBreaks(statement.GetLeadingTrivia(), 1, indent)));
    }

    /// <summary>
    /// Formats an embedded statement, requiring braces when its header spans multiple lines.
    /// The header ends at the closing parenthesis, excluding body and surrounding trivia.
    /// </summary>
    private static StatementSyntax FormatEmbeddedStatement(
        StatementSyntax statement,
        SyntaxNode headerOwner,
        SyntaxToken closeParen,
        FormatContext ctx,
        bool braceMultilineBody = false)
    {
        if (statement is BlockSyntax block)
            return EnsureBraceNewline(FormatBlock(block, ctx), ctx.IndentLevel);

        if (HeaderSpansMultipleLines(headerOwner, headerOwner.GetFirstToken(), closeParen))
            return EnsureBraceNewline(FormatBlock(SyntaxFactory.Block(statement), ctx), ctx.IndentLevel);

        var body = (StatementSyntax)FormatNode(statement, ctx.Indented());

        if (braceMultilineBody && SpansMultipleLines(body.ToString().Trim()))
            return EnsureBraceNewline(FormatBlock(SyntaxFactory.Block(body), ctx), ctx.IndentLevel);

        return body.WithLeadingTrivia(EnsureLeadingBreaks(body.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));
    }

    /// <summary>Formats an if statement, including condition, body, and else clause.</summary>
    private static IfStatementSyntax FormatIfStatement(IfStatementSyntax node, FormatContext ctx)
    {
        var condColumn = ctx.IndentLevel * IndentSize + "if (".Length;
        var cond = (ExpressionSyntax)FormatNode(node.Condition, ctx.WithColumn(condColumn));

        var r =
            node
            .WithIfKeyword(node.IfKeyword.WithTrailingTrivia(s_space))
            .WithCondition(cond)
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        r =
            r.WithStatement(
                FormatEmbeddedStatement(node.Statement, r, r.CloseParenToken, ctx, braceMultilineBody: true));

        if (node.Else is not null)
            r = r.WithElse(FormatElseClause(node.Else, ctx));

        return r;
    }

    /// <summary>Formats an else clause, including else-if chains.</summary>
    private static ElseClauseSyntax FormatElseClause(ElseClauseSyntax node, FormatContext ctx)
    {
        StatementSyntax body;

        if (node.Statement is IfStatementSyntax elseIf)
        {
            body = FormatIfStatement(elseIf, ctx);
            body = body.WithLeadingTrivia(s_space);
        }
        else if (node.Statement is BlockSyntax block)
            body = EnsureBraceNewline(FormatBlock(block, ctx), ctx.IndentLevel);

        else
        {
            body = (StatementSyntax)FormatNode(node.Statement, ctx.Indented());

            // If the formatted body spans multiple lines, wrap it in braces.
            // Use ToString() to check the statement text without leading trivia (comments).
            var bodyText = body.ToString().Trim();

            if (SpansMultipleLines(bodyText))
            {
                body = body.WithLeadingTrivia().WithTrailingTrivia();
                var wrappedBlock = SyntaxFactory.Block(SyntaxFactory.SingletonList(body));
                body = EnsureBraceNewline(FormatBlock(wrappedBlock, ctx), ctx.IndentLevel);
            }
            else
            {
                body =
                    body.WithLeadingTrivia(
                        EnsureLeadingBreaks(node.Statement.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));
            }
        }

        var kw =
            node.ElseKeyword
            .WithLeadingTrivia(EnsureLeadingBreaks(node.ElseKeyword.LeadingTrivia, 1, ctx.IndentLevel))
            .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.ElseKeyword.TrailingTrivia)));

        return node.WithElseKeyword(kw).WithStatement(body);
    }

    /// <summary>Checks a header's text, excluding surrounding trivia and the body.</summary>
    private static bool HeaderSpansMultipleLines(SyntaxNode owner, SyntaxToken start, SyntaxToken end)
    {
        var from = start.SpanStart;
        var to = end.Span.End - 1;

        if (to <= from)
            return false;

        foreach (var token in owner.DescendantTokens(TextSpan.FromBounds(from, to)))
        {
            if (HasLineFeed(token.LeadingTrivia, from, to) ||
                HasLineFeed(token.Text, token.Span, from, to) ||
                HasLineFeed(token.TrailingTrivia, from, to))
            {
                return true;
            }
        }

        return false;
    }

    private static bool HasLineFeed(SyntaxTriviaList trivia, int from, int to)
    {
        foreach (var item in trivia)
        {
            var span = item.FullSpan;

            if (span.Start >= to)
                break;

            if (span.End > from && !IsWhitespace(item) && HasLineFeed(item.ToFullString(), span, from, to))
                return true;
        }

        return false;
    }

    private static bool HasLineFeed(string text, TextSpan span, int from, int to)
    {
        var start = Math.Max(from, span.Start);
        var end = Math.Min(to, span.End);
        return start < end && text.AsSpan(start - span.Start, end - start).Contains('\n');
    }

    /// <summary>Formats a loop or using body, requiring braces when the header or body spans multiple lines.</summary>
    private static StatementSyntax FormatMultilineStatementBody(
        StatementSyntax statement,
        FormatContext ctx,
        bool multilineHeader)
    {
        var bodyStatement = statement;

        if (statement is not BlockSyntax && !multilineHeader)
        {
            var formatted = (StatementSyntax)FormatNode(statement, ctx.Indented());

            if (!SpansMultipleLines(formatted.ToString().Trim()))
            {
                return
                    formatted.WithLeadingTrivia(
                        EnsureLeadingBreaks(formatted.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));
            }

            bodyStatement = formatted;
        }

        var block = bodyStatement as BlockSyntax ?? SyntaxFactory.Block(bodyStatement);

        if (statement is not BlockSyntax)
        {
            if (statement.DescendantTrivia().Any(
                trivia => trivia.GetStructure() is DirectiveTriviaSyntax directive &&
                    (directive is
                        IfDirectiveTriviaSyntax or ElifDirectiveTriviaSyntax or
                        ElseDirectiveTriviaSyntax or EndIfDirectiveTriviaSyntax) &&
                    (trivia.SpanStart >= statement.SpanStart ||
                    directive.GetRelatedDirectives().Any(
                        related => related is IfDirectiveTriviaSyntax &&
                            related.SpanStart < statement.FullSpan.Start))))
            {
                throw new NotSupportedException(
                    "Cannot safely add body braces across conditional-compilation boundaries. " +
                    "Add explicit braces in each configuration before formatting.");
            }

            var leading = statement.GetLeadingTrivia();
            var lastDirective = -1;

            for (var i = 0; i < leading.Count; i++)
            {
                if (IsDirectiveTrivia(leading[i]))
                    lastDirective = i;
            }

            if (lastDirective >= 0)
            {
                block =
                    SyntaxFactory.Block(bodyStatement.WithLeadingTrivia(leading.Skip(lastDirective + 1)))
                    .WithLeadingTrivia(leading.Take(lastDirective + 1));
            }

            var first = block.Statements[0];

            block =
                block.WithStatements(
                    SyntaxFactory.SingletonList(
                        first.WithLeadingTrivia(
                            first.GetLeadingTrivia().SkipWhile(t => IsWhitespace(t) || IsLineBreak(t)))));
        }

        var body = EnsureBraceNewline(FormatBlock(block, ctx), ctx.IndentLevel);

        return
            statement is BlockSyntax
            ?
            body.WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(statement.GetTrailingTrivia())))
            :
            body;
    }

    /// <summary>Formats a while statement with correct keyword and brace placement.</summary>
    private static WhileStatementSyntax FormatWhileStatement(WhileStatementSyntax node, FormatContext ctx)
    {
        var condColumn = ctx.IndentLevel * IndentSize + "while (".Length;
        var cond = (ExpressionSyntax)FormatNode(node.Condition, ctx.WithColumn(condColumn));

        var r =
            node
            .WithWhileKeyword(node.WhileKeyword.WithTrailingTrivia(s_space))
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCondition(cond.WithLeadingTrivia(StripWhitespace(node.Condition.GetLeadingTrivia())))
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return
            r.WithStatement(
                FormatMultilineStatementBody(
                    node.Statement,
                    ctx,
                    HeaderSpansMultipleLines(r, r.GetFirstToken(), r.CloseParenToken)));
    }

    /// <summary>Formats a for statement with correct keyword and brace placement.</summary>
    private static ForStatementSyntax FormatForStatement(ForStatementSyntax node, FormatContext ctx)
    {
        var r =
            node
            .WithForKeyword(node.ForKeyword.WithTrailingTrivia(s_space))
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return
            r.WithStatement(
                FormatMultilineStatementBody(
                    node.Statement,
                    ctx,
                    HeaderSpansMultipleLines(r, r.GetFirstToken(), r.CloseParenToken)));
    }

    /// <summary>Formats a foreach statement with correct keyword and brace placement.</summary>
    private static ForEachStatementSyntax FormatForEachStatement(ForEachStatementSyntax node, FormatContext ctx)
    {
        // Preserve a user-introduced line break between the `in` keyword and the
        // foreach source expression (e.g. a long invocation expression placed on
        // its own line). Otherwise place the expression directly after `in `.
        var originalOnNewLine = LineOf(node.Expression) > LineOf(node.InKeyword);

        SyntaxToken inKeyword;
        ExpressionSyntax exprWithLeading;

        if (originalOnNewLine)
        {
            var exprCtx = ctx.Indented();
            var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, exprCtx);
            inKeyword = node.InKeyword.WithLeadingTrivia().WithTrailingTrivia();

            exprWithLeading =
                fmtExpr.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel + 1));
        }
        else
        {
            var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);
            inKeyword = node.InKeyword.WithLeadingTrivia().WithTrailingTrivia(s_space);
            exprWithLeading = fmtExpr.WithLeadingTrivia(StripWhitespace(node.Expression.GetLeadingTrivia()));
        }

        var r =
            node
            .WithForEachKeyword(node.ForEachKeyword.WithTrailingTrivia(s_space))
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithType(node.Type.WithLeadingTrivia())
            .WithIdentifier(
                node.Identifier.WithTrailingTrivia(
                    FormatTriviaBeforeForEachIn(node.Identifier.TrailingTrivia.AddRange(node.InKeyword.LeadingTrivia))))
            .WithInKeyword(inKeyword)
            .WithExpression(exprWithLeading)
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return
            r.WithStatement(
                FormatMultilineStatementBody(
                    node.Statement,
                    ctx,
                    HeaderSpansMultipleLines(r, r.GetFirstToken(), r.CloseParenToken)));
    }

    /// <summary>Joins the foreach variable and in keyword unless comments or directives require a line break.</summary>
    private static SyntaxTriviaList FormatTriviaBeforeForEachIn(SyntaxTriviaList trivia) =>
        trivia.Any(t => t.IsKind(SyntaxKind.SingleLineCommentTrivia) || IsDirectiveTrivia(t))
        ?
        trivia
        :
        EnsureSpaceBeforeComments(StripWhitespace(trivia)).Add(s_space);

    /// <summary>Formats a foreach variable statement (deconstruction pattern).</summary>
    private static ForEachVariableStatementSyntax FormatForEachVariableStatement(
        ForEachVariableStatementSyntax node,
        FormatContext ctx)
    {
        var originalOnNewLine = LineOf(node.Expression) > LineOf(node.InKeyword);
        var exprCtx = originalOnNewLine ? ctx.Indented() : ctx;
        var expression = (ExpressionSyntax)FormatNode(node.Expression, exprCtx);

        expression =
            originalOnNewLine
            ?
            expression.WithLeadingTrivia(
                EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel + 1))
            :
            expression.WithLeadingTrivia(StripWhitespace(node.Expression.GetLeadingTrivia()));

        var r =
            node
            .WithForEachKeyword(node.ForEachKeyword.WithTrailingTrivia(s_space))
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithVariable(
                node.Variable.WithTrailingTrivia(
                    FormatTriviaBeforeForEachIn(
                        node.Variable.GetTrailingTrivia().AddRange(node.InKeyword.LeadingTrivia))))
            .WithInKeyword(
                originalOnNewLine
                ?
                node.InKeyword.WithLeadingTrivia().WithTrailingTrivia(StripWhitespace(node.InKeyword.TrailingTrivia))
                :
                node.InKeyword.WithLeadingTrivia())
            .WithExpression(expression)
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return
            r.WithStatement(
                FormatMultilineStatementBody(
                    node.Statement,
                    ctx,
                    HeaderSpansMultipleLines(r, r.GetFirstToken(), r.CloseParenToken)));
    }

    /// <summary>Formats a do-while statement with correct keyword placement.</summary>
    private static DoStatementSyntax FormatDoStatement(DoStatementSyntax node, FormatContext ctx)
    {
        var body =
            FormatMultilineStatementBody(
                node.Statement,
                ctx,
                HeaderSpansMultipleLines(node, node.WhileKeyword, node.CloseParenToken));

        body = body.WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(body.GetTrailingTrivia())));

        var hasInterveningTrivia =
            body.GetTrailingTrivia().Concat(node.WhileKeyword.LeadingTrivia)
            .Any(t => !IsWhitespace(t) && !IsLineBreak(t));

        var bodyTrailingBreaks =
            node.Statement is BlockSyntax ? CountLineBreaks(node.Statement.GetTrailingTrivia()) : 0;

        var whileLeading =
            hasInterveningTrivia
            ?
            [.. Enumerable.Repeat(s_lineFeed, bodyTrailingBreaks), .. node.WhileKeyword.LeadingTrivia]
            :
            new SyntaxTriviaList(s_lineFeed);

        if (CountLeadingBreaksBeforeFirstContent(whileLeading) is 0)
            whileLeading = whileLeading.Insert(0, s_lineFeed);

        return
            node
            .WithDoKeyword(
                node.DoKeyword.WithTrailingTrivia(
                    EnsureSpaceBeforeComments(StripWhitespace(node.DoKeyword.TrailingTrivia))))
            .WithStatement(body)
            .WithWhileKeyword(
                node.WhileKeyword
                .WithLeadingTrivia(RebuildLeading(whileLeading, ctx.IndentLevel))
                .WithTrailingTrivia(s_space));
    }

    /// <summary>Formats a using statement with correct keyword and body placement.</summary>
    private static UsingStatementSyntax FormatUsingStatement(UsingStatementSyntax node, FormatContext ctx)
    {
        var r =
            node
            .WithUsingKeyword(node.UsingKeyword.WithTrailingTrivia(s_space))
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return
            r.WithStatement(
                FormatMultilineStatementBody(
                    node.Statement,
                    ctx,
                    HeaderSpansMultipleLines(r, r.GetFirstToken(), r.CloseParenToken)));
    }

    /// <summary>Formats a fixed statement with correct keyword and body placement.</summary>
    private static FixedStatementSyntax FormatFixedStatement(FixedStatementSyntax node, FormatContext ctx)
    {
        var r =
            node
            .WithCloseParenToken(
                node.CloseParenToken
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))));

        return r.WithStatement(FormatEmbeddedStatement(node.Statement, r, r.CloseParenToken, ctx));
    }

    /// <summary>Formats a lock statement with correct keyword and body placement.</summary>
    private static LockStatementSyntax FormatLockStatement(LockStatementSyntax node, FormatContext ctx)
    {
        var block = node.Statement as BlockSyntax ?? SyntaxFactory.Block(node.Statement);
        var body = EnsureBraceNewline(FormatBlock(block, ctx), ctx.IndentLevel);

        return
            node
            .WithLockKeyword(node.LockKeyword.WithTrailingTrivia(s_space))
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia()
                .WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(node.CloseParenToken.TrailingTrivia))))
            .WithStatement(body);
    }

    // ──────────────────────────────────────────────────────────
    // Switch statement
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a switch statement with sections, braces, and indentation.</summary>
    private static SwitchStatementSyntax FormatSwitchStatement(SwitchStatementSyntax node, FormatContext ctx)
    {
        var secIndent = ctx.IndentLevel + 1;
        var sections = new List<SwitchSectionSyntax>();

        for (var i = 0; i < node.Sections.Count; i++)
        {
            var sec = FormatSwitchSection(node.Sections[i], ctx.Indented());

            if (i > 0)
            {
                var leading = sec.GetLeadingTrivia();
                // Prev section's last stmt has trailing \n, so 1 more = blank line
                if (CountLineBreaks(leading) < 1)
                    sec = sec.WithLeadingTrivia(EnsureLeadingBreaks(leading, 1, secIndent));

                else
                    sec = sec.WithLeadingTrivia(RebuildLeading(leading, secIndent));
            }
            else
                sec = sec.WithLeadingTrivia(RebuildLeading(sec.GetLeadingTrivia(), secIndent));

            sections.Add(sec);
        }

        var open =
            node.OpenBraceToken.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel)).WithTrailingTrivia(s_lineFeed);
        // Preserve comments in close brace leading trivia
        // Comments before the closing brace belong visually with section statements,
        // not with the case labels, so indent them one level deeper than secIndent.
        var closeLeading = RebuildLeading(node.CloseBraceToken.LeadingTrivia, secIndent + 1, ctx.IndentLevel);
        var close = node.CloseBraceToken.WithLeadingTrivia(closeLeading).WithTrailingTrivia();

        return
            node
            .WithSwitchKeyword(node.SwitchKeyword.WithTrailingTrivia(s_space))
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCloseParenToken(node.CloseParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithOpenBraceToken(open).WithCloseBraceToken(close)
            .WithSections(SyntaxFactory.List(sections));
    }

    /// <summary>Formats a switch section with its labels and statements.</summary>
    private static SwitchSectionSyntax FormatSwitchSection(SwitchSectionSyntax node, FormatContext ctx)
    {
        var stmtIndent = ctx.IndentLevel + 1;
        var labels = new List<SwitchLabelSyntax>();

        for (var li = 0; li < node.Labels.Count; li++)
        {
            var label = node.Labels[li];

            // For labels after the first, ensure they start on a new line
            if (li > 0)
            {
                var origLeading = label.GetLeadingTrivia();
                label = label.WithLeadingTrivia(EnsureLeadingBreaks(origLeading, 1, ctx.IndentLevel));
            }

            if (label is CasePatternSwitchLabelSyntax cp)
            {
                var fmtCp =
                    cp.WithKeyword(cp.Keyword.WithTrailingTrivia(s_space))
                    .WithColonToken(
                        cp.ColonToken.WithLeadingTrivia()
                        .WithTrailingTrivia(StripWhitespace(cp.ColonToken.TrailingTrivia)));
                // Normalize when clause whitespace
                if (fmtCp.WhenClause is { } wc)
                {
                    // Check if placing when on same line as pattern exceeds line length.
                    // Use raw condition text to measure BEFORE formatting (which may break it).
                    var condText = wc.Condition.ToString().Trim();
                    var patternText = fmtCp.Pattern.ToString().TrimEnd();

                    var singleLineWidth =
                        ctx.IndentLevel * IndentSize + ("case " + patternText + " when " + condText + ":").Length;

                    // Preserve a user-introduced line break between the pattern and the
                    // `when` clause: if the `when` keyword was on its own line in the
                    // source, keep it there regardless of line length.
                    var whenOriginallyOnNewLine =
                        cp.WhenClause is { } origWc &&
                        LineOf(origWc.WhenKeyword) > EndLineOf(cp.Pattern);

                    if (singleLineWidth > MaximumLineLength || whenOriginallyOnNewLine)
                    {
                        // Break when to a new line. Use the unformatted condition text
                        // here because FormatNode would see the original (long-line)
                        // position and might incorrectly break the condition.
                        // Multi-pass convergence will format it in subsequent passes.
                        var fmtCond = wc.Condition.WithLeadingTrivia().WithTrailingTrivia();

                        fmtCp =
                            fmtCp.WithPattern(fmtCp.Pattern.WithTrailingTrivia())
                            .WithWhenClause(
                                wc
                                .WithWhenKeyword(
                                    wc.WhenKeyword
                                    .WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel))
                                    .WithTrailingTrivia(s_space))
                                .WithCondition(fmtCond));
                    }
                    else
                    {
                        var fmtCond = (ExpressionSyntax)FormatNode(wc.Condition, ctx);

                        fmtCp =
                            fmtCp.WithPattern(fmtCp.Pattern.WithTrailingTrivia(s_space))
                            .WithWhenClause(
                                wc
                                .WithWhenKeyword(wc.WhenKeyword.WithLeadingTrivia().WithTrailingTrivia(s_space))
                                .WithCondition(fmtCond.WithLeadingTrivia().WithTrailingTrivia()));
                    }
                }

                labels.Add(fmtCp);
            }
            else if (label is CaseSwitchLabelSyntax cs)
            {
                labels.Add(
                    cs.WithKeyword(cs.Keyword.WithTrailingTrivia(s_space))
                    .WithColonToken(
                        cs.ColonToken.WithLeadingTrivia()
                        .WithTrailingTrivia(StripWhitespace(cs.ColonToken.TrailingTrivia))));
            }
            else if (label is DefaultSwitchLabelSyntax ds)
            {
                labels.Add(
                    ds.WithKeyword(ds.Keyword.WithTrailingTrivia())
                    .WithColonToken(
                        ds.ColonToken.WithLeadingTrivia()
                        .WithTrailingTrivia(StripWhitespace(ds.ColonToken.TrailingTrivia))));
            }
            else
                labels.Add(label);
        }

        var stmts = FormatStatementList(node.Statements, ctx.Indented());
        // Ensure first statement has a line break at the start (label colon has no trailing \n).
        // Preserve blank lines between the label and first statement.
        if (stmts.Count > 0)
        {
            var first = stmts[0];
            var leading = first.GetLeadingTrivia();

            // Count original line breaks between last label and first statement
            var origBreaks = CountLineBreaks(node.Statements[0].GetLeadingTrivia());
            var lastLabel = node.Labels.Last();

            var colonToken =
                lastLabel switch
                {
                    CaseSwitchLabelSyntax cs => cs.ColonToken,
                    CasePatternSwitchLabelSyntax cp => cp.ColonToken,
                    DefaultSwitchLabelSyntax ds => ds.ColonToken,

                    _ =>
                    default
                };

            if (colonToken != default)
                origBreaks += CountLineBreaks(colonToken.TrailingTrivia);

            var minBreaks = origBreaks >= 2 ? 2 : 1;

            // When the formatter itself broke the label across multiple lines
            // (e.g. a `when` clause that was on a single line in the source got
            // broken to a new line because it exceeded the line length), add a
            // blank line before the statements. When the label already spanned
            // multiple lines in the source, preserve the original spacing instead.
            var lastFmtLabel = labels[^1];
            var lastLabelMultiLineInSource = SpansMultipleLines(node.Labels[^1]);

            if (SpansMultipleLines(lastFmtLabel) && !lastLabelMultiLineInSource && minBreaks < 2)
                minBreaks = 2;

            // Count leading line breaks BEFORE the first non-whitespace content
            // (not total line breaks, since breaks after comments count differently).
            var leadingBreaksBeforeContent = 0;

            foreach (var t in leading)
            {
                if (IsLineBreak(t))
                    leadingBreaksBeforeContent++;

                else if (!IsWhitespace(t))
                    break;
            }

            if (leadingBreaksBeforeContent < minBreaks)
            {
                stmts =
                    stmts.Replace(
                        first,
                        first.WithLeadingTrivia(
                            EnsureLeadingBreaks(node.Statements[0].GetLeadingTrivia(), minBreaks, stmtIndent)));
            }
            else if (leading.Count is 0 || !IsLineBreak(leading[0]))
            {
                var newLeading = new SyntaxTriviaList(s_lineFeed).AddRange(leading);
                stmts = stmts.Replace(first, first.WithLeadingTrivia(newLeading));
            }
        }

        return node.WithLabels(SyntaxFactory.List(labels)).WithStatements(stmts);
    }

    // ──────────────────────────────────────────────────────────
    // Try/Catch/Finally
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a try statement, including catch and finally clauses.</summary>
    private static TryStatementSyntax FormatTryStatement(TryStatementSyntax node, FormatContext ctx)
    {
        var block = FormatBlock(node.Block, ctx);

        block =
            block.WithCloseBraceToken(
                block.CloseBraceToken.WithTrailingTrivia(
                    EnsureSpaceBeforeComments(
                        StripWhitespace(node.Block.CloseBraceToken.TrailingTrivia))));

        var catches = node.Catches.Select(c => FormatCatchClause(c, ctx)).ToList();
        var r = node.WithBlock(block).WithCatches(SyntaxFactory.List(catches));

        if (node.Finally is not null)
            r = r.WithFinally(FormatFinallyClause(node.Finally, ctx));

        return r;
    }

    /// <summary>Formats a catch clause with keyword placement and block formatting.</summary>
    private static CatchClauseSyntax FormatCatchClause(CatchClauseSyntax node, FormatContext ctx)
    {
        var isBareCatch = node.Declaration is null && node.Filter is null;
        var isSingleLineBlock = IsSingleLineBlock(node.Block);
        var formattedBlock = FormatBlock(node.Block, ctx);

        formattedBlock =
            formattedBlock.WithCloseBraceToken(
                formattedBlock.CloseBraceToken.WithTrailingTrivia(
                    EnsureSpaceBeforeComments(
                        StripWhitespace(node.Block.CloseBraceToken.TrailingTrivia))));

        var block =
            isBareCatch && isSingleLineBlock
            ?
            formattedBlock.WithOpenBraceToken(formattedBlock.OpenBraceToken.WithLeadingTrivia())
            :
            isBareCatch
            ?
            EnsureBraceNewline(formattedBlock, ctx.IndentLevel)
            :
            formattedBlock;

        var catchKeywordComments =
            EnsureSpaceBeforeComments(
                StripWhitespace(node.CatchKeyword.TrailingTrivia));

        var trailingTrivia =
            isBareCatch && isSingleLineBlock
            ?
            catchKeywordComments
            .Add(s_lineFeed)
            .Add(Indent(ctx.IndentLevel))
            :
            isBareCatch
            ?
            catchKeywordComments
            :
            node.Declaration is null && node.Filter is not null
            ?
            catchKeywordComments.Count > 0
            ?
            node.CatchKeyword.TrailingTrivia
            :
            new SyntaxTriviaList(s_space)
            :
            catchKeywordComments.Count > 0
            ?
            node.CatchKeyword.TrailingTrivia
            :
            default;

        var kw =
            node.CatchKeyword
            .WithLeadingTrivia(
                EnsureLeadingBreaks(
                    node.CatchKeyword.LeadingTrivia,
                    minBreaks: 1,
                    ctx.IndentLevel))
            .WithTrailingTrivia(trailingTrivia);

        var r = node.WithCatchKeyword(kw).WithBlock(block);

        if (node.Declaration is not null)
        {
            var openParenLeadingTrivia =
                catchKeywordComments.Count > 0
                ?
                node.Declaration.OpenParenToken.LeadingTrivia
                :
                new SyntaxTriviaList(s_space);

            r =
                r.WithDeclaration(
                    node.Declaration.WithOpenParenToken(
                        node.Declaration.OpenParenToken.WithLeadingTrivia(openParenLeadingTrivia)));
        }

        return r;
    }

    /// <summary>Formats a finally clause with keyword placement and block formatting.</summary>
    private static FinallyClauseSyntax FormatFinallyClause(FinallyClauseSyntax node, FormatContext ctx)
    {
        var block = EnsureBraceNewline(FormatBlock(node.Block, ctx), ctx.IndentLevel);

        var kw =
            node.FinallyKeyword
            .WithLeadingTrivia(
                EnsureLeadingBreaks(
                    node.FinallyKeyword.LeadingTrivia,
                    minBreaks: 1,
                    ctx.IndentLevel))
            .WithTrailingTrivia();

        return node.WithFinallyKeyword(kw).WithBlock(block);
    }

    // ──────────────────────────────────────────────────────────
    // Statement formatting
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a local variable declaration statement with its initializer.</summary>
    private static LocalDeclarationStatementSyntax FormatLocalDeclarationStatement(
        LocalDeclarationStatementSyntax node,
        FormatContext ctx)
    {
        if (node.Declaration.Variables.Count > 0 && node.Declaration.Variables[0].Initializer is { } init)
        {
            var fmtInit = FormatEqualsValueClause(init, ctx);
            var newVar = node.Declaration.Variables[0].WithInitializer(fmtInit);

            return
                node.WithDeclaration(
                    node.Declaration.WithVariables(
                        node.Declaration.Variables.Replace(node.Declaration.Variables[0], newVar)));
        }

        return node;
    }

    /// <summary>Formats an expression statement by formatting its inner expression.</summary>
    private static ExpressionStatementSyntax FormatExpressionStatement(
        ExpressionStatementSyntax node,
        FormatContext ctx)
    {
        return node.WithExpression((ExpressionSyntax)FormatNode(node.Expression, ctx));
    }

    /// <summary>Formats a return statement, handling multi-line expression placement.</summary>
    private static ReturnStatementSyntax FormatReturnStatement(ReturnStatementSyntax node, FormatContext ctx)
    {
        if (node.Expression is null)
            return node;

        // Switch expressions keep "return expr switch" on the same line when at
        // indent >= 1 to avoid pushing switch arms to deeper nesting levels,
        // but only when the original already had them on the same line.
        var originalSwitchOnSameLine = LineOf(node.Expression) == LineOf(node.ReturnKeyword);

        if (node.Expression is SwitchExpressionSyntax && ctx.IndentLevel >= 1 && originalSwitchOnSameLine)
        {
            var fmtSwitch = (ExpressionSyntax)FormatNode(node.Expression, ctx);

            return
                node.WithReturnKeyword(node.ReturnKeyword.WithTrailingTrivia(s_space))
                .WithExpression(fmtSwitch.WithLeadingTrivia());
        }

        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx.Indented());
        // Strip leading whitespace from expression
        fmtExpr = fmtExpr.WithLeadingTrivia(StripWhitespace(fmtExpr.GetLeadingTrivia()));

        var exprText = fmtExpr.ToFullString().Trim();

        // Check if expression should be on new line:
        // 1) Expression text spans multiple lines
        // 2) Original had a line break between return keyword and expression
        var originalOnNewLine = LineOf(node.Expression) > LineOf(node.ReturnKeyword);

        var isMultiLine = SpansMultipleLines(exprText);

        if (isMultiLine || originalOnNewLine || LineEndColumn(node) > MaximumLineLength)
        {
            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));

            return node.WithReturnKeyword(node.ReturnKeyword.WithTrailingTrivia()).WithExpression(fmtExpr);
        }

        return
            node.WithReturnKeyword(node.ReturnKeyword.WithTrailingTrivia(s_space))
            .WithExpression(fmtExpr.WithLeadingTrivia());
    }

    /// <summary>Formats a throw statement with correct keyword spacing.</summary>
    private static ThrowStatementSyntax FormatThrowStatement(ThrowStatementSyntax node, FormatContext ctx)
    {
        if (node.Expression is null)
            return node;

        var originalOnNewLine = LineOf(node.Expression) > LineOf(node.ThrowKeyword);

        var expressionContext =
            originalOnNewLine
            ?
            ctx.Indented()
            :
            ctx.WithColumn(ctx.EffectiveColumn + "throw ".Length);

        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, expressionContext);
        fmtExpr = fmtExpr.WithLeadingTrivia(StripWhitespace(fmtExpr.GetLeadingTrivia()));

        if (originalOnNewLine)
        {
            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));

            return node.WithThrowKeyword(node.ThrowKeyword.WithTrailingTrivia()).WithExpression(fmtExpr);
        }

        return
            node.WithThrowKeyword(node.ThrowKeyword.WithTrailingTrivia(s_space))
            .WithExpression(fmtExpr.WithLeadingTrivia());
    }

    /// <summary>Formats a throw expression with correct keyword spacing.</summary>
    private static ThrowExpressionSyntax FormatThrowExpression(ThrowExpressionSyntax node, FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);
        return node.WithThrowKeyword(node.ThrowKeyword.WithTrailingTrivia(s_space)).WithExpression(fmtExpr);
    }

    /// <summary>Formats a cast expression, normalizing over-indented inner expressions.</summary>
    private static CastExpressionSyntax FormatCastExpression(CastExpressionSyntax node, FormatContext ctx)
    {
        var exprForFormat = node.Expression;

        // When the inner expression starts on a new line after the cast and is
        // over-indented, strip the excess indentation before formatting so that
        // member-access dot preservation works at the correct indent level.
        if (LineOf(node.CloseParenToken) != LineOf(node.Expression))
        {
            var exprLoc = node.Expression.GetLocation();

            if (exprLoc != Location.None)
            {
                var exprCol = exprLoc.GetLineSpan().StartLinePosition.Character;
                var expectedCol = ctx.IndentLevel * IndentSize;

                if (exprCol > expectedCol)
                {
                    var excess = exprCol - expectedCol;
                    var exprFullText = node.Expression.ToFullString();
                    var lines = exprFullText.Split('\n');

                    for (var li = 0; li < lines.Length; li++)
                    {
                        var stripped = 0;

                        while (stripped < excess && stripped < lines[li].Length && lines[li][stripped] is ' ')
                        {
                            stripped++;
                        }

                        if (stripped > 0)
                            lines[li] = lines[li][stripped..];
                    }

                    var fixedText = string.Join("\n", lines);
                    var reparsed = SyntaxFactory.ParseExpression(fixedText);

                    if (!reparsed.ContainsDiagnostics)
                        exprForFormat = reparsed;
                }
            }
        }

        var fmtExpr = (ExpressionSyntax)FormatNode(exprForFormat, ctx);

        // Normalize leading trivia when expression is on a new line
        if (LineOf(node.CloseParenToken) != LineOf(node.Expression))
        {
            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel));

            return
                node.WithCloseParenToken(
                    node.CloseParenToken.WithTrailingTrivia(StripWhitespace(node.CloseParenToken.TrailingTrivia)))
                .WithExpression(fmtExpr);
        }

        return node.WithExpression(fmtExpr);
    }

    /// <summary>Formats a global (top-level) statement by formatting its inner statement.</summary>
    private static GlobalStatementSyntax FormatGlobalStatement(GlobalStatementSyntax node, FormatContext ctx)
    {
        return node.WithStatement((StatementSyntax)FormatNode(node.Statement, ctx));
    }

    // ──────────────────────────────────────────────────────────
    // Argument Lists
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats an argument list, choosing single-line or multi-line layout.</summary>
    private static ArgumentListSyntax FormatArgumentList(ArgumentListSyntax node, FormatContext ctx)
    {
        if (node.Arguments.Count is 0)
            return node;

        if (ShouldArgListBeMultiLine(node))
            return FormatArgListMultiLine(node, ctx);

        return FormatArgListSingleLine(node);
    }

    /// <summary>Determines if an argument list should use multi-line layout.</summary>
    private static bool ShouldArgListBeMultiLine(ArgumentListSyntax node)
    {
        if (node.Arguments.Count is 0)
            return false;

        // Line length check — only break if the arg list itself is wide enough
        // to be the cause of the overshoot. Short arg lists should let the parent
        // context (equals clause, return statement, etc.) handle the breaking.
        var lineLen = LineEndColumn(node);

        if (lineLen > MaximumLineLength)
        {
            if (node.Arguments.Count is 1)
            {
                // For single-arg lists, only break if the arg contains complex content
                // and the arg list itself is wide enough to justify breaking.
                var argExpr = node.Arguments[0].Expression;

                if (argExpr is
                    CollectionExpressionSyntax or InitializerExpressionSyntax or
                    InvocationExpressionSyntax or ObjectCreationExpressionSyntax or
                    SimpleLambdaExpressionSyntax or ParenthesizedLambdaExpressionSyntax)
                {
                    var singleArgWidth = 2 + ArgumentWidth(node.Arguments[0]); // parens + arg

                    if (singleArgWidth > MaximumLineLength * 2 / 3)
                        return true;
                }
            }
            else
            {
                // Estimate single-line arg width
                var singleLineWidth = 2; // parens

                for (var i = 0; i < node.Arguments.Count; i++)
                {
                    if (i > 0)
                        singleLineWidth += 2; // ", "

                    singleLineWidth += ArgumentWidth(node.Arguments[i]);
                }
                // Only break if args themselves are wide enough to justify breaking.
                // Using 2/3 of MaximumLineLength as threshold leaves ~40 chars for the
                // method name + indent, preventing cascading breaks where the parent
                // context (equals clause, return statement, etc.) should break instead.
                if (singleLineWidth > MaximumLineLength * 2 / 3)
                    return true;
            }

        }

        var openLine = LineOf(node.OpenParenToken);
        var closeLine = LineOf(node.CloseParenToken);

        if (openLine != closeLine)
        {
            // Lambda with block body — always multi-line
            foreach (var arg in node.Arguments)
            {
                if (arg.Expression is ParenthesizedLambdaExpressionSyntax { Block: not null })
                    return true;

                if (arg.Expression is SimpleLambdaExpressionSyntax { Block: not null })
                    return true;
            }

            // Any arg multi-line
            foreach (var arg in node.Arguments)
            {
                if (SpansMultipleLines(arg))
                    return true;
            }

            // First arg on different line
            if (LineOf(node.Arguments[0]) != openLine)
                return true;
            // Any arg on different line than first
            for (var i = 1; i < node.Arguments.Count; i++)
            {
                if (LineOf(node.Arguments[i]) != LineOf(node.Arguments[0]))
                    return true;
            }
        }

        return false;
    }

    private static int ArgumentWidth(ArgumentSyntax argument) =>
        argument.ContainsDiagnostics ? argument.ToString().Trim().Length : argument.Span.Length;

    /// <summary>Formats an argument list on a single line with normalized spacing.</summary>
    private static ArgumentListSyntax FormatArgListSingleLine(ArgumentListSyntax node)
    {
        var args = SeparatedItems(node.Arguments.Count);

        for (var i = 0; i < node.Arguments.Count; i++)
        {
            var a = node.Arguments[i];
            a = i is 0 ? a.WithLeadingTrivia() : a.WithLeadingTrivia(s_space);
            a = a.WithTrailingTrivia(StripWhitespace(a.GetTrailingTrivia()));
            SetSeparatedItem(args, node.Arguments, i, a);
        }

        return
            node
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCloseParenToken(node.CloseParenToken.WithLeadingTrivia())
            .WithArguments(SyntaxFactory.SeparatedList<ArgumentSyntax>(args));
    }

    /// <summary>Formats an argument list across multiple lines, one argument per line.</summary>
    private static ArgumentListSyntax FormatArgListMultiLine(ArgumentListSyntax node, FormatContext ctx)
    {
        var argIndent = ctx.IndentLevel + 1;
        var args = SeparatedItems(node.Arguments.Count);

        // Source column of the call/expression that owns this argument list, used to
        // detect collection-expression arguments whose opening bracket the author
        // aligned with the call itself (a "hugging" layout, e.g. a statement-level
        // `Foo(\n[\n...]);` where `[` sits at the same column as `Foo`).
        var callFirstToken = node.Parent?.GetFirstToken();

        var callColumn =
            callFirstToken is { } cft
            ?
            cft.GetLocation().GetLineSpan().StartLinePosition.Character
            :
            ctx.IndentLevel * IndentSize;

        var callLevel = callColumn / IndentSize;

        for (var i = 0; i < node.Arguments.Count; i++)
        {
            var a = node.Arguments[i];
            var origLeading = a.GetLeadingTrivia();

            // For a collection-expression argument whose opening bracket the author
            // placed on its own line and aligned exactly with the call (same source
            // column), preserve that bracket position relative to the call instead of
            // forcing the standard one-level argument indent (e.g. `Foo(\n[\n...]);`).
            var effectiveArgIndent = argIndent;

            if (node.Arguments.Count is 1 &&
                a.Expression is CollectionExpressionSyntax collArg &&
                LineOf(collArg.OpenBracketToken) != LineOf(collArg.CloseBracketToken) &&
                node.Parent is { } callOwner &&
                LineOf(collArg.OpenBracketToken) != LineOf(callOwner.GetFirstToken()))
            {
                var bracketColumn =
                    collArg.OpenBracketToken.GetLocation().GetLineSpan().StartLinePosition.Character;

                if (bracketColumn == callColumn)
                {
                    var bracketLevel = bracketColumn / IndentSize;

                    effectiveArgIndent = ctx.IndentLevel + Math.Max(0, bracketLevel - callLevel);
                }
            }

            var fmtExpr = (ExpressionSyntax)FormatNode(a.Expression, effectiveArgIndent);
            a = a.WithExpression(fmtExpr);

            // Preserve blank lines between arguments by counting original breaks.
            // Subtract comment count because EnsureLeadingBreaks adds a break
            // after each comment, ensuring stable output across multiple passes.
            var minBreaks = 1;

            if (i > 0)
            {
                var sepTrailingBreaks = CountLineBreaks(node.Arguments.GetSeparator(i - 1).TrailingTrivia);
                var elemLeadingBreaks = CountLineBreaks(origLeading);
                var commentCount = origLeading.Count(IsComment);
                minBreaks = Math.Max(1, sepTrailingBreaks + elemLeadingBreaks - commentCount);
            }

            a = a.WithLeadingTrivia(EnsureLeadingBreaks(origLeading, minBreaks, effectiveArgIndent));
            a = a.WithTrailingTrivia(StripWhitespace(a.GetTrailingTrivia()));
            // Re-indent multiline raw string literals so their content and closing
            // delimiter line up with the new argument indent (token text is otherwise
            // opaque to leading-trivia changes).
            a = ReindentRawStringLiterals(a, effectiveArgIndent);

            // For named arguments, normalize the expression's indent when it starts
            // on a new line after the colon.
            if (a is ArgumentSyntax argSyntax && argSyntax.NameColon is { } nameColon)
            {
                // Use ToString() (not ToFullString()) so leading-trivia comments
                // attached to the argument are not counted as part of the argument
                // text; otherwise their line breaks would spuriously force the
                // "break after colon" layout and overwrite the preserved comments.
                var lineLen = argIndent * IndentSize + FirstLine(a.ToString().AsSpan().Trim()).TrimEnd().Length;

                if (lineLen > MaximumLineLength ||
                    SpansMultipleLines(argSyntax.Expression.ToString()))
                {
                    // Break after the colon for multiline expressions or long first lines.
                    var nc = nameColon.WithTrailingTrivia();

                    var expr =
                        argSyntax.Expression.WithLeadingTrivia(
                            EnsureLeadingBreaks(
                                nameColon.GetTrailingTrivia()
                                .AddRange(node.Arguments[i].Expression.GetLeadingTrivia()),
                                1,
                                argIndent));

                    a = argSyntax.WithNameColon(nc).WithExpression(expr);
                }
                else
                {
                    // When the expression is on a new line after the colon (in the
                    // original), normalize its indent to argIndent.
                    var origColonLine = LineOf(node.Arguments[i].NameColon!.ColonToken);
                    var origExprLine = LineOf(node.Arguments[i].Expression);

                    if (origExprLine > origColonLine)
                    {
                        var nc = nameColon.WithTrailingTrivia();

                        var expr =
                            argSyntax.Expression.WithLeadingTrivia(
                                EnsureLeadingBreaks(
                                    node.Arguments[i].Expression.GetLeadingTrivia(),
                                    1,
                                    argIndent));

                        a = argSyntax.WithNameColon(nc).WithExpression(expr);
                    }
                }
            }

            SetSeparatedItem(args, node.Arguments, i, a);
        }

        var closeParen =
            LineOf(node.OpenParenToken) == LineOf(node.OpenParenToken.GetPreviousToken()) &&
            LineOf(node.CloseParenToken) > EndLineOf(node.Arguments[^1])
            ?
            node.CloseParenToken.WithLeadingTrivia(
                EnsureLeadingBreaks(node.CloseParenToken.LeadingTrivia, 1, argIndent))
            :
            node.CloseParenToken.WithLeadingTrivia();

        return
            node
            .WithOpenParenToken(node.OpenParenToken.WithLeadingTrivia().WithTrailingTrivia())
            .WithCloseParenToken(closeParen.WithTrailingTrivia())
            .WithArguments(SyntaxFactory.SeparatedList<ArgumentSyntax>(args));
    }

    // ──────────────────────────────────────────────────────────
    // Tuple Expressions
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a tuple expression, re-indenting arguments when multi-line.</summary>
    private static TupleExpressionSyntax FormatTupleExpression(TupleExpressionSyntax node, FormatContext ctx)
    {
        if (node.Arguments.Count is 0)
            return node;

        var openLine = LineOf(node.OpenParenToken);
        var closeLine = LineOf(node.CloseParenToken);

        if (openLine == closeLine &&
            (LineEndColumn(node) <= MaximumLineLength ||
            ctx.EffectiveColumn + node.Span.Length + TrailingDelimitersWidth(node) <= MaximumLineLength))
        {
            return node;
        }

        var args = SeparatedItems(node.Arguments.Count);

        for (var i = 0; i < node.Arguments.Count; i++)
        {
            var a = node.Arguments[i];
            var fmtExpr = (ExpressionSyntax)FormatNode(a.Expression, ctx);

            if (i > 0)
                fmtExpr = ReindentRawStringLiterals(fmtExpr, ctx.IndentLevel);

            a = a.WithExpression(fmtExpr);

            if (i > 0)
                a = a.WithLeadingTrivia(EnsureLeadingBreaks(a.GetLeadingTrivia(), 1, ctx.IndentLevel));

            else
                a = a.WithLeadingTrivia(StripWhitespace(a.GetLeadingTrivia()));

            a = a.WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(a.GetTrailingTrivia())));
            SetSeparatedItem(args, node.Arguments, i, a);
        }

        return
            node
            .WithOpenParenToken(
                node.OpenParenToken.WithTrailingTrivia(StripWhitespace(node.OpenParenToken.TrailingTrivia)))
            .WithCloseParenToken(
                node.CloseParenToken.WithLeadingTrivia(StripWhitespace(node.CloseParenToken.LeadingTrivia)))
            .WithArguments(SyntaxFactory.SeparatedList<ArgumentSyntax>(args));
    }

    // ──────────────────────────────────────────────────────────
    // Parameter Lists
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a parameter list, choosing single-line or multi-line layout.</summary>
    private static ParameterListSyntax FormatParameterList(ParameterListSyntax node, FormatContext ctx)
    {
        if (node.Parameters.Count is 0)
            return node;

        var openLocation = node.OpenParenToken.GetLocation();
        var openPosition = openLocation.GetLineSpan().StartLinePosition;
        var openLine = openPosition.Line;
        var closeLine = LineOf(node.CloseParenToken);
        var firstParamLine = LineOf(node.Parameters[0]);

        if (openLine != closeLine && HasParametersOnMultipleLines(node.Parameters, firstParamLine))
            return FormatParamListMultiLine(node, ctx);

        var result = FormatParamListSingleLine(node, ctx.IndentLevel + 1);

        if (openLocation != Location.None && openLine == closeLine &&
            openPosition.Character + result.FullSpan.Length > MaximumLineLength)
        {
            return FormatParamListMultiLine(node, ctx);
        }

        // If the first parameter was on a different line from the open paren
        // (dedicated-line layout), preserve that line break.
        if (firstParamLine != openLine)
        {
            var first = result.Parameters[0];
            first = first.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel + 1));
            result = result.WithParameters(result.Parameters.Replace(result.Parameters[0], first));
        }

        return result;
    }

    private static bool HasParametersOnMultipleLines(SeparatedSyntaxList<ParameterSyntax> parameters, int firstLine)
    {
        for (var i = 1; i < parameters.Count; i++)
        {
            if (LineOf(parameters[i]) != firstLine)
                return true;
        }

        return false;
    }

    /// <summary>Formats a parameter list on a single line with normalized spacing.</summary>
    private static ParameterListSyntax FormatParamListSingleLine(
        ParameterListSyntax node,
        int parameterIndent)
    {
        var ps = SeparatedItems(node.Parameters.Count);

        for (var i = 0; i < node.Parameters.Count; i++)
        {
            var p = node.Parameters[i];
            p = i is 0 ? p.WithLeadingTrivia() : p.WithLeadingTrivia(s_space);
            p = FormatParameterTypeIdentifierTrivia(p, parameterIndent);

            p = p.WithTrailingTrivia();
            ps[2 * i] = p;

            if (i + 1 < node.Parameters.Count)
                ps[2 * i + 1] = SyntaxFactory.Token(SyntaxKind.CommaToken);
        }

        return
            node
            .WithOpenParenToken(node.OpenParenToken.WithTrailingTrivia())
            .WithCloseParenToken(node.CloseParenToken.WithLeadingTrivia())
            .WithParameters(SyntaxFactory.SeparatedList<ParameterSyntax>(ps));
    }

    /// <summary>Formats a parameter list across multiple lines, one parameter per line.</summary>
    private static ParameterListSyntax FormatParamListMultiLine(ParameterListSyntax node, FormatContext ctx)
    {
        var pIndent = ctx.IndentLevel + 1;
        var ps = SeparatedItems(node.Parameters.Count);

        for (var i = 0; i < node.Parameters.Count; i++)
        {
            var p = node.Parameters[i];
            p = p.WithLeadingTrivia(s_lineFeed, Indent(pIndent));
            p = FormatParameterTypeIdentifierTrivia(p, pIndent);

            p = p.WithTrailingTrivia();
            ps[2 * i] = p;

            if (i + 1 < node.Parameters.Count)
                ps[2 * i + 1] = SyntaxFactory.Token(SyntaxKind.CommaToken);
        }

        return
            node
            .WithOpenParenToken(node.OpenParenToken.WithTrailingTrivia())
            .WithCloseParenToken(node.CloseParenToken.WithLeadingTrivia())
            .WithParameters(SyntaxFactory.SeparatedList<ParameterSyntax>(ps));
    }

    /// <summary>Normalizes spacing between a parameter type and identifier while preserving comments.</summary>
    private static ParameterSyntax FormatParameterTypeIdentifierTrivia(
        ParameterSyntax parameter,
        int parameterIndent)
    {
        if (parameter.Type is null)
            return parameter;

        var originalTrivia =
            parameter.Type.GetTrailingTrivia()
            .AddRange(parameter.Identifier.LeadingTrivia);

        SyntaxTriviaList typeTrailingTrivia;

        if (EndLineOf(parameter.Type) < LineOf(parameter.Identifier))
        {
            typeTrailingTrivia = RebuildLeading(originalTrivia, parameterIndent);
        }
        else
        {
            var preservedTrivia = StripWhitespace(originalTrivia);
            typeTrailingTrivia = new SyntaxTriviaList(s_space);

            if (preservedTrivia.Count > 0)
            {
                typeTrailingTrivia = typeTrailingTrivia.AddRange(preservedTrivia);

                if (!IsLineBreak(typeTrailingTrivia[^1]))
                    typeTrailingTrivia = typeTrailingTrivia.Add(s_space);
            }
        }

        return
            parameter
            .WithIdentifier(parameter.Identifier.WithLeadingTrivia())
            .WithType(parameter.Type.WithTrailingTrivia(typeTrailingTrivia));
    }

    // ──────────────────────────────────────────────────────────
    // Collection Expression
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a collection expression, choosing single-line or multi-line layout.</summary>
    private static CollectionExpressionSyntax FormatCollectionExpression(
        CollectionExpressionSyntax node,
        FormatContext ctx)
    {
        if (node.Elements.Count is 0)
            return node;

        // Check line length — if single line exceeds max, switch to multi-line
        var shouldBeMultiLine = LineEndColumn(node) > MaximumLineLength;

        if (!shouldBeMultiLine)
        {
            var openLine = LineOf(node.OpenBracketToken);
            var closeLine = LineOf(node.CloseBracketToken);

            if (openLine != closeLine)
            {
                if (LineOf(node.Elements[0]) != openLine || node.DescendantTrivia().Any(IsComment))
                    shouldBeMultiLine = true;

                for (var i = 1; i < node.Elements.Count && !shouldBeMultiLine; i++)
                {
                    if (LineOf(node.Elements[i]) != LineOf(node.Elements[0]))
                        shouldBeMultiLine = true;
                }

                foreach (var e in node.Elements)
                {
                    if (SpansMultipleLines(e))
                        shouldBeMultiLine = true;
                }
            }
        }

        if (shouldBeMultiLine)
            return FormatCollectionMultiLine(node, ctx);

        return FormatCollectionSingleLine(node);
    }

    /// <summary>Formats a collection expression on a single line.</summary>
    private static CollectionExpressionSyntax FormatCollectionSingleLine(CollectionExpressionSyntax node)
    {
        var trailingComma = node.Elements.SeparatorCount == node.Elements.Count;
        var elems = SeparatedItems(node.Elements.Count, trailingComma);
        var afterOpen = EnsureSpaceBeforeComments(StripWhitespace(node.OpenBracketToken.TrailingTrivia));

        for (var i = 0; i < node.Elements.Count; i++)
        {
            var e = node.Elements[i];
            e = i is 0 && afterOpen.Count is 0 ? e.WithLeadingTrivia() : e.WithLeadingTrivia(s_space);
            e = e.WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(e.GetTrailingTrivia())));
            SetSeparatedItem(elems, node.Elements, i, e);
        }

        if (trailingComma)
            elems[^1] = FormatComma(node.Elements.GetSeparator(node.Elements.Count - 1));

        return
            node
            .WithOpenBracketToken(node.OpenBracketToken.WithTrailingTrivia(afterOpen))
            .WithCloseBracketToken(node.CloseBracketToken.WithLeadingTrivia())
            .WithElements(SyntaxFactory.SeparatedList<CollectionElementSyntax>(elems));
    }

    /// <summary>
    /// Formats a collection expression across multiple lines. The original line
    /// grouping of single-line elements is preserved, as is the indentation of each
    /// group relative to the opening bracket. Multiline elements have line breaks
    /// both before and after them.
    /// </summary>
    private static CollectionExpressionSyntax FormatCollectionMultiLine(
        CollectionExpressionSyntax node,
        FormatContext ctx)
    {
        var trailingComma = node.Elements.SeparatorCount == node.Elements.Count;
        var elems = SeparatedItems(node.Elements.Count, trailingComma);

        var openBracketLevel =
            node.OpenBracketToken.GetLocation().GetLineSpan().StartLinePosition.Character / IndentSize;

        // Only preserve the author's original element grouping and indentation when
        // the collection was already laid out across multiple lines in the source.
        // A single-line collection that is being broken solely because it exceeds the
        // maximum line length is normalized to one element per line at the standard
        // indent.
        var sourceMultiLine =
            LineOf(node.OpenBracketToken) != LineOf(node.CloseBracketToken);

        var firstElementSharesOpenLine =
            LineOf(node.Elements[0].GetFirstToken()) == LineOf(node.OpenBracketToken);

        var indentInlineElements =
            node.Parent is ArgumentSyntax argument &&
            (sourceMultiLine || argument.NameColon is not null);

        var previousElementIndent = ctx.IndentLevel;
        var previousElementIsMultiline = false;

        for (var i = 0; i < node.Elements.Count; i++)
        {
            var e = node.Elements[i];
            var origLeading = e.GetLeadingTrivia();

            // Preserve the original element grouping: an element that shared a line
            // with the previous element in the source stays on the same line only
            // when both elements remain single-line after formatting.
            var sameLineAsPrev =
                sourceMultiLine &&
                i > 0 &&
                (LineOf(e) == EndLineOf(node.Elements[i - 1]) ||
                FollowsLeadingComma(node.Elements.GetSeparator(i - 1), e));

            // Preserve each group's indentation relative to the opening bracket,
            // not the source columns of subsequent items after a comma.
            var start = e.GetLocation().GetLineSpan().StartLinePosition;

            // An inline block comment at the beginning of a row is part of the
            // content. Its width must not become indentation on the next pass.
            foreach (var trivia in origLeading)
            {
                if (IsComment(trivia) && trivia.GetLocation().GetLineSpan().StartLinePosition.Line == start.Line)
                {
                    start = trivia.GetLocation().GetLineSpan().StartLinePosition;
                    break;
                }
            }

            var elemLevel = start.Character / IndentSize;

            var elemIndent =
                firstElementSharesOpenLine
                ?
                ctx.IndentLevel + (indentInlineElements ? 1 : 0)
                :
                sameLineAsPrev
                ?
                previousElementIndent
                :
                sourceMultiLine
                ?
                ctx.IndentLevel + Math.Max(0, elemLevel - openBracketLevel)
                :
                ctx.IndentLevel;

            previousElementIndent = elemIndent;

            if (e is ExpressionElementSyntax ee)
                e = ee.WithExpression((ExpressionSyntax)FormatNode(ee.Expression, elemIndent));

            else if (e is SpreadElementSyntax se)
            {
                var fmtExpr = (ExpressionSyntax)FormatNode(se.Expression, elemIndent);

                // If the spread operator and expression are split across lines,
                // join them so ..expr stays on the same line.
                if (HasLineBreak(se.OperatorToken.TrailingTrivia) ||
                    HasLineBreak(se.Expression.GetLeadingTrivia()))
                {
                    e =
                        se
                        .WithOperatorToken(se.OperatorToken.WithTrailingTrivia())
                        .WithExpression(fmtExpr.WithLeadingTrivia());
                }
                else
                {
                    e = se.WithExpression(fmtExpr);
                }
            }

            var elementIsMultiline = SpansMultipleLines(e.ToString());

            if (sameLineAsPrev && !previousElementIsMultiline && !elementIsMultiline)
            {
                // Grouped with the previous element on the same line: a single space
                // separates this element from the preceding comma.
                e = e.WithLeadingTrivia(s_space);
            }
            else
            {
                // Preserve blank lines between elements and around comments by
                // walking the original trivia and emitting one line break per
                // gap (max one blank line). Unlike EnsureLeadingBreaks, this
                // preserves the *position* of blank lines around comments rather
                // than collapsing them all before the first comment.
                var sepTrailingBreaksForGap =
                    i > 0
                    ?
                    CountLineBreaks(node.Elements.GetSeparator(i - 1).TrailingTrivia)
                    :
                    0;

                e =
                    e.WithLeadingTrivia(
                        RebuildLeadingTriviaPreservingBlanks(
                            origLeading,
                            sepTrailingBreaksForGap,
                            elemIndent));
            }

            previousElementIsMultiline = elementIsMultiline;

            var trailingTrivia =
                EnsureSpaceBeforeComments(
                    StripWhitespace(node.Elements[i].GetTrailingTrivia()));

            e = e.WithTrailingTrivia(trailingTrivia);

            if (e is ExpressionElementSyntax { Expression: LiteralExpressionSyntax literal } &&
                literal.Token.IsKind(SyntaxKind.MultiLineRawStringLiteralToken) ||
                e is ExpressionElementSyntax { Expression: InterpolatedStringExpressionSyntax interpolated } &&
                interpolated.StringStartToken.IsKind(SyntaxKind.InterpolatedMultiLineRawStringStartToken))
            {
                e = ReindentRawStringLiterals(e, elemIndent);
            }

            SetRowItem(elems, node.Elements, i, e, elemIndent);
        }

        var open = node.OpenBracketToken;
        var close = node.CloseBracketToken;

        var beforeClose =
            close.LeadingTrivia.Any(t => !IsWhitespace(t) && !IsLineBreak(t))
            ?
            FormatCloseDelimiterLeadingTriviaWithContentIndent(close.LeadingTrivia, ctx)
            :
            new SyntaxTriviaList(s_lineFeed, Indent(ctx.IndentLevel));

        return
            node
            .WithOpenBracketToken(
                open.WithTrailingTrivia(EnsureSpaceBeforeComments(StripWhitespace(open.TrailingTrivia))))
            .WithCloseBracketToken(close.WithLeadingTrivia(beforeClose))
            .WithElements(SyntaxFactory.SeparatedList<CollectionElementSyntax>(elems));
    }

    // ──────────────────────────────────────────────────────────
    // With Expression
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats a with expression, normalizing spacing around the <c>with</c> keyword and formatting its initializer.</summary>
    private static WithExpressionSyntax FormatWithExpression(WithExpressionSyntax node, FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);
        fmtExpr = fmtExpr.WithTrailingTrivia();

        var fmtInit = FormatInitializerExpression(node.Initializer, ctx);

        var initializerStartsOnNewLine =
            LineOf(node.Initializer.OpenBraceToken) > LineOf(node.WithKeyword) ||
            SpansMultipleLines(fmtInit.ToFullString());

        if (initializerStartsOnNewLine)
        {
            fmtInit =
                fmtInit.WithOpenBraceToken(
                    fmtInit.OpenBraceToken.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel)));
        }

        var withTrailing = initializerStartsOnNewLine ? [] : new SyntaxTriviaList(s_space);

        var withLeading =
            EndLineOf(node.Expression) < LineOf(node.WithKeyword)
            ?
            new SyntaxTriviaList(s_lineFeed, Indent(ctx.IndentLevel))
            :
            new SyntaxTriviaList(s_space);

        var withKw = node.WithKeyword.WithLeadingTrivia(withLeading).WithTrailingTrivia(withTrailing);

        return node.Update(fmtExpr, withKw, fmtInit);
    }

    // ──────────────────────────────────────────────────────────
    // Initializer Expression
    // ──────────────────────────────────────────────────────────

    // Array rows made of one kind of literal carry the same grouping information
    // as collection expressions. A long row or a trailing comment should not
    // turn a table into one item per line.
    private static bool HasLiteralRows(SeparatedSyntaxList<ExpressionSyntax> items)
    {
        if (items.Count < 2 || LineOf(items[0]) == LineOf(items[^1]))
            return false;

        var kind = SyntaxKind.None;

        foreach (var item in items)
        {
            if (SpansMultipleLines(item))
                return false;

            var value =
                item is PrefixUnaryExpressionSyntax unary &&
                unary.Kind() is SyntaxKind.UnaryMinusExpression or SyntaxKind.UnaryPlusExpression &&
                unary.Operand.IsKind(SyntaxKind.NumericLiteralExpression)
                ?
                unary.Operand
                :
                item;

            if (value is not LiteralExpressionSyntax literal)
                return false;

            var current =
                literal.IsKind(SyntaxKind.FalseLiteralExpression) ? SyntaxKind.TrueLiteralExpression : literal.Kind();

            if (kind is not SyntaxKind.None && current != kind)
                return false;

            kind = current;
        }

        return true;
    }

    /// <summary>Formats an initializer expression with multi-line layout when needed.</summary>
    private static InitializerExpressionSyntax FormatInitializerExpression(
        InitializerExpressionSyntax node,
        FormatContext ctx)
    {
        if (node.Expressions.Count is 0)
            return node;

        var sourceMultiLine = SpansMultipleLines(node);
        var initializerStart = node.GetLocation().GetLineSpan().StartLinePosition;
        var ownerStart = node.Parent?.GetLocation().GetLineSpan().StartLinePosition ?? initializerStart;
        var ownerColumn = ownerStart.Line == initializerStart.Line ? ownerStart.Character : initializerStart.Character;

        var exceedsLine =
            !sourceMultiLine &&
            LineEndColumn(node) - ownerColumn + ctx.EffectiveColumn > MaximumLineLength;

        if (!sourceMultiLine && !exceedsLine &&
            (node.Parent is not (ObjectCreationExpressionSyntax or ImplicitObjectCreationExpressionSyntax) ||
            LineOf(node.OpenBraceToken) == LineOf(node.OpenBraceToken.GetPreviousToken())))
        {
            return node;
        }

        var ci = ctx.IndentLevel + 1;

        var preserveLiteralRows =
            sourceMultiLine &&
            node.Kind() is SyntaxKind.ArrayInitializerExpression or SyntaxKind.CollectionInitializerExpression &&
            HasLiteralRows(node.Expressions);

        var trailingComma = node.Expressions.SeparatorCount == node.Expressions.Count;
        var exprs = SeparatedItems(node.Expressions.Count, trailingComma);

        for (var i = 0; i < node.Expressions.Count; i++)
        {
            var origLeading = node.Expressions[i].GetLeadingTrivia();

            var sameLineAsPrevious =
                sourceMultiLine &&
                i > 0 &&
                ((LineOf(node.Expressions[i]) == EndLineOf(node.Expressions[i - 1]) &&
                (preserveLiteralRows || LineEndColumn(node.Expressions[i]) <= MaximumLineLength)) ||
                FollowsLeadingComma(node.Expressions.GetSeparator(i - 1), node.Expressions[i]));

            var e = (ExpressionSyntax)FormatNode(node.Expressions[i], ci);

            if (sameLineAsPrevious)
            {
                e = e.WithLeadingTrivia(s_space);
            }
            else
            {
                var sepTrailingBreaksForGap =
                    i is 0
                    ?
                    CountLineBreaks(node.OpenBraceToken.TrailingTrivia)
                    :
                    CountLineBreaks(node.Expressions.GetSeparator(i - 1).TrailingTrivia);

                e =
                    e.WithLeadingTrivia(
                        RebuildLeadingTriviaPreservingBlanks(
                            i is 0
                            ?
                            StripWhitespace(node.OpenBraceToken.TrailingTrivia).AddRange(origLeading)
                            :
                            origLeading,
                            sepTrailingBreaksForGap,
                            ci));
            }

            e =
                e.WithTrailingTrivia(
                    EnsureSpaceBeforeComments(StripWhitespace(node.Expressions[i].GetTrailingTrivia())));

            if (e is LiteralExpressionSyntax lit &&
                lit.Token.IsKind(SyntaxKind.MultiLineRawStringLiteralToken))
            {
                e = ReindentRawStringLiterals(e, ci);
            }

            SetRowItem(exprs, node.Expressions, i, e, ci);
        }

        // Multi-line initializer: always place the open brace on its own line.
        // Using FormatOpenBrace is unreliable here because GetPreviousToken()
        // reflects the original tree, which may differ between passes.
        var openLeadingTrivia = node.OpenBraceToken.LeadingTrivia;

        if (node.Parent is
            ObjectCreationExpressionSyntax { ArgumentList: not null } or
            ImplicitObjectCreationExpressionSyntax)
        {
            openLeadingTrivia =
                node.OpenBraceToken.GetPreviousToken().TrailingTrivia.AddRange(openLeadingTrivia);
        }

        var openBrace =
            node.OpenBraceToken
            .WithLeadingTrivia(RebuildLeadingTriviaPreservingBlanks(openLeadingTrivia, 0, ctx.IndentLevel))
            .WithTrailingTrivia();

        var closeLeadingTrivia = node.CloseBraceToken.LeadingTrivia;

        var trailingSeparatorBreaks =
            trailingComma
            ?
            CountLineBreaks(node.Expressions.GetSeparator(node.Expressions.Count - 1).TrailingTrivia)
            :
            CountLineBreaks(node.Expressions[^1].GetTrailingTrivia());

        var close =
            closeLeadingTrivia.Any(t => !IsWhitespace(t) && !IsLineBreak(t))
            ?
            node.CloseBraceToken
            .WithLeadingTrivia(FormatCloseDelimiterLeadingTriviaWithContentIndent(closeLeadingTrivia, ctx))
            .WithTrailingTrivia()
            :
            node.CloseBraceToken
            .WithLeadingTrivia(
                RebuildLeadingTriviaPreservingBlanks(
                    closeLeadingTrivia,
                    trailingSeparatorBreaks,
                    ctx.IndentLevel))
            .WithTrailingTrivia();

        return
            node.WithOpenBraceToken(openBrace).WithCloseBraceToken(close)
            .WithExpressions(SyntaxFactory.SeparatedList<ExpressionSyntax>(exprs));
    }

    /// <summary>
    /// Formats closing delimiter trivia that contains comments or directives so the
    /// trivia stays indented like the items while the delimiter itself keeps the
    /// outer indentation level.
    /// </summary>
    private static SyntaxTriviaList FormatCloseDelimiterLeadingTriviaWithContentIndent(
        SyntaxTriviaList leadingTrivia,
        FormatContext ctx)
    {
        // Keep a visual separator between the last initializer item and a trailing
        // comment block that conceptually stands in for omitted items.
        var minBreaks =
            leadingTrivia.Any(IsComment)
            ?
            2
            :
            Math.Max(1, CountLeadingBreaksBeforeFirstContent(leadingTrivia));

        var closeLeading = EnsureLeadingBreaks(leadingTrivia, minBreaks, ctx.IndentLevel + 1);
        var closeLeadingList = closeLeading.ToList();

        if (closeLeadingList.Count > 0 && IsWhitespace(closeLeadingList[^1]))
            closeLeadingList[^1] = Indent(ctx.IndentLevel);

        return [.. closeLeadingList];
    }

    // ──────────────────────────────────────────────────────────
    // Expression formatting
    // ──────────────────────────────────────────────────────────

    /// <summary>Formats an arrow (=&gt;) expression clause, breaking to a new line when needed.</summary>
    private static ArrowExpressionClauseSyntax FormatArrowExpressionClause(
        ArrowExpressionClauseSyntax node,
        FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx.Indented());
        var arrowLine = LineOf(node.ArrowToken);
        var exprLine = LineOf(node.Expression);

        if (arrowLine != exprLine)
        {
            var origLeading = node.Expression.GetLeadingTrivia();

            // Multiline comments have specific internal formatting (blank lines,
            // non-standard indentation) that should be preserved as-is.
            if (origLeading.Any(t => t.IsKind(SyntaxKind.MultiLineCommentTrivia)))
            {
                var leading = origLeading;

                // Ensure a line break between => and the comment if there isn't one already
                if (origLeading.Count is 0 || !IsLineBreak(origLeading[0]))
                    leading = new SyntaxTriviaList(s_lineFeed).AddRange(origLeading);

                return
                    node.WithArrowToken(node.ArrowToken.WithTrailingTrivia())
                    .WithExpression(fmtExpr.WithLeadingTrivia(leading));
            }

            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(origLeading, 1, ctx.IndentLevel + 1));

            return node.WithArrowToken(node.ArrowToken.WithTrailingTrivia()).WithExpression(fmtExpr);
        }

        if (LineEndColumn(node) > MaximumLineLength ||
            SpansMultipleLines(fmtExpr.ToString().Trim()))
        {
            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));

            return node.WithArrowToken(node.ArrowToken.WithTrailingTrivia()).WithExpression(fmtExpr);
        }

        return node.WithExpression(fmtExpr);
    }

    /// <summary>Formats an equals-value clause, breaking to a new line when needed.</summary>
    private static EqualsValueClauseSyntax FormatEqualsValueClause(EqualsValueClauseSyntax node, FormatContext ctx)
    {
        var originalHasBreak = LineOf(node.Value) > LineOf(node.EqualsToken);

        // Check line length on the original node
        var exceedsLine = LineEndColumn(node) > MaximumLineLength;

        // Outer-first line breaking: if the line exceeds max and the value is still
        // on the same line as '=', break at '=' first without formatting inner content.
        // The multi-pass convergence will handle inner formatting in the next pass,
        // where the value will be on a shorter line.
        if (exceedsLine && !originalHasBreak)
        {
            var value =
                node.Value.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Value.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));

            return node.WithEqualsToken(node.EqualsToken.WithTrailingTrivia()).WithValue(value);
        }

        // When the value was originally on a new line but over-indented, detect
        // the excess and re-indent internal lines (member-access dots, etc.)
        // before formatting. This normalizes deep indentation in a single pass.
        var valueForFormat = node.Value;

        if (originalHasBreak)
        {
            var valLoc = node.Value.GetLocation();

            if (valLoc != Location.None)
            {
                var valCol = valLoc.GetLineSpan().StartLinePosition.Character;
                var expectedCol = (ctx.IndentLevel + 1) * IndentSize;

                if (valCol > expectedCol)
                {
                    var excess = valCol - expectedCol;
                    var valueFullText = node.Value.ToFullString();

                    // Strip excess indent from each line
                    var lines = valueFullText.Split('\n');

                    for (var li = 0; li < lines.Length; li++)
                    {
                        var stripped = 0;

                        while (stripped < excess && stripped < lines[li].Length && lines[li][stripped] is ' ')
                        {
                            stripped++;
                        }

                        if (stripped > 0)
                            lines[li] = lines[li][stripped..];
                    }

                    var fixedText = string.Join("\n", lines);

                    // Re-parse the corrected text as an expression
                    var reparsed = SyntaxFactory.ParseExpression(fixedText);

                    if (!reparsed.ContainsDiagnostics)
                        valueForFormat = reparsed;
                }
            }
        }

        var fmtValue = (ExpressionSyntax)FormatNode(valueForFormat, ctx.Indented());
        var valueText = fmtValue.ToFullString().Trim();
        var isMultiLine = SpansMultipleLines(valueText);

        if (isMultiLine || originalHasBreak)
        {
            fmtValue =
                fmtValue.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Value.GetLeadingTrivia(), 1, ctx.IndentLevel + 1));

            return node.WithEqualsToken(node.EqualsToken.WithTrailingTrivia()).WithValue(fmtValue);
        }

        return
            node.WithEqualsToken(
                node.EqualsToken
                .WithTrailingTrivia(s_space))
            .WithValue(fmtValue.WithLeadingTrivia());
    }

    /// <summary>Formats a ternary conditional expression with multi-line layout when needed.</summary>
    private static ConditionalExpressionSyntax FormatConditionalExpression(
        ConditionalExpressionSyntax node,
        FormatContext ctx)
    {
        var isMultiLine = SpansMultipleLines(node);

        if (!isMultiLine)
        {
            if (LineEndColumn(node) > MaximumLineLength)
            {
                // Refine using effective column: when an outer break has already
                // shortened the effective position, check if the expression fits
                // at its effective column.
                var firstLineText = FirstLine(node.ToString().AsSpan().Trim()).TrimEnd();

                if (ctx.EffectiveColumn + firstLineText.Length >= MaximumLineLength)
                    isMultiLine = true;
            }
        }

        if (!isMultiLine)
            return node;

        var ci = Indent(ctx.IndentLevel);
        var fmtCond = (ExpressionSyntax)FormatNode(node.Condition, ctx);
        var fmtTrue = (ExpressionSyntax)FormatNode(node.WhenTrue, ctx);
        var fmtFalse = (ExpressionSyntax)FormatNode(node.WhenFalse, ctx);

        return
            node
            .WithCondition(fmtCond.WithTrailingTrivia())
            .WithQuestionToken(
                node.QuestionToken.WithLeadingTrivia(s_lineFeed, ci)
                .WithTrailingTrivia())
            .WithWhenTrue(
                fmtTrue.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.WhenTrue.GetLeadingTrivia(), 1, ctx.IndentLevel))
                .WithTrailingTrivia(
                    EnsureSpaceBeforeComments(StripWhitespace(node.WhenTrue.GetTrailingTrivia()))))
            .WithColonToken(
                node.ColonToken.WithLeadingTrivia(s_lineFeed, ci)
                .WithTrailingTrivia(
                    EnsureSpaceBeforeComments(StripWhitespace(node.ColonToken.TrailingTrivia))))
            .WithWhenFalse(
                fmtFalse.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.WhenFalse.GetLeadingTrivia(), 1, ctx.IndentLevel)));
    }

    /// <summary>Formats a switch expression with arms on separate lines.</summary>
    private static SwitchExpressionSyntax FormatSwitchExpression(SwitchExpressionSyntax node, FormatContext ctx)
    {
        var armIndent = ctx.IndentLevel + 1;
        var trailingComma = node.Arms.Count > 0 && node.Arms.SeparatorCount == node.Arms.Count;
        var arms = SeparatedItems(node.Arms.Count, trailingComma);

        for (var i = 0; i < node.Arms.Count; i++)
        {
            var arm = FormatSwitchExpressionArm(node.Arms[i], ctx.Indented());

            var needsBlank =
                i > 0 &&
                (SpansMultipleLines(node.Arms[i - 1]) || SpansMultipleLines(node.Arms[i]) ||
                node.Arms[i].Pattern is
                DiscardPatternSyntax ||
                node.Arms[i - 1].Pattern is
                DiscardPatternSyntax);

            var minBreaks = needsBlank ? 2 : 1;
            // Preserve existing blank lines from original source:
            // A blank line between arms is represented by total line breaks >= 2
            // across the preceding separator's trailing trivia and the arm's leading trivia.
            if (i > 0)
            {
                var origBreaks =
                    CountLineBreaks(node.Arms[i].GetLeadingTrivia()) +
                    CountLineBreaks(node.Arms.GetSeparator(i - 1).TrailingTrivia);

                if (origBreaks >= 2 && minBreaks < 2)
                    minBreaks = 2;
            }

            var origLeading = node.Arms[i].GetLeadingTrivia();
            var armTrivia = EnsureLeadingBreaks(origLeading, minBreaks, armIndent);

            // Preserve blank line after the last comment in the arm's leading trivia.
            // This handles cases like "// More specific gets a higher rank\n\n arm_code".
            if (HasBlankLineAfterLastComment(origLeading))
            {
                var triviaList = armTrivia.ToList();

                // Insert an extra line break before the final indent
                if (triviaList.Count >= 1)
                    triviaList.Insert(triviaList.Count - 1, s_lineFeed);

                armTrivia = [.. triviaList];
            }

            arm = arm.WithLeadingTrivia(armTrivia);
            SetSeparatedItem(arms, node.Arms, i, arm);
        }

        // Preserve trailing comma if original had one
        if (trailingComma)
        {
            var trailingTrivia = StripWhitespace(node.Arms.GetSeparator(node.Arms.Count - 1).TrailingTrivia);

            // Add space before comments, strip trailing line breaks
            var adjusted = new List<SyntaxTrivia>();

            foreach (var t in trailingTrivia)
            {
                if (IsComment(t))
                {
                    adjusted.Add(s_space);
                }

                if (!IsLineBreak(t))
                    adjusted.Add(t);
            }

            arms[^1] =
                SyntaxFactory.Token(SyntaxKind.CommaToken)
                .WithTrailingTrivia(new SyntaxTriviaList(adjusted));
        }

        var open = node.OpenBraceToken.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel)).WithTrailingTrivia();
        var close = node.CloseBraceToken.WithLeadingTrivia(s_lineFeed, Indent(ctx.IndentLevel)).WithTrailingTrivia();
        // Normalize switch keyword: exactly one space before, no trailing
        var sw = node.SwitchKeyword.WithLeadingTrivia(s_space).WithTrailingTrivia();
        // Normalize governing expression trailing trivia
        var govExpr = node.GoverningExpression.WithTrailingTrivia();

        return
            node.WithGoverningExpression(govExpr).WithSwitchKeyword(sw)
            .WithOpenBraceToken(open).WithCloseBraceToken(close)
            .WithArms(SyntaxFactory.SeparatedList<SwitchExpressionArmSyntax>(arms));
    }

    /// <summary>Formats a binary pattern (e.g. <c>int or string or double</c>) with consistent indentation.</summary>
    private static BinaryPatternSyntax FormatBinaryPattern(BinaryPatternSyntax node, FormatContext ctx)
    {
        var fmtLeft = (PatternSyntax)FormatNode(node.Left, ctx);
        fmtLeft = fmtLeft.WithTrailingTrivia();
        var fmtRight = (PatternSyntax)FormatNode(node.Right, ctx);

        var opLine = LineOf(node.OperatorToken);
        var rightLine = LineOf(node.Right);

        var opLeading =
            opLine > EndLineOf(node.Left)
            ?
            EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, ctx.IndentLevel)
            :
            new SyntaxTriviaList(s_space);

        if (rightLine > opLine)
        {
            fmtRight =
                fmtRight.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Right.GetLeadingTrivia(), 1, ctx.IndentLevel));

            return
                node.WithLeft(fmtLeft)
                .WithOperatorToken(node.OperatorToken.WithLeadingTrivia(opLeading).WithTrailingTrivia())
                .WithRight(fmtRight);
        }

        return
            node.WithLeft(fmtLeft)
            .WithOperatorToken(node.OperatorToken.WithLeadingTrivia(opLeading).WithTrailingTrivia(s_space))
            .WithRight(fmtRight.WithLeadingTrivia());
    }

    /// <summary>Formats a single switch expression arm with correct spacing and line breaks.</summary>
    private static SwitchExpressionArmSyntax FormatSwitchExpressionArm(
        SwitchExpressionArmSyntax node,
        FormatContext ctx)
    {
        var exprForFormat = NormalizeExpressionIndent(node.Expression, ctx.IndentLevel, uniformIndent: true);
        var fmtExpr = (ExpressionSyntax)FormatNode(exprForFormat, ctx);

        var putOnNewLine =
            node.Expression is ThrowExpressionSyntax || SpansMultipleLines(node) ||
            node.Pattern is DiscardPatternSyntax;

        // Also check line length
        if (!putOnNewLine)
        {
            if (LineEndColumn(node) > MaximumLineLength)
                putOnNewLine = true;
        }

        // Normalize pattern trailing trivia: preserve space before when clause
        var pattern = (PatternSyntax)FormatNode(node.Pattern, ctx);

        pattern =
            node.WhenClause is not null
            ?
            pattern.WithTrailingTrivia(s_space)
            :
            pattern.WithTrailingTrivia();

        // Normalize when clause trailing trivia to avoid extra spaces before =>
        var whenClause = node.WhenClause;

        if (whenClause is not null)
        {
            var fmtCond = (ExpressionSyntax)FormatNode(whenClause.Condition, ctx);

            whenClause =
                whenClause
                .WithWhenKeyword(whenClause.WhenKeyword.WithLeadingTrivia().WithTrailingTrivia(s_space))
                .WithCondition(fmtCond.WithLeadingTrivia().WithTrailingTrivia());
        }

        if (putOnNewLine)
        {
            fmtExpr =
                fmtExpr
                .WithLeadingTrivia(EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, ctx.IndentLevel))
                .WithTrailingTrivia(StripWhitespace(node.Expression.GetTrailingTrivia()));

            return
                node
                .WithPattern(pattern)
                .WithWhenClause(whenClause)
                .WithEqualsGreaterThanToken(node.EqualsGreaterThanToken.WithLeadingTrivia(s_space).WithTrailingTrivia())
                .WithExpression(fmtExpr);
        }

        return
            node
            .WithPattern(pattern)
            .WithWhenClause(whenClause)
            .WithEqualsGreaterThanToken(
                node.EqualsGreaterThanToken
                .WithLeadingTrivia(s_space)
                .WithTrailingTrivia(s_space))
            .WithExpression(
                fmtExpr.WithLeadingTrivia()
                .WithTrailingTrivia(StripWhitespace(node.Expression.GetTrailingTrivia())));
    }

    /// <summary>Formats a member access expression, breaking at dots when lines are too long.</summary>
    private static MemberAccessExpressionSyntax FormatMemberAccessExpression(
        MemberAccessExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);
        var exprEnd = EndLineOf(node.Expression);
        var dotLine = LineOf(node.OperatorToken);

        if (exprEnd != dotLine)
        {
            // The original source had the dot on a later line than the expression.
            // If an invocation to the RIGHT of this dot (i.e., one of node's
            // ancestors in the chain) has an argument list that spans multiple
            // lines (e.g., a multi-line raw string argument), and the entire
            // chain up to that opening paren would fit at the current indent,
            // collapse any user-introduced dot breaks at this dot: the argument-
            // list break that follows already provides the visual separation.
            //
            // A multi-line argument that appears to the LEFT of this dot (in an
            // invocation that is the expression-descendant of this dot) does NOT
            // qualify — in that case the user-introduced break sits after the
            // multi-line argument and is preserved as readable chain layout.
            {
                SyntaxNode chainTop = node;
                var walk = node.Parent;

                while (walk is InvocationExpressionSyntax or MemberAccessExpressionSyntax)
                {
                    chainTop = walk;
                    walk = walk.Parent;
                }

                var rightSideHasMultiLineRawString = false;

                {
                    var cur = node.Parent;

                    while (cur is InvocationExpressionSyntax or MemberAccessExpressionSyntax)
                    {
                        if (cur is InvocationExpressionSyntax ancInv &&
                            ArgumentListContainsMultiLineRawStringLiteral(ancInv.ArgumentList))
                        {
                            rightSideHasMultiLineRawString = true;
                            break;
                        }

                        cur = cur.Parent;
                    }
                }

                if (rightSideHasMultiLineRawString)
                {
                    var chainHeadWidth = ComputeChainHeadWidth(chainTop);

                    if (ctx.IndentLevel * IndentSize + chainHeadWidth <= MaximumLineLength)
                    {
                        // Collapse the dot break: strip the line break from the
                        // operator's leading trivia so the dot stays on the same
                        // line as the expression.
                        return
                            node.WithExpression(
                                fmtExpr.WithTrailingTrivia(
                                    StripWhitespace(node.Expression.GetTrailingTrivia())))
                            .WithOperatorToken(
                                node.OperatorToken.WithLeadingTrivia().WithTrailingTrivia());
                    }
                }
            }

            var dotIndent = GetMemberAccessContinuationIndent(node, ctx);

            return
                node.WithExpression(
                    fmtExpr.WithTrailingTrivia(
                        EnsureSpaceBeforeComments(StripWhitespace(node.Expression.GetTrailingTrivia()))))
                .WithOperatorToken(
                    node.OperatorToken
                    .WithLeadingTrivia(EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, dotIndent))
                    .WithTrailingTrivia());
        }

        // Check line length — only break at dots after complex expressions (chains)
        if (LineEndColumn(node) > MaximumLineLength)
        {
            // If the full chain (walking up through invocations and member accesses)
            // would fit at the current indent, skip the break.
            {
                SyntaxNode checkNode = node;
                var current = node.Parent;

                while (current is InvocationExpressionSyntax or MemberAccessExpressionSyntax)
                {
                    checkNode = current;
                    current = current.Parent;
                }

                var checkWidth = checkNode.ToString().Trim().Length;

                if (ctx.IndentLevel * IndentSize + checkWidth <= MaximumLineLength)
                    return node.WithExpression(fmtExpr);
            }

            // If the outermost invocation in this chain would fit when only
            // its argument list handles line breaking, skip the dot break here.
            {
                SyntaxNode? topInvocation = null;
                var walk = node.Parent;

                while (walk is MemberAccessExpressionSyntax)
                {
                    walk = walk.Parent;
                }

                if (walk is InvocationExpressionSyntax)
                {
                    topInvocation = walk;
                    walk = walk.Parent;

                    while (walk is MemberAccessExpressionSyntax or InvocationExpressionSyntax)
                    {
                        if (walk is InvocationExpressionSyntax)
                            topInvocation = walk;

                        walk = walk.Parent;
                    }
                }

                if (topInvocation is InvocationExpressionSyntax topInv)
                {
                    // Chain width = indent + expression text + opening paren "("
                    var chainWidth =
                        ctx.IndentLevel * IndentSize +
                        topInv.Expression.ToString().TrimEnd().Length + 1;

                    if (chainWidth <= MaximumLineLength)
                        return node.WithExpression(fmtExpr);
                }
            }

            // Only break if expression is complex (invocation, member access chain)
            if (node.Expression is
                InvocationExpressionSyntax or MemberAccessExpressionSyntax or
                ElementAccessExpressionSyntax or ConditionalAccessExpressionSyntax)
            {
                var dotBreakIndent = GetMemberAccessContinuationIndent(node, ctx);

                // If inner formatting already introduced line breaks, the last line of
                // the formatted expression might now fit. Check whether a break is still
                // needed before introducing one at this level.
                if (SpansMultipleLines(fmtExpr))
                {
                    // When the formatted expression is a multi-line invocation (args
                    // were broken to multiple lines), always break at the dot for
                    // readability — the chain continuation shouldn't trail after a
                    // multi-line argument list.
                    if (fmtExpr is InvocationExpressionSyntax fmtInv &&
                        SpansMultipleLines(fmtInv.ArgumentList))
                    {
                        return
                            node.WithExpression(
                                fmtExpr.WithTrailingTrivia(
                                    EnsureSpaceBeforeComments(StripWhitespace(node.Expression.GetTrailingTrivia()))))
                            .WithOperatorToken(
                                node.OperatorToken
                                .WithLeadingTrivia(
                                    EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, dotBreakIndent))
                                .WithTrailingTrivia());
                    }

                    // Check if last line of formatted expression + dot + name fits
                    var fmtText = fmtExpr.ToFullString();

                    var lastNewline = fmtText.LastIndexOf('\n');

                    var lastLineLen =
                        lastNewline >= 0
                        ?
                        fmtText[(lastNewline + 1)..].TrimEnd().Length
                        :
                        fmtText.TrimEnd().Length;

                    var suffixLen = node.OperatorToken.Text.Length + node.Name.ToString().Length;

                    // If the parent is an invocation, also account for its argument
                    // list — the arguments will appear on the same last line.
                    if (node.Parent is InvocationExpressionSyntax parentInv)
                    {
                        suffixLen += FirstLine(parentInv.ArgumentList.ToString().AsSpan().Trim()).Length;
                    }

                    if (lastLineLen + suffixLen <= MaximumLineLength)
                    {
                        // Last line fits with the dot+name — no break needed at this level
                        return node.WithExpression(fmtExpr);
                    }

                    // Still too long — break the dot at the chain's indent level
                    return
                        node.WithExpression(
                            fmtExpr.WithTrailingTrivia(
                                EnsureSpaceBeforeComments(StripWhitespace(node.Expression.GetTrailingTrivia()))))
                        .WithOperatorToken(
                            node.OperatorToken
                            .WithLeadingTrivia(EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, dotBreakIndent))
                            .WithTrailingTrivia());
                }

                return
                    node.WithExpression(fmtExpr)
                    .WithOperatorToken(
                        node.OperatorToken
                        .WithLeadingTrivia(EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, dotBreakIndent))
                        .WithTrailingTrivia());
            }
        }

        return node.WithExpression(fmtExpr);
    }

    /// <summary>Formats a conditional access expression, preserving a break before the operator.</summary>
    private static ConditionalAccessExpressionSyntax FormatConditionalAccessExpression(
        ConditionalAccessExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);

        if (EndLineOf(node.Expression) != LineOf(node.OperatorToken))
        {
            var operatorIndent = GetMemberAccessContinuationIndent(node, ctx);

            return
                node.WithExpression(
                    fmtExpr.WithTrailingTrivia(
                        EnsureSpaceBeforeComments(StripWhitespace(node.Expression.GetTrailingTrivia()))))
                .WithOperatorToken(
                    node.OperatorToken
                    .WithLeadingTrivia(EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, operatorIndent))
                    .WithTrailingTrivia());
        }

        return node.WithExpression(fmtExpr);
    }

    /// <summary>
    /// Returns true if any invocation in the given chain (a tree of nested
    /// MemberAccessExpression and InvocationExpression nodes) has an argument
    /// list containing a multi-line raw string literal token. Multi-line string
    /// literals in argument position force a break at the open paren, so
    /// preserving any earlier dot breaks in the chain becomes redundant noise.
    /// </summary>
    private static bool ChainContainsMultiLineArgumentList(SyntaxNode chainNode)
    {
        switch (chainNode)
        {
            case InvocationExpressionSyntax inv:
                if (ArgumentListContainsMultiLineRawStringLiteral(inv.ArgumentList))
                    return true;

                return ChainContainsMultiLineArgumentList(inv.Expression);

            case MemberAccessExpressionSyntax ma:
                return ChainContainsMultiLineArgumentList(ma.Expression);

            default:
                return false;
        }
    }

    /// <summary>
    /// Returns true if the argument list contains at least one multi-line raw
    /// string literal token directly as an argument (or wrapped only in trivial
    /// expression nodes such as parenthesized expressions or casts).
    /// </summary>
    private static bool ArgumentListContainsMultiLineRawStringLiteral(ArgumentListSyntax argList)
    {
        foreach (var arg in argList.Arguments)
        {
            var expr = arg.Expression;

            while (expr is ParenthesizedExpressionSyntax paren)
            {
                expr = paren.Expression;
            }

            if (expr is LiteralExpressionSyntax lit &&
                lit.Token.IsKind(SyntaxKind.MultiLineRawStringLiteralToken))
            {
                return true;
            }
        }

        return false;
    }

    /// <summary>
    /// Computes the width of the leading single-line portion of a member-access /
    /// invocation chain. Walks the chain from the leftmost expression to the right,
    /// stopping just before the first invocation whose argument list spans multiple
    /// lines in the original source. The returned width includes the open paren of
    /// that stopping invocation (so callers can compare against MaximumLineLength to
    /// decide whether the entire chain head fits on one line).
    /// </summary>
    private static int ComputeChainHeadWidth(SyntaxNode chainTop)
    {
        // Build the head text by descending from chainTop to the leftmost atom and
        // walking back up, concatenating each segment.
        // Easier: render chainTop to a single line and stop at the first multi-line
        // argument list.

        var sb = new System.Text.StringBuilder();
        AppendChainHead(chainTop, sb);
        return sb.Length;
    }

    private static void AppendChainHead(SyntaxNode node, System.Text.StringBuilder sb)
    {
        switch (node)
        {
            case InvocationExpressionSyntax inv:
                AppendChainHead(inv.Expression, sb);
                sb.Append('(');
                // Stop here if the argument list is multi-line; otherwise inline it.
                if (SpansMultipleLines(inv.ArgumentList))
                    return;

                {
                    var argsText = inv.ArgumentList.ToString();
                    // strip surrounding parens, we already added the open
                    if (argsText.StartsWith("(") && argsText.EndsWith(")"))
                        argsText = argsText[1..^1];

                    sb.Append(argsText);
                    sb.Append(')');
                }

                return;

            case MemberAccessExpressionSyntax ma:
                AppendChainHead(ma.Expression, sb);
                sb.Append(ma.OperatorToken.Text);
                sb.Append(ma.Name.ToString());
                return;

            default:

                // Leaf or non-chain node: render trimmed first line.
                {
                    var text = node.ToString().Trim();
                    var nl = text.IndexOf('\n');
                    sb.Append(nl >= 0 ? text[..nl].TrimEnd() : text);
                }

                return;
        }
    }

    /// <summary>
    /// Determines the indent for a broken member-access continuation.
    /// Standalone expression statements get one additional level; chains already
    /// nested under another continuation context align with that outer context.
    /// </summary>
    private static int GetMemberAccessContinuationIndent(
        ExpressionSyntax node,
        FormatContext ctx)
    {
        SyntaxNode chainTop = node;

        while (chainTop.Parent is
            MemberAccessExpressionSyntax or InvocationExpressionSyntax or
            ElementAccessExpressionSyntax or ConditionalAccessExpressionSyntax)
        {
            chainTop = chainTop.Parent;
        }

        if (chainTop.Parent is ExpressionStatementSyntax or IfStatementSyntax)
            return ctx.IndentLevel + 1;

        // The source expression of a foreach statement: the chain continuation
        // aligns one level deeper than the foreach when the chain head sits inline
        // after `in`; if the head was placed on its own line, align with the head
        // (which the parent already positioned at ctx.IndentLevel).
        if (chainTop.Parent is CommonForEachStatementSyntax forEachParent &&
            forEachParent.Expression == chainTop)
        {
            var headOnOwnLine = LineOf(chainTop.GetFirstToken()) > LineOf(forEachParent.InKeyword);
            return headOnOwnLine ? ctx.IndentLevel : ctx.IndentLevel + 1;
        }

        // Also recognize chains that appear inside an `if` condition wrapped in
        // binary/parenthesized/prefix-unary expressions (e.g. `if (chain.Count > 0)`).
        // Align the continuation with the chain head: when the head sits inline
        // (e.g. `if (chain`), indent one level deeper; when the head was placed on
        // its own line (e.g. the right operand of a multi-line `&&`), align with the
        // head's own indent level which the parent already set to ctx.IndentLevel.
        var ancestor = chainTop.Parent;

        while (ancestor is
            BinaryExpressionSyntax or ParenthesizedExpressionSyntax or
            PrefixUnaryExpressionSyntax)
        {
            ancestor = ancestor.Parent;
        }

        if (ancestor is IfStatementSyntax ifAncestor)
        {
            var headOnOwnLine = LineOf(chainTop.GetFirstToken()) > LineOf(ifAncestor.IfKeyword);
            return headOnOwnLine ? ctx.IndentLevel : ctx.IndentLevel + 1;
        }

        return ctx.IndentLevel;
    }

    /// <summary>Formats an invocation expression, including its argument list.</summary>
    private static InvocationExpressionSyntax FormatInvocationExpression(
        InvocationExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, ctx);
        var fmtArgs = FormatArgumentList(node.ArgumentList, ctx);

        // Preserve line break before argument list's open paren when it was on a
        // separate line from the expression (e.g., invocation of expression result:
        // expr\n    ([args])).
        // For invocations on return values (expression is InvocationExpressionSyntax),
        // collapse the open paren to the same line when the argument list is multiline
        // — the first arg will be on the next line anyway. When the args are single-line,
        // preserve the line break to avoid exceeding line length.
        var origExprEnd = EndLineOf(node.Expression);

        var origOpenLine = LineOf(node.ArgumentList.OpenParenToken);

        if (origOpenLine > origExprEnd)
        {
            if (node.Expression is InvocationExpressionSyntax && SpansMultipleLines(fmtArgs))
            {
                // Collapse: strip trailing whitespace so ( stays on same line
                fmtExpr = fmtExpr.WithTrailingTrivia(StripWhitespace(fmtExpr.GetTrailingTrivia()));
            }
            else
            {
                var openIndent = ctx.IndentLevel;
                var openLoc = node.ArgumentList.OpenParenToken.GetLocation();

                if (openLoc != Location.None)
                {
                    var openCol = openLoc.GetLineSpan().StartLinePosition.Character;
                    openIndent = Math.Max(ctx.IndentLevel, openCol / IndentSize);
                }

                fmtExpr = fmtExpr.WithTrailingTrivia(StripWhitespace(fmtExpr.GetTrailingTrivia()));

                fmtArgs =
                    fmtArgs.WithOpenParenToken(
                        fmtArgs.OpenParenToken.WithLeadingTrivia(s_lineFeed, Indent(openIndent)));
            }
        }

        // Wrap arguments when the call itself still cannot fit on one line.
        if (fmtExpr is MemberAccessExpressionSyntax or SimpleNameSyntax &&
            !SpansMultipleLines(fmtArgs) &&
            node.ArgumentList.Arguments.Count > 0)
        {
            var expressionText = fmtExpr.ToString().AsSpan().TrimEnd();
            var lineBreak = expressionText.LastIndexOf('\n');

            var expressionEndColumn =
                lineBreak < 0 ? ctx.EffectiveColumn + expressionText.Length : expressionText.Length - lineBreak - 1;

            var totalWidth =
                expressionEndColumn +
                fmtArgs.ToString().TrimEnd().Length +
                TrailingDelimitersWidth(node);

            if (totalWidth > MaximumLineLength)
                fmtArgs = FormatArgListMultiLine(node.ArgumentList, ctx);
        }

        return node.WithExpression(fmtExpr).WithArgumentList(fmtArgs);
    }

    /// <summary>Formats an object creation expression, including arguments and initializer.</summary>
    private static ObjectCreationExpressionSyntax FormatObjectCreationExpression(
        ObjectCreationExpressionSyntax node,
        FormatContext ctx)
    {
        var r = node;

        if (r.ArgumentList is not null)
        {
            var fmtArgs = FormatArgumentList(r.ArgumentList, ctx);

            if (r.ArgumentList.Arguments.Count > 0 && !SpansMultipleLines(fmtArgs))
            {
                var totalWidth =
                    ctx.EffectiveColumn +
                    "new ".Length +
                    r.Type.ToString().Trim().Length +
                    fmtArgs.ToString().TrimEnd().Length +
                    TrailingDelimitersWidth(node);

                if (totalWidth > MaximumLineLength)
                    fmtArgs = FormatArgListMultiLine(r.ArgumentList, ctx);
            }

            // Collapse newline before open paren — the paren should stay on the
            // same line as the type name in object creation expressions.
            // The newline may live in the type's trailing trivia rather than the
            // paren's leading trivia.
            r =
                r.WithType(
                    r.Type.WithTrailingTrivia(
                        StripWhitespace(r.Type.GetTrailingTrivia())));

            fmtArgs =
                fmtArgs.WithOpenParenToken(
                    fmtArgs.OpenParenToken.WithLeadingTrivia(
                        StripWhitespace(fmtArgs.OpenParenToken.LeadingTrivia)));

            r = r.WithArgumentList(fmtArgs);
        }

        if (node.Initializer is { } initializer)
        {
            var fmtInitializer = FormatInitializerExpression(initializer, ctx);

            if (SpansMultipleLines(fmtInitializer))
            {
                if (r.ArgumentList is not null)
                {
                    r =
                        r.WithArgumentList(
                            r.ArgumentList.WithCloseParenToken(
                                r.ArgumentList.CloseParenToken.WithTrailingTrivia()));
                }
                else
                {
                    r = r.WithType(r.Type.WithTrailingTrivia(StripWhitespace(r.Type.GetTrailingTrivia())));
                }
            }

            r = r.WithInitializer(fmtInitializer);
        }

        return r;
    }

    /// <summary>Formats an implicit object creation (<c>new()</c>) expression.</summary>
    private static ImplicitObjectCreationExpressionSyntax FormatImplicitObjectCreationExpression(
        ImplicitObjectCreationExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtArgs = FormatArgumentList(node.ArgumentList, ctx);

        fmtArgs =
            fmtArgs.WithOpenParenToken(
                fmtArgs.OpenParenToken.WithLeadingTrivia(
                    StripWhitespace(fmtArgs.OpenParenToken.LeadingTrivia)));

        var r =
            node
            .WithNewKeyword(
                node.NewKeyword.WithTrailingTrivia(
                    StripWhitespace(node.NewKeyword.TrailingTrivia)))
            .WithArgumentList(fmtArgs);

        if (node.Initializer is { } initializer)
        {
            var fmtInit = FormatInitializerExpression(initializer, ctx);
            r = r.WithInitializer(fmtInit);

            // When the initializer is multi-line and has expressions, strip the trailing
            // newline from the close paren so the initializer brace does not produce a
            // blank line.
            if (SpansMultipleLines(fmtInit) && fmtInit.Expressions.Count > 0)
            {
                r =
                    r.WithArgumentList(
                        r.ArgumentList.WithCloseParenToken(
                            r.ArgumentList.CloseParenToken.WithTrailingTrivia()));
            }
        }

        return r;
    }

    /// <summary>Formats an implicit array creation (<c>new[]</c>) expression, including its initializer.</summary>
    private static ImplicitArrayCreationExpressionSyntax FormatImplicitArrayCreationExpression(
        ImplicitArrayCreationExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtInit = FormatInitializerExpression(node.Initializer, ctx);

        var r = node.WithInitializer(fmtInit);

        // When the initializer is multi-line and has expressions, strip the trailing
        // newline from the close bracket so that the initializer's open brace (which
        // carries its own leading LineFeed) does not produce a blank line.
        // Empty initializers are returned unchanged by FormatInitializerExpression, so
        // their trivia must be preserved.
        if (SpansMultipleLines(fmtInit) && fmtInit.Expressions.Count > 0)
        {
            r =
                r.WithCloseBracketToken(
                    r.CloseBracketToken.WithTrailingTrivia(
                        StripWhitespace(r.CloseBracketToken.TrailingTrivia)));
        }

        return r;
    }

    /// <summary>Formats an array creation expression, including its initializer.</summary>
    private static ArrayCreationExpressionSyntax FormatArrayCreationExpression(
        ArrayCreationExpressionSyntax node,
        FormatContext ctx)
    {
        if (node.Initializer is null)
            return node;

        var fmtInit = FormatInitializerExpression(node.Initializer, ctx);
        var r = node.WithInitializer(fmtInit);

        // When the initializer is multi-line and has expressions, strip any trailing
        // newline from the type so that the initializer brace does not produce a blank line.
        if (SpansMultipleLines(fmtInit) && fmtInit.Expressions.Count > 0)
        {
            r = r.WithType(r.Type.WithTrailingTrivia(StripWhitespace(r.Type.GetTrailingTrivia())));
        }

        return r;
    }

    /// <summary>Formats an anonymous object creation expression with proper brace indentation.</summary>
    private static AnonymousObjectCreationExpressionSyntax FormatAnonymousObjectCreationExpression(
        AnonymousObjectCreationExpressionSyntax node, FormatContext ctx)
    {
        if (!SpansMultipleLines(node))
            return node;

        var memberIndent = ctx.IndentLevel + 1;
        var trailingComma = node.Initializers.Count > 0 && node.Initializers.SeparatorCount == node.Initializers.Count;
        var members = SeparatedItems(node.Initializers.Count, trailingComma);

        for (var i = 0; i < node.Initializers.Count; i++)
        {
            var m = FormatAnonymousObjectMemberDeclarator(node.Initializers[i], memberIndent);
            var origLeading = m.GetLeadingTrivia();
            var minBreaks = 1;

            if (i > 0)
            {
                var origBreaks =
                    CountLineBreaks(origLeading) +
                    CountLineBreaks(node.Initializers.GetSeparator(i - 1).TrailingTrivia);

                if (origBreaks >= 2)
                    minBreaks = 2;
            }

            m = m.WithLeadingTrivia(EnsureLeadingBreaks(origLeading, minBreaks, memberIndent));
            m = m.WithTrailingTrivia();
            SetSeparatedItem(members, node.Initializers, i, m);
        }

        if (trailingComma)
            members[^1] = SyntaxFactory.Token(SyntaxKind.CommaToken);

        var openBrace = FormatOpenBrace(node.OpenBraceToken, ctx).WithTrailingTrivia();

        var close =
            node.CloseBraceToken
            .WithLeadingTrivia(EnsureLeadingBreaks(node.CloseBraceToken.LeadingTrivia, 1, ctx.IndentLevel))
            .WithTrailingTrivia();

        return
            node.WithOpenBraceToken(openBrace).WithCloseBraceToken(close)
            .WithInitializers(SyntaxFactory.SeparatedList<AnonymousObjectMemberDeclaratorSyntax>(members));
    }

    private static AnonymousObjectMemberDeclaratorSyntax FormatAnonymousObjectMemberDeclarator(
        AnonymousObjectMemberDeclaratorSyntax node, int indent)
    {
        if (node.NameEquals is null)
            return node.WithExpression((ExpressionSyntax)FormatNode(node.Expression, indent));

        var fmtExpr = (ExpressionSyntax)FormatNode(node.Expression, indent);
        var originalHasBreak = LineOf(node.Expression) > LineOf(node.NameEquals.EqualsToken);

        if (originalHasBreak ||
            LineEndColumn(node) > MaximumLineLength ||
            (SpansMultipleLines(fmtExpr.ToFullString().Trim()) && node.Expression is not CastExpressionSyntax))
        {
            fmtExpr =
                fmtExpr.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Expression.GetLeadingTrivia(), 1, indent));

            // The expression starts on its own line at `indent`. Re-indent any
            // multiline raw string literals inside it so their content and closing
            // delimiter line up with the new indent.
            fmtExpr = ReindentRawStringLiterals(fmtExpr, indent);

            return
                node.WithNameEquals(
                    node.NameEquals.WithEqualsToken(
                        node.NameEquals.EqualsToken.WithLeadingTrivia().WithTrailingTrivia()))
                .WithExpression(fmtExpr);
        }

        return
            node.WithNameEquals(
                node.NameEquals.WithEqualsToken(
                    node.NameEquals.EqualsToken.WithLeadingTrivia().WithTrailingTrivia(s_space)))
            .WithExpression(fmtExpr.WithLeadingTrivia());
    }

    private static ExpressionSyntax NormalizeExpressionIndent(
        ExpressionSyntax expression,
        int expectedIndentLevel,
        bool uniformIndent = false)
    {
        var exprLoc = expression.GetLocation();

        // Location.None indicates a synthesized or malformed node with no stable
        // column information available for indentation repair.
        if (exprLoc == Location.None)
            return expression;

        var exprCol = exprLoc.GetLineSpan().StartLinePosition.Character;
        var expectedCol = expectedIndentLevel * IndentSize;

        if (exprCol <= expectedCol)
            return expression;

        // Normalize line endings before trimming indentation so the reparse step
        // behaves consistently across CRLF/LF/CR inputs.
        var expressionFullText =
            expression.ToFullString()
            .Replace("\r\n", "\n")
            .Replace("\r", "\n");

        var lines = expressionFullText.Split('\n');

        for (var li = 0; li < lines.Length; li++)
        {
            if (!uniformIndent && li > 0)
                continue;

            var stripped = 0;

            var lineExcess =
                uniformIndent
                ?
                Math.Max(0, lines[li].TakeWhile(c => c is ' ').Count() - expectedCol)
                :
                exprCol - expectedCol;

            while (stripped < lineExcess && stripped < lines[li].Length && lines[li][stripped] is ' ')
            {
                stripped++;
            }

            if (stripped > 0)
                lines[li] = lines[li][stripped..];
        }

        var reparsed = SyntaxFactory.ParseExpression(string.Join("\n", lines));

        // Return the original expression if normalization introduced parse errors.
        return reparsed.ContainsDiagnostics ? expression : reparsed;
    }

    /// <summary>Formats an assignment expression with line-break handling for the right side.</summary>
    private static AssignmentExpressionSyntax FormatAssignmentExpression(
        AssignmentExpressionSyntax node,
        FormatContext ctx)
    {
        var fmtLeft = (ExpressionSyntax)FormatNode(node.Left, ctx);
        // Strip trailing trivia from left expression to avoid double spaces before =
        fmtLeft = fmtLeft.WithTrailingTrivia();

        // Inside an initializer, VS keeps the value at the same indent as the key
        var isInsideInitializer = node.Parent is InitializerExpressionSyntax;

        var rhsIndent = isInsideInitializer ? ctx.IndentLevel : ctx.IndentLevel + 1;

        var fmtRight = (ExpressionSyntax)FormatNode(node.Right, rhsIndent);
        var rightText = fmtRight.ToFullString().Trim();

        // Check if right is multi-line or if the original had a line break
        var opLine = LineOf(node.OperatorToken);

        var rightLine = LineOf(node.Right);

        if (SpansMultipleLines(rightText) || rightLine > opLine || LineEndColumn(node) > MaximumLineLength)
        {
            fmtRight =
                fmtRight.WithLeadingTrivia(
                    EnsureLeadingBreaks(node.Right.GetLeadingTrivia(), 1, rhsIndent));

            // The right-hand side starts on its own line at rhsIndent. Re-indent any
            // multiline raw string literals inside it so their content and closing
            // delimiter line up with the new indent (token text is otherwise opaque
            // to leading-trivia changes).
            fmtRight = ReindentRawStringLiterals(fmtRight, rhsIndent);

            return
                node.WithLeft(fmtLeft)
                .WithOperatorToken(node.OperatorToken.WithLeadingTrivia(s_space).WithTrailingTrivia()).WithRight(
                    fmtRight);
        }

        return
            node.WithLeft(fmtLeft)
            .WithOperatorToken(node.OperatorToken.WithLeadingTrivia(s_space).WithTrailingTrivia(s_space))
            .WithRight(fmtRight.WithLeadingTrivia());
    }

    /// <summary>Formats a binary expression, breaking at the operator when lines are too long.</summary>
    private static BinaryExpressionSyntax FormatBinaryExpression(BinaryExpressionSyntax node, FormatContext ctx)
    {
        // Outer-first line breaking: if the line exceeds max and the expression is
        // still on one line, break at the operator first without formatting inner nodes.
        // Multi-pass convergence will handle inner formatting in the next pass.
        var originalIsMultiLine = SpansMultipleLines(node);

        if (!originalIsMultiLine)
        {
            var exceedsLine = LineEndColumn(node) > MaximumLineLength;

            // Refine using effective column: when an outer break (e.g., argument list
            // multiline) has already shortened the effective position, the effective
            // column reflects the actual formatted line position. Check if the expression
            // fits at its effective column (outer-first principle: let outer breaks
            // handle line length first).
            if (exceedsLine)
            {
                var firstLineText = FirstLine(node.ToString().AsSpan().Trim()).TrimEnd();

                var trailingWidth = TrailingDelimitersWidth(node);

                if (node.Parent is BinaryExpressionSyntax parent && parent.Left == node &&
                    LineOf(parent.OperatorToken) == EndLineOf(node))
                {
                    trailingWidth += 1 + parent.OperatorToken.Span.Length;
                }

                if (ctx.EffectiveColumn + firstLineText.Length + trailingWidth <= MaximumLineLength)
                    exceedsLine = false;
            }

            if (exceedsLine)
            {
                // Determine the indent for the right operand based on where the left
                // operand starts. This ensures the right side aligns with the visual
                // start of the expression rather than always using indent + 1.
                var breakIndent = ctx.IndentLevel + 1;

                var leftLoc = node.Left.GetLocation();

                if (leftLoc != Location.None)
                {
                    var leftCol = leftLoc.GetLineSpan().StartLinePosition.Character;
                    breakIndent = Math.Min(leftCol / IndentSize, ctx.IndentLevel + 1);
                }

                var l = node.Left.WithTrailingTrivia(StripWhitespace(node.Left.GetTrailingTrivia()));
                var opTrailingStripped = StripWhitespace(node.OperatorToken.TrailingTrivia);

                if (opTrailingStripped.Count > 0)
                {
                    // Operator has trailing comment (e.g., `?? /* comment */`):
                    // keep operator at end of left line, right on new line.
                    var op =
                        node.OperatorToken
                        .WithLeadingTrivia(s_space)
                        .WithTrailingTrivia(EnsureSpaceBeforeComments(opTrailingStripped));

                    var r =
                        node.Right.WithLeadingTrivia(
                            EnsureLeadingBreaks(node.Right.GetLeadingTrivia(), 1, breakIndent));

                    return node.WithLeft(l).WithRight(r).WithOperatorToken(op);
                }
                else
                {
                    // Operator at end of left line, right operand on new line.
                    var op =
                        node.OperatorToken
                        .WithLeadingTrivia(s_space)
                        .WithTrailingTrivia(StripWhitespace(node.OperatorToken.TrailingTrivia));

                    var r =
                        node.Right.WithLeadingTrivia(
                            EnsureLeadingBreaks(node.Right.GetLeadingTrivia(), 1, breakIndent));

                    return node.WithLeft(l).WithRight(r).WithOperatorToken(op);
                }
            }
        }

        var fl = (ExpressionSyntax)FormatNode(node.Left, ctx);

        // Determine the indent for the right operand of a multi-line binary expression.
        // Per the Binary Expression Chains spec, continuation lines must be at the
        // same indent level as the first operand in the chain.
        var rightIndent = ctx.IndentLevel;

        var mlLeftLoc = originalIsMultiLine ? node.Left.GetLocation() : Location.None;

        if (mlLeftLoc != Location.None)
        {
            var leftCol = mlLeftLoc.GetLineSpan().StartLinePosition.Character;
            rightIndent = Math.Min(leftCol / IndentSize, ctx.IndentLevel + 1);
        }

        var fr = (ExpressionSyntax)FormatNode(node.Right, rightIndent);

        ExpressionSyntax RightOnNewLine()
        {
            var operand = fr.WithLeadingTrivia(EnsureLeadingBreaks(node.Right.GetLeadingTrivia(), 1, rightIndent));

            return
                operand is
                LiteralExpressionSyntax { Token.RawKind: (int)SyntaxKind.MultiLineRawStringLiteralToken } or
                InterpolatedStringExpressionSyntax
                { StringStartToken.RawKind: (int)SyntaxKind.InterpolatedMultiLineRawStringStartToken }
                ?
                ReindentRawStringLiterals(operand, rightIndent)
                :
                operand;
        }

        // Normalize spacing around the operator: strip whitespace from adjacent trivia
        // and set exactly one space before and after the operator token.
        fl = fl.WithTrailingTrivia(StripWhitespace(fl.GetTrailingTrivia()));

        if (originalIsMultiLine)
        {
            // Preserve any comments from the operator's leading trivia (e.g. comments
            // between the left operand and the operator on separate lines).
            var opLeadingNonWhitespace = StripWhitespace(node.OperatorToken.LeadingTrivia);

            var opTrailingNonWhitespace = StripWhitespace(node.OperatorToken.TrailingTrivia);

            if (opTrailingNonWhitespace.Count > 0)
            {
                // Comments in trailing trivia (e.g., `&& // comment`): operator stays
                // at end of left line, right operand on new line.
                var opLeading =
                    opLeadingNonWhitespace.Count > 0
                    ?
                    EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, rightIndent)
                    :
                    new SyntaxTriviaList(s_space);

                var op =
                    node.OperatorToken.WithLeadingTrivia(opLeading)
                    .WithTrailingTrivia(EnsureSpaceBeforeComments(opTrailingNonWhitespace));

                return node.WithLeft(fl).WithRight(RightOnNewLine()).WithOperatorToken(op);
            }
            else if (opLeadingNonWhitespace.Count > 0)
            {
                // Comments in leading trivia (e.g., `// comment\n||`): comment on own
                // line, operator follows, right operand on same line as operator.
                var opLeading = EnsureLeadingBreaks(node.OperatorToken.LeadingTrivia, 1, rightIndent);

                var op =
                    node.OperatorToken.WithLeadingTrivia(opLeading)
                    .WithTrailingTrivia(new SyntaxTriviaList(s_space));

                fr = fr.WithLeadingTrivia(StripWhitespace(fr.GetLeadingTrivia()));
                return node.WithLeft(fl).WithRight(fr).WithOperatorToken(op);
            }
            else
            {
                // Check for comments in the right operand's leading trivia
                var rightLeadingNonWhitespace = StripWhitespace(node.Right.GetLeadingTrivia());

                if (rightLeadingNonWhitespace.Count > 0)
                {
                    // Comments before right operand (e.g., `??\n/* comment */\nright`):
                    // operator at end of left line, right with comments on new line.
                    var op =
                        node.OperatorToken
                        .WithLeadingTrivia(s_space)
                        .WithTrailingTrivia(StripWhitespace(node.OperatorToken.TrailingTrivia));

                    return node.WithLeft(fl).WithRight(RightOnNewLine()).WithOperatorToken(op);
                }
                // Check if operator is already at start of a continuation line
                // (on a different line from the end of the left operand).
                // If so, preserve that position.
                var opLoc = node.OperatorToken.GetLocation();

                var leftEndLine = EndLineOf(node.Left);

                var opLine =
                    opLoc != Location.None
                    ?
                    opLoc.GetLineSpan().StartLinePosition.Line
                    :
                    -1;

                if (opLine >= 0 && opLine > leftEndLine)
                {
                    // Operator was at start of continuation line — preserve that.
                    var origRightLine = LineOf(node.Right);

                    if (origRightLine > opLine)
                    {
                        // Right operand was on a different line from the operator — preserve that.
                        var op2 =
                            node.OperatorToken
                            .WithLeadingTrivia(s_lineFeed, Indent(rightIndent))
                            .WithTrailingTrivia();

                        return node.WithLeft(fl).WithRight(RightOnNewLine()).WithOperatorToken(op2);
                    }

                    var opCont =
                        node.OperatorToken
                        .WithLeadingTrivia(s_lineFeed, Indent(rightIndent))
                        .WithTrailingTrivia(new SyntaxTriviaList(s_space));

                    fr = fr.WithLeadingTrivia(StripWhitespace(fr.GetLeadingTrivia()));
                    return node.WithLeft(fl).WithRight(fr).WithOperatorToken(opCont);
                }

                if (opLine >= 0 && opLine == leftEndLine)
                {
                    // Operator is on the same line as the left end.
                    // Keep right on the same line only if it was originally there,
                    // the right operand is single-line, and the line fits.
                    var rightLine = LineOf(node.Right);

                    if (rightLine == opLine &&
                        !SpansMultipleLines(node.Right))
                    {
                        var src = node.SyntaxTree.GetText();

                        if (opLine < src.Lines.Count)
                        {
                            var opLineLen = src.Lines[opLine].ToString().TrimEnd().Length;

                            if (opLineLen <= MaximumLineLength)
                            {
                                var opTrailing2 = StripWhitespace(node.OperatorToken.TrailingTrivia);

                                var op2 =
                                    node.OperatorToken
                                    .WithLeadingTrivia(s_space)
                                    .WithTrailingTrivia(
                                        opTrailing2.Count > 0
                                        ?
                                        EnsureSpaceBeforeComments(opTrailing2)
                                        :
                                        new SyntaxTriviaList(s_space));

                                fr = fr.WithLeadingTrivia(StripWhitespace(fr.GetLeadingTrivia()));
                                return node.WithLeft(fl).WithRight(fr).WithOperatorToken(op2);
                            }
                        }
                    }
                }
                // Operator at end of left line, right operand on new line.
                var op3 =
                    node.OperatorToken
                    .WithLeadingTrivia(s_space)
                    .WithTrailingTrivia(StripWhitespace(node.OperatorToken.TrailingTrivia));

                return node.WithLeft(fl).WithRight(RightOnNewLine()).WithOperatorToken(op3);
            }
        }

        fr = fr.WithLeadingTrivia(StripWhitespace(fr.GetLeadingTrivia()));
        var opTrailing = StripWhitespace(node.OperatorToken.TrailingTrivia);

        var fop =
            node.OperatorToken.WithLeadingTrivia(s_space)
            .WithTrailingTrivia(
                opTrailing.Count > 0 ? EnsureSpaceBeforeComments(opTrailing) : new SyntaxTriviaList(s_space));

        return node.WithLeft(fl).WithRight(fr).WithOperatorToken(fop);
    }

    // ──────────────────────────────────────────────────────────
    // Anonymous functions
    // ──────────────────────────────────────────────────────────

    private static AnonymousMethodExpressionSyntax FormatAnonymousMethodExpression(
        AnonymousMethodExpressionSyntax node,
        FormatContext ctx)
    {
        var block = node.Block;

        if (!IsSingleLineBlock(block))
        {
            var formattedBlock = FormatBlock(block, ctx);
            var openBraceComments = StripWhitespace(block.OpenBraceToken.TrailingTrivia);

            if (openBraceComments.Count > 0)
            {
                formattedBlock =
                    formattedBlock.WithOpenBraceToken(
                        formattedBlock.OpenBraceToken.WithTrailingTrivia(
                            EnsureSpaceBeforeComments(openBraceComments).Add(s_lineFeed)));
            }

            var signatureEnd = node.ParameterList?.CloseParenToken ?? node.DelegateKeyword;

            if (LineOf(signatureEnd) == LineOf(block.OpenBraceToken))
            {
                node =
                    node.ReplaceToken(
                        signatureEnd,
                        signatureEnd.WithTrailingTrivia(
                            EnsureSpaceBeforeComments(StripWhitespace(signatureEnd.TrailingTrivia))));
            }

            node = node.WithBlock(formattedBlock.WithTrailingTrivia(block.GetTrailingTrivia()));
        }

        if (node.ParameterList is not null && node.DelegateKeyword.TrailingTrivia.All(IsWhitespace))
            node = node.WithDelegateKeyword(node.DelegateKeyword.WithTrailingTrivia(s_space));

        return node;
    }

    /// <summary>Formats a parenthesized lambda expression, including its body.</summary>
    private static ParenthesizedLambdaExpressionSyntax FormatParenthesizedLambdaExpression(
        ParenthesizedLambdaExpressionSyntax node,
        FormatContext ctx)
    {
        if (node.Block is not null)
        {
            var fmtBlock = FormatBlock(node.Block, ctx);
            return node.WithBlock(fmtBlock);
        }

        if (node.ExpressionBody is not null)
        {
            var fmtExpr = (ExpressionSyntax)FormatNode(node.ExpressionBody, ctx);

            if (LineOf(node.ArrowToken) != LineOf(node.ExpressionBody))
            {
                fmtExpr =
                    fmtExpr.WithLeadingTrivia(
                        EnsureLeadingBreaks(node.ExpressionBody.GetLeadingTrivia(), 1, ctx.IndentLevel));

                return node.WithArrowToken(node.ArrowToken.WithTrailingTrivia()).WithExpressionBody(fmtExpr);
            }

            return node.WithExpressionBody(fmtExpr);
        }

        return node;
    }

    /// <summary>Formats a simple lambda expression, including its body.</summary>
    private static SimpleLambdaExpressionSyntax FormatSimpleLambdaExpression(
        SimpleLambdaExpressionSyntax node,
        FormatContext ctx)
    {
        if (node.Block is not null)
        {
            var fmtBlock = FormatBlock(node.Block, ctx);
            return node.WithBlock(fmtBlock);
        }

        if (node.ExpressionBody is not null)
        {
            var fmtExpr = (ExpressionSyntax)FormatNode(node.ExpressionBody, ctx);

            if (LineOf(node.ArrowToken) != LineOf(node.ExpressionBody))
            {
                fmtExpr =
                    fmtExpr.WithLeadingTrivia(
                        EnsureLeadingBreaks(node.ExpressionBody.GetLeadingTrivia(), 1, ctx.IndentLevel));

                return node.WithArrowToken(node.ArrowToken.WithTrailingTrivia()).WithExpressionBody(fmtExpr);
            }

            // When the lambda line exceeds the maximum length, break after the arrow.
            var firstLine = FirstLine(node.ToFullString().AsSpan().Trim());

            if (ctx.IndentLevel * IndentSize + firstLine.TrimEnd().Length > MaximumLineLength)
            {
                fmtExpr =
                    fmtExpr.WithLeadingTrivia(
                        EnsureLeadingBreaks(node.ExpressionBody.GetLeadingTrivia(), 1, ctx.IndentLevel));

                return node.WithArrowToken(node.ArrowToken.WithTrailingTrivia()).WithExpressionBody(fmtExpr);
            }

            return node.WithExpressionBody(fmtExpr);
        }

        return node;
    }

    private static IsPatternExpressionSyntax FormatIsPatternExpression(
        IsPatternExpressionSyntax node,
        FormatContext ctx)
    {
        var expression =
            ((ExpressionSyntax)FormatNode(node.Expression, ctx))
            .WithTrailingTrivia(node.Expression.GetTrailingTrivia());

        var sameLine = LineOf(node.Pattern) == LineOf(node.IsKeyword);

        var breakPattern =
            sameLine && LineOf(node.Expression) == LineOf(node.IsKeyword) &&
            ctx.EffectiveColumn + node.Span.Length + TrailingDelimitersWidth(node) > MaximumLineLength;

        if (sameLine && !breakPattern)
            return node.WithExpression(expression);

        var leading = node.Pattern.GetLeadingTrivia();
        var hasBreak = HasLineBreak(node.IsKeyword.TrailingTrivia) || HasLineBreak(leading);

        var patternIndent =
            ctx.EffectiveColumn > ctx.IndentLevel * IndentSize
            ?
            ctx.IndentLevel + 1
            :
            ctx.IndentLevel;

        var pattern = (PatternSyntax)FormatNode(node.Pattern, patternIndent);

        return
            node.WithExpression(expression)
            .WithIsKeyword(
                breakPattern
                ?
                node.IsKeyword.WithTrailingTrivia(
                    node.IsKeyword.TrailingTrivia.Where(trivia => !trivia.IsKind(SyntaxKind.WhitespaceTrivia)))
                :
                node.IsKeyword)
            .WithPattern(
                pattern.WithLeadingTrivia(
                    hasBreak
                    ?
                    RebuildLeading(leading, patternIndent)
                    :
                    EnsureLeadingBreaks(leading, 1, patternIndent)));
    }

    // ──────────────────────────────────────────────────────────
    // Raw string literal re-indentation
    // ──────────────────────────────────────────────────────────

    /// <summary>
    /// Re-indents any multiline raw string literal tokens within the given syntax node
    /// so that their internal content lines and closing delimiter match the target
    /// <paramref name="indent"/> level. This is necessary because raw string content
    /// is encoded inside a single token and is not affected by leading-trivia changes.
    /// </summary>
    private static T ReindentRawStringLiterals<T>(T node, int indent) where T : SyntaxNode
    {
        var targetColumn = indent * IndentSize;

        var withReindentedLiteralTokens =
            node.ReplaceTokens(
                node
                .DescendantTokens(descendIntoChildren: ShouldDescendWhenReindentingRawStrings)
                .Where(t => t.IsKind(SyntaxKind.MultiLineRawStringLiteralToken)),
                (original, _) => ReindentRawStringToken(original, targetColumn));

        return
            withReindentedLiteralTokens.ReplaceNodes(
                withReindentedLiteralTokens
                .DescendantNodesAndSelf(descendIntoChildren: ShouldDescendWhenReindentingRawStrings)
                .OfType<InterpolatedStringExpressionSyntax>()
                .Where(
                    expression =>
                    expression.StringStartToken.IsKind(SyntaxKind.InterpolatedMultiLineRawStringStartToken)),
                (_, rewritten) => ReindentInterpolatedRawStringExpression(rewritten, targetColumn));
    }

    private static bool ShouldDescendWhenReindentingRawStrings(SyntaxNode node) =>
        node is
        not (
            ArgumentListSyntax or
            CollectionExpressionSyntax or
            InitializerExpressionSyntax or
            TupleExpressionSyntax);

    /// <summary>
    /// Re-indents a multiline interpolated raw string expression so its content and
    /// closing delimiter move with its opening delimiter.
    /// </summary>
    private static InterpolatedStringExpressionSyntax ReindentInterpolatedRawStringExpression(
        InterpolatedStringExpressionSyntax node,
        int targetColumn)
    {
        var text = node.ToString();
        var lines = text.Split('\n');

        if (lines.Length < 2)
            return node;

        var closingLine = lines[^1];
        var currentColumn = closingLine.Length - closingLine.TrimStart().Length;
        var delta = targetColumn - currentColumn;

        if (delta is 0)
            return node;

        var result = new System.Text.StringBuilder();
        result.Append(lines[0]);

        for (var i = 1; i < lines.Length; i++)
        {
            result.Append('\n');
            var line = lines[i];
            var hasCarriageReturn = line.EndsWith('\r');
            var lineContent = hasCarriageReturn ? line[..^1] : line;

            if (string.IsNullOrWhiteSpace(lineContent) && i < lines.Length - 1)
            {
                result.Append(lineContent);

                if (hasCarriageReturn)
                    result.Append('\r');

                continue;
            }

            if (delta > 0)
            {
                result.Append(new string(' ', delta));
                result.Append(lineContent);
            }
            else
            {
                var removeCount = Math.Min(-delta, lineContent.Length - lineContent.TrimStart().Length);
                result.Append(lineContent.AsSpan(removeCount));
            }

            if (hasCarriageReturn)
                result.Append('\r');
        }

        return
            SyntaxFactory.ParseExpression(result.ToString()) is InterpolatedStringExpressionSyntax parsed
            ?
            parsed.WithTriviaFrom(node)
            :
            node;
    }

    /// <summary>
    /// Rewrites a single <see cref="SyntaxKind.MultiLineRawStringLiteralToken"/> so that
    /// its closing delimiter sits at <paramref name="targetColumn"/> spaces of indentation,
    /// and all content lines are shifted by the same delta.
    /// </summary>
    private static SyntaxToken ReindentRawStringToken(SyntaxToken token, int targetColumn)
    {
        var text = token.Text;
        var lines = text.Split('\n');

        // The closing delimiter is on the last line.
        // Its current indentation determines the base column.
        if (lines.Length < 2)
            return token; // single-line raw string, nothing to do

        var closingLine = lines[^1];
        var currentColumn = closingLine.Length - closingLine.TrimStart().Length;

        var delta = targetColumn - currentColumn;

        if (delta is 0)
            return token; // already at the right indentation

        // Rebuild the token text: first line (opening quotes) stays unchanged,
        // all subsequent lines (content + closing delimiter) get shifted.
        var result = new System.Text.StringBuilder();
        result.Append(lines[0]);

        for (var i = 1; i < lines.Length; i++)
        {
            result.Append('\n');
            var line = lines[i];
            var hasCarriageReturn = line.EndsWith('\r');
            var trimmedLine = hasCarriageReturn ? line[..^1] : line;

            // Blank lines with no content beyond the closing delimiter's indent stay empty.
            // But the closing delimiter line (last line) always gets re-indented.
            if (string.IsNullOrWhiteSpace(trimmedLine) &&
                trimmedLine.Length <= currentColumn &&
                i < lines.Length - 1)
            {
                if (hasCarriageReturn)
                    result.Append('\r');

                continue;
            }

            if (delta > 0)
            {
                // Add spaces
                result.Append(new string(' ', delta));
                result.Append(trimmedLine);
            }
            else
            {
                // Remove spaces (but never remove more than available)
                var removeCount = Math.Min(-delta, trimmedLine.Length - trimmedLine.TrimStart().Length);
                result.Append(trimmedLine.AsSpan(removeCount));
            }

            if (hasCarriageReturn)
                result.Append('\r');
        }

        return
            SyntaxFactory.Token(
                token.LeadingTrivia,
                SyntaxKind.MultiLineRawStringLiteralToken,
                result.ToString(),
                token.ValueText,
                token.TrailingTrivia);
    }
}
