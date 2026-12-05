using System;

namespace Pine.Core.Elm.LanguageServer;

/// <summary>Normalizes file URI drive letters without unescaping filename delimiters.</summary>
public static class WorkspaceDocumentUri
{
    /// <summary>
    /// Makes VS Code's escaped drive colon equivalent to the filesystem URI spelling.
    /// Other path components retain their escaping and case.
    /// </summary>
    public static Uri Normalize(Uri uri)
    {
        if (!uri.IsFile || uri.Host.Length > 0)
            return uri;

        var absoluteUri = uri.AbsoluteUri;
        var normalized = NormalizeWindowsDrive(absoluteUri);

        return normalized == absoluteUri ? uri : new Uri(normalized);
    }

    internal static string NormalizeWindowsDrive(string uri)
    {
        const string FilePrefix = "file:///";

        if (!uri.StartsWith(FilePrefix, StringComparison.OrdinalIgnoreCase))
            return uri;

        var path = uri.AsSpan(FilePrefix.Length).TrimStart('/');

        if (path.Length < 2 || !char.IsAsciiLetter(path[0]))
            return uri;

        var colonLength =
            path[1] == ':'
            ?
            1
            :
            path[1..].StartsWith("%3A", StringComparison.OrdinalIgnoreCase) ? 3 : 0;

        var driveLength = 1 + colonLength;

        if (colonLength == 0 || (path.Length > driveLength && path[driveLength] != '/'))
            return uri;

        if (colonLength == 1 && char.IsAsciiLetterUpper(path[0]) &&
            path.Length == uri.Length - FilePrefix.Length && path.Length > driveLength &&
            uri.StartsWith(FilePrefix, StringComparison.Ordinal))
        {
            return uri;
        }

        var remainder = path.Length == driveLength ? "/" : path[driveLength..].ToString();
        return FilePrefix + char.ToUpperInvariant(path[0]) + ":" + remainder;
    }
}
