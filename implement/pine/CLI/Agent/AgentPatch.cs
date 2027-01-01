using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;

namespace Pine.CLI.Agent;

/// <summary>A unified text diff for one regular workspace file. No repository or staging area is required.</summary>
internal sealed partial record AgentPatch(string Path, bool Create, bool Delete, bool? Executable, List<AgentPatch.Hunk> Hunks)
{
    internal sealed record Hunk(int OldOffset, int NewOffset, string Before, string After);

    private static readonly UTF8Encoding s_utf8 = new(false, true);

    [GeneratedRegex(@"^@@ -([0-9]+)(?:,([0-9]+))? \+([0-9]+)(?:,([0-9]+))? @@(?: .*)?$")]
    private static partial Regex HunkHeader();

    internal static IReadOnlyList<AgentPatch> Parse(string diff)
    {
        if (diff.Contains('\0'))
            throw new InvalidDataException("Expected a unified text diff.");

        var lines = diff.Split('\n');
        var index = 0;
        var patches = new List<AgentPatch>();
        var paths = new HashSet<string>(StringComparer.Ordinal);

        while (index < lines.Length)
        {
            if (lines[index].Length == 0)
            {
                index++;
                continue;
            }

            bool? executable = null;

            if (lines[index].StartsWith("diff --git ", StringComparison.Ordinal))
            {
                index++;

                while (index < lines.Length && !lines[index].StartsWith("--- ", StringComparison.Ordinal))
                {
                    var metadata = lines[index++];

                    if (metadata.StartsWith("index ", StringComparison.Ordinal) ||
                        metadata is
                        "old mode 100644" or "old mode 100755" or "deleted file mode 100644" or "deleted file mode 100755")
                    {
                        continue;
                    }

                    executable =
                        metadata switch
                        {
                            "new file mode 100644" or "new mode 100644" => false,
                            "new file mode 100755" or "new mode 100755" => true,

                            _ =>
                            throw new InvalidDataException("Unsupported Git diff metadata: " + metadata)
                        };
                }
            }

            var oldPath = ReadPath("--- ", "a/");
            var newPath = ReadPath("+++ ", "b/");
            var path = oldPath ?? newPath ?? throw new InvalidDataException("Missing diff path.");

            if (oldPath != null && newPath != null && oldPath != newPath)
                throw new InvalidDataException("Use separate deletion and addition hunks to rename a file.");

            if (!paths.Add(path))
                throw new InvalidDataException("Duplicate diff path: " + path);

            var hunks = new List<Hunk>();

            while (index < lines.Length && lines[index].StartsWith("@@", StringComparison.Ordinal))
            {
                var header = HunkHeader().Match(lines[index++].TrimEnd('\r'));

                if (!header.Success)
                    throw new InvalidDataException("Invalid unified diff hunk header.");

                var (oldOffset, removed) = Range(header, 1);
                var (newOffset, added) = Range(header, 3);
                var before = new StringBuilder();
                var after = new StringBuilder();

                while (removed > 0 || added > 0)
                {
                    if (index == lines.Length || lines[index] is not [' ' or '-' or '+', ..])
                        throw new InvalidDataException("Truncated or invalid unified diff hunk.");

                    var line = lines[index++];

                    var terminated =
                        index == lines.Length || lines[index].TrimEnd('\r') != @"\ No newline at end of file";

                    if (!terminated)
                        index++;

                    if (line[0] != '+')
                    {
                        removed--;
                        before.Append(line.AsSpan(1));

                        if (terminated)
                            before.Append('\n');
                    }

                    if (line[0] != '-')
                    {
                        added--;
                        after.Append(line.AsSpan(1));

                        if (terminated)
                            after.Append('\n');
                    }

                    if (removed < 0 || added < 0)
                        throw new InvalidDataException("Unified diff hunk counts do not match its contents.");
                }

                hunks.Add(new(oldOffset, newOffset, before.ToString(), after.ToString()));
            }

            if (hunks.Count == 0)
                throw new InvalidDataException("Expected a unified diff hunk for " + path);

            patches.Add(new(path, oldPath is null, newPath is null, executable, hunks));
        }

        if (patches.Count == 0)
            throw new InvalidDataException("No files in patch.");

        return patches;

        string? ReadPath(string marker, string prefix)
        {
            if (index == lines.Length || !lines[index].StartsWith(marker, StringComparison.Ordinal))
                throw new InvalidDataException("Expected unified diff header " + marker);

            var path = lines[index++][marker.Length..].Split('\t', 2)[0].TrimEnd('\r');

            if (path == "/dev/null")
                return null;

            if (path.StartsWith(prefix, StringComparison.Ordinal))
                path = path[prefix.Length..];

            if (path.Split('/').Any(WorkspaceArchive.IsGitMetadata))
                throw new InvalidDataException("Patch cannot modify Git metadata.");

            return WorkspaceArchive.SafeRelativePath(path);
        }

        static (int Offset, int Count) Range(Match header, int group)
        {
            var position = Number(header.Groups[group]);
            var count = header.Groups[group + 1].Success ? Number(header.Groups[group + 1]) : 1;

            if (count != 0 && position == 0)
                throw new InvalidDataException("Invalid unified diff start line.");

            return (count == 0 ? position : position - 1, count);
        }

        static int Number(Group part) =>
            int.TryParse(part.ValueSpan, NumberStyles.None, CultureInfo.InvariantCulture, out var value)
            ?
            value
            :
            throw new InvalidDataException("Invalid unified diff line number.");
    }

    internal byte[]? Apply(byte[]? input, CancellationToken token)
    {
        if (Create != (input is null))
            throw new InvalidDataException((Create ? "File already exists: " : "No such file: ") + Path);

        var text = input is null ? "" : s_utf8.GetString(input);

        if (text.Contains('\0'))
            throw new InvalidDataException("Patch requires a text file: " + Path);

        var result = new StringBuilder();
        var cursor = 0;
        var oldLine = 0;
        var newLine = 0;

        foreach (var hunk in Hunks)
        {
            token.ThrowIfCancellationRequested();

            while (oldLine < hunk.OldOffset)
            {
                var end = text.IndexOf('\n', cursor);

                if (end < 0)
                    throw new InvalidDataException("Hunk is past the end of " + Path);

                result.Append(text, cursor, end + 1 - cursor);
                cursor = end + 1;
                oldLine++;
                newLine++;
            }

            if (oldLine != hunk.OldOffset || newLine != hunk.NewOffset ||
                (hunk.After.Length > 0 && !hunk.After.EndsWith('\n') && cursor + hunk.Before.Length != text.Length) ||
                !text.AsSpan(cursor).StartsWith(hunk.Before, StringComparison.Ordinal) ||
                (hunk.Before.Length > 0 && !hunk.Before.EndsWith('\n') && cursor + hunk.Before.Length != text.Length))
            {
                throw new InvalidDataException($"Hunk does not match {Path} at line {hunk.OldOffset + 1}.");
            }

            result.Append(hunk.After);
            cursor += hunk.Before.Length;
            oldLine += hunk.Before.AsSpan().Count('\n');
            newLine += hunk.After.AsSpan().Count('\n');
        }

        result.Append(text.AsSpan(cursor));

        if (Delete && result.Length != 0)
            throw new InvalidDataException("Deletion leaves unmatched content in " + Path);

        return Delete ? null : s_utf8.GetBytes(result.ToString());
    }
}
