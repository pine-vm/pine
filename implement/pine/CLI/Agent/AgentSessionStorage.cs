using Pine.Core.IO;
using System;
using System.IO;

namespace Pine.CLI.Agent;

internal static class AgentSessionStorage
{
    public static (string Journals, PineObjectStore Objects) Open(string stateDirectory, string? legacyCacheDirectory)
    {
        var sessions = Path.Combine(stateDirectory, "sessions");
        var root = Path.Combine(sessions, "v1");

        if (!Directory.Exists(root))
        {
            Directory.CreateDirectory(sessions);
            var staging = Path.Combine(sessions, ".migrate-" + Guid.NewGuid().ToString("N"));

            if (OperatingSystem.IsWindows())
                Directory.CreateDirectory(staging);

            else
            {
                Directory.CreateDirectory(
                    staging,
                    UnixFileMode.UserRead | UnixFileMode.UserWrite | UnixFileMode.UserExecute);
            }

            try
            {
                var journals = Directory.CreateDirectory(Path.Combine(staging, "journals")).FullName;
                var objects = Directory.CreateDirectory(Path.Combine(staging, "objects")).FullName;

                if (legacyCacheDirectory is not null)
                {
                    CopyFiles(
                        Path.Combine(legacyCacheDirectory, "agent", "sessions", "v1"),
                        journals,
                        "*.jsonl",
                        recursive: false);

                    CopyFiles(Path.Combine(legacyCacheDirectory, "objects", "v1"), objects, "*", recursive: true);
                }

                // Publish journals and their referenced objects together, leaving the old cache untouched.
                try
                {
                    Directory.Move(staging, root);
                }
                catch (IOException) when (Directory.Exists(root))
                {
                    // Another controller already published the new store.
                }
            }
            finally
            {
                if (Directory.Exists(staging))
                    Directory.Delete(staging, recursive: true);
            }
        }

        return (Path.Combine(root, "journals"), new PineObjectStore(Path.Combine(root, "objects")));
    }

    private static void CopyFiles(string source, string destination, string pattern, bool recursive)
    {
        try
        {
            _ = File.GetAttributes(source);
        }
        catch (Exception exception) when (exception is FileNotFoundException or DirectoryNotFoundException)
        {
            return;
        }

        var options =
            new EnumerationOptions
            {
                AttributesToSkip = FileAttributes.ReparsePoint,
                IgnoreInaccessible = false,
                RecurseSubdirectories = recursive
            };

        foreach (var file in Directory.EnumerateFiles(source, pattern, options))
        {
            if (Path.GetExtension(file) is ".incoming" or ".tmp")
                continue;

            var output = Path.Combine(destination, Path.GetRelativePath(source, file));
            Directory.CreateDirectory(Path.GetDirectoryName(output)!);
            File.Copy(file, output);
        }
    }
}
