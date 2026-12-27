using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Testing;
using Pine.Core.Encodings;
using Pine.Core.IO;
using Pine.Core.Json;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Generic;
using System.CommandLine;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Text.Json.Serialization;
using System.Threading;

namespace Pine.CLI;

public static class ValueCommand
{
    private sealed record FileTreeInput(string Path, int FileCount, long TotalBytes)
    {
        public string Encoding => nameof(FileTreeEncoding);
    }

    private sealed record EvaluationWork(string ExpressionHash, EvalWorkCountersByOrigin Work);

    public static Command Create() =>
        new("value", "Inspect and apply binary Pine values without compiling Elm source.")
        {
            CreateInspect(),
            CreateApply()
        };

    private static Command CreateInspect()
    {
        var command =
            new Command(
                "inspect",
                "Inspect a binary Pine value file or a directory mapped with FileTreeEncoding, without evaluation.");

        var value = PineCliCommand.RequiredArgument("path");

        var expression =
            new Option<string?>("--expression")
            {
                Description =
                "Include the Pine expression as JSON: 'entry' for the encoded wrapper or raw expression, 'body' for the unwrapped function body."
            };

        expression.AcceptOnlyFromAmong("entry", "body");
        var compact = CompactOption();
        command.Add(value);
        command.Add(expression);
        command.Add(compact);

        command.SetAction(
            result => Inspect(
                result.GetRequiredValue(value),
                result.InvocationConfiguration.Output,
                result.InvocationConfiguration.Error,
                result.GetValue(expression),
                result.GetValue(compact)));

        return command;
    }

    private static Command CreateApply()
    {
        var command = new Command("apply", "Apply binary Pine arguments and write the resulting raw binary value.");
        var value = PineCliCommand.RequiredArgument("file");

        var arguments =
            new Option<string[]>("--argument-value")
            {
                Description =
                "Binary Pine argument file or directory mapped with FileTreeEncoding. Repeat in parameter order; partial application is supported.",
                AllowMultipleArgumentsPerToken = false,
                Arity = ArgumentArity.OneOrMore
            };

        var output = OutputOption();
        var timeout = TimeoutOption();

        var reportWork =
            new Option<string?>("--report-work")
            {
                Description =
                "Write JSON with total and per-evaluation PineVM work counters to this file (use '-' for stdout)."
            };

        var compact = CompactOption();

        var noInvocationCache =
            new Option<bool>("--no-invocation-cache")
            {
                Description = "Disable reuse of invocation results within this application."
            };

        command.Add(value);
        command.Add(arguments);
        command.Add(output);
        command.Add(timeout);
        command.Add(reportWork);
        command.Add(compact);
        command.Add(noInvocationCache);

        command.Validators.Add(
            result =>
            {
                if (result.GetValue(compact) && result.GetValue(reportWork) is null)
                    result.AddError("--compact requires --report-work.");
            });

        arguments.Validators.Add(
            result =>
            {
                if (result.Tokens.Count != result.IdentifierTokenCount)
                    result.AddError("--argument-value requires exactly one path per occurrence.");
            });

        command.SetAction(
            result => Apply(
                result.GetRequiredValue(value),
                result.GetValue(arguments) ?? [],
                result.GetRequiredValue(output),
                result.InvocationConfiguration.Error,
                result.GetValue(timeout) is { } seconds ? TimeSpan.FromSeconds(seconds) : null,
                workReportPath: result.GetValue(reportWork),
                reportOutput: result.InvocationConfiguration.Output,
                compact: result.GetValue(compact),
                noInvocationCache: result.GetValue(noInvocationCache)));

        return command;
    }

    private static Option<bool> CompactOption() =>
        new("--compact") { Description = "Write the JSON as a single line." };

    internal static Option<string> OutputOption() =>
        new("--output")
        {
            Description = "Destination for one raw binary Pine value; atomically replace an existing file.",
            Required = true
        };

    internal static Option<double?> TimeoutOption()
    {
        var option =
            new Option<double?>("--timeout")
            {
                Description = "Cooperative whole-command timeout; default unit is seconds."
            };

        NumericOptionParsing.SetTimeParser(
            option,
            TimeUnit.Seconds,
            seconds => seconds is { } value &&
                (!double.IsFinite(value) || value <= 0 || value * 1000 > uint.MaxValue - 1)
            ?
            "--timeout must be finite, positive, and fit the timer range."
            :
            null);

        return option;
    }

    internal static PineValue Read(string path)
    {
        using var decoder = new PineTreeBinaryEncoding.TreeDecoder<PineValue>(File.ReadAllBytes(path));
        var value = decoder.Read<PineValue, PineTreeBinaryEncoding.PineDecoding<PineValue>>(default);

        if (decoder.Remaining != 0)
            throw new InvalidDataException("Trailing bytes after the binary Pine value in '" + path + "'.");

        return value;
    }

    private static (PineValue Value, FileTreeInput? FileTree) ReadInput(
        string path, TextWriter diagnostics, CancellationToken token = default)
    {
        token.ThrowIfCancellationRequested();

        if (!Directory.Exists(path))
            return (Read(path), null);

        var tree =
            LoadFromLocalFilesystem.LoadSortedTreeFromPath(path)
            ?? throw new IOException("Cannot load directory '" + path + "'.");

        var fileCount = 0;
        var totalBytes = 0L;

        foreach (var file in tree.EnumerateFilesTransitive())
        {
            fileCount++;
            totalBytes += file.fileContent.Length;
        }

        token.ThrowIfCancellationRequested();
        var value = FileTreeEncoding.Encode(tree);
        token.ThrowIfCancellationRequested();

        diagnostics.WriteLine(
            $"Mapped directory '{path}' with FileTreeEncoding: {fileCount} files, {totalBytes} bytes.");

        return (value, new(path, fileCount, totalBytes));
    }

    internal static void Write(string path, PineValue value, CancellationToken token)
    {
        using var buffer = new MemoryStream();
        PineTreeBinaryEncoding.Encode(buffer, value);
        WriteFile(path, buffer.ToArray(), token);
    }

    private static void WriteFile(string path, ReadOnlyMemory<byte> bytes, CancellationToken token)
    {
        token.ThrowIfCancellationRequested();
        Directory.CreateDirectory(Path.GetDirectoryName(Path.GetFullPath(path))!);
        AtomicFile.WriteAllBytes(path, bytes, token);
    }

    internal static int Inspect(
        string path,
        TextWriter output,
        TextWriter error,
        string? expression = null,
        bool compact = false)
    {
        try
        {
            var (value, fileTree) = ReadInput(path, error);

            var information =
                PineValueApplication.InspectExpressions(value)
                .Extract(message => throw new InvalidDataException(message));

            var selected =
                expression switch
                {
                    null => null,

                    "entry" =>
                    information.Entry ?? throw new InvalidDataException("This value has no entry expression."),

                    "body" =>
                    information.Body ?? throw new InvalidDataException("This value has no compiled function body."),

                    _ =>
                    throw new ArgumentException("Expected 'entry' or 'body' for --expression.")
                };

            output.WriteLine(
                JsonSerializer.Serialize(
                    new
                    {
                        arity = information.Metadata.Arity,
                        isExpression = information.Metadata.IsExpression,
                        hash = ValueHash(value),
                        fileTree,
                        expressionKind = expression,
                        expression = selected
                    },
                    JsonOptions(compact)));

            return 0;
        }
        catch (Exception exception) when (IsInputError(exception))
        {
            error.WriteLine("Error: " + exception.Message);
            return 1;
        }
    }

    internal static int Apply(
        string path,
        IReadOnlyList<string> argumentFiles,
        string output,
        TextWriter error,
        TimeSpan? timeout = null,
        CancellationToken cancellationToken = default,
        string? workReportPath = null,
        TextWriter? reportOutput = null,
        bool compact = false,
        bool noInvocationCache = false)
    {
        using var tracker =
            new ElmTestInstrumentation(
                new()
                {
                    Timeout = timeout,
                    DisablePrecompiledLeaves = true,
                    DisableInvocationCache = noInvocationCache
                },
                recordDiagnostics: false);

        using var cancellation = cancellationToken.Register(tracker.Cancel);
        using var consoleCancellation = Elm.TestBudgetOptions.RegisterCancellation(tracker);
        var token = tracker.CancellationToken;
        var binaryPublished = false;

        try
        {
            token.ThrowIfCancellationRequested();

            string? reportFile = null;

            if (workReportPath is not (null or "-"))
            {
                reportFile = Path.GetFullPath(workReportPath);

                var comparison =
                    OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal;

                if (string.Equals(reportFile, Path.GetFullPath(output), comparison) ||
                    string.Equals(reportFile, Path.GetFullPath(path), comparison) ||
                    argumentFiles.Any(argument => string.Equals(reportFile, Path.GetFullPath(argument), comparison)))
                {
                    throw new ArgumentException(
                        "--report-work must not overwrite the binary output, function, or arguments.");
                }

                if (Directory.Exists(reportFile))
                    throw new ArgumentException("--report-work requires a file path, not a directory.");
            }

            var value = Read(path);
            var arguments = argumentFiles.Select(argument => ReadInput(argument, error, token).Value).ToArray();
            var caches = new PineVMSharedCaches();
            var cache = new InvocationCacheAccessFromDictionary(new InvocationCache());
            List<EvaluationWork>? evaluations = workReportPath is null ? null : [];

            var vm =
                evaluations is null
                ?
                tracker.CreateVm(cache, caches)
                :
                tracker.CreateVmReportingEvaluations(
                    cache,
                    caches,
                    report => evaluations.Add(new(ValueHash(report.ExpressionValue), report.CountersByOrigin)));

            using var execution = tracker.EnterScope("execution", path);

            var result =
                PineValueApplication.Apply(vm, value, arguments, token, caches.ParsedExpressions)
                .Extract(message => throw new InvalidOperationException(message));

            string? reportJson = null;

            if (evaluations is not null)
            {
                reportJson =
                    JsonSerializer.Serialize(
                        new
                        {
                            schemaVersion = 1,
                            invocationCacheEnabled = !noInvocationCache,
                            argumentCount = arguments.Length,
                            work =
                            evaluations.Aggregate(
                                default(EvalWorkCountersByOrigin),
                                (total, evaluation) => EvalWorkCountersByOrigin.Add(total, evaluation.Work)),
                            evaluations
                        },
                        JsonOptions(compact));

                if (reportFile is not null)
                    Directory.CreateDirectory(Path.GetDirectoryName(reportFile)!);
            }

            Write(output, result, token);
            binaryPublished = true;

            if (reportJson is not null)
            {
                if (reportFile is null)
                    (reportOutput ?? Console.Out).WriteLine(reportJson);

                else
                    AtomicFile.WriteAllBytes(reportFile, Encoding.UTF8.GetBytes(reportJson + "\n"));
            }

            return 0;
        }
        catch (Exception) when (!binaryPublished && token.IsCancellationRequested)
        {
            error.WriteLine(
                tracker.CancelledByUser ? "Application cancelled." : "Application timed out (cooperative timeout).");

            return tracker.CancelledByUser ? 130 : 124;
        }
        catch (Exception exception) when (IsInputError(exception))
        {
            error.WriteLine("Error: " + exception.Message);
            return 1;
        }
    }

    private static string ValueHash(PineValue value) =>
        Convert.ToHexStringLower(PineValueHashTree.ComputeHash(value).Span);

    private static JsonSerializerOptions JsonOptions(bool compact)
    {
        var options = EncodePineExpressionAsJson.BuildJsonSerializerOptions();
        options.WriteIndented = !compact;
        options.PropertyNamingPolicy = JsonNamingPolicy.CamelCase;
        options.DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull;
        return options;
    }

    internal static bool IsInputError(Exception exception) =>
        exception is
        IOException or InvalidDataException or UnauthorizedAccessException or ArgumentException or
        InvalidOperationException or PineTreeBinaryEncoding.DecodeException or JsonException;
}
