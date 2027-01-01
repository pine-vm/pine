#r "netstandard"
#r "System"
#r "System.Collections.Immutable"
#r "System.Net"
#r "System.Net.Http"
#r "System.Net.Primitives"
#r "System.Private.Uri"
#r "System.Linq"
#r "System.Text.Json"

#r "Pine.Core"
#r "pine"

using Pine;
using Pine.Core.Addressing;
using Pine.Core.Elm.Syntax;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Elm019;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;
using System.Text.Json;


int loadCompositionLimitFileCount = 130;
int loadCompositionLimitAggregateFileSize = 3_500_000;
int loadCompositionLimitMaximumPathLength = 200;


public class RequestStructure
{
    public IReadOnlyList<ElmMakeRequestStructure> ElmMakeRequest { set; get; }

    public IReadOnlyList<string> FormatElmModuleTextRequest { set; get; }

    public IReadOnlyList<string> LoadCompositionRequest { set; get; }
}

public class ResponseStructure
{
    [System.Text.Json.Serialization.JsonIgnore(Condition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull)]
    public IReadOnlyList<ElmMakeResponseStructure> ElmMakeResponse { set; get; }

    [System.Text.Json.Serialization.JsonIgnore(Condition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull)]
    public IReadOnlyList<FormatElmModuleTextResponseStructure> FormatElmModuleTextResponse { set; get; }

    [System.Text.Json.Serialization.JsonIgnore(Condition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull)]
    public IReadOnlyList<LoadCompositionResponseStructure> LoadCompositionResponse { set; get; }

    [System.Text.Json.Serialization.JsonIgnore(Condition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull)]
    public IReadOnlyList<string> ErrorResponse { set; get; }
}

public class ElmMakeRequestStructure
{
    public IReadOnlyList<FileWithPath> files { set; get; }

    public IReadOnlyList<string> entryPointFilePathFromWorkingDirectory { set; get; }

    public IReadOnlyList<string> workingDirectoryPath { set; get; }

    public bool makeOptionDebug { set; get; }

    public bool makeOptionOptimize { set; get; }

    public ElmMakeOutputType outputType { set; get; }
}

public class ElmMakeOutputType
{
    public object ElmMakeOutputTypeHtml { set; get; }
    public object ElmMakeOutputTypeJs { set; get; }
}

public class FormatElmModuleTextResponseStructure
{
    public Maybe<string> formattedText { set; get; }

    public ProcessOutput processOutput { set; get; }
}

public class FileWithPath
{
    public IReadOnlyList<string> path { set; get; }

    public string contentBase64 { set; get; }
}

public class ElmMakeResponseStructure
{
    public ProcessOutput processOutput { set; get; }

    public Maybe<string> outputFileContentBase64 { set; get; }

    public ProcessOutput reportJsonProcessOutput { set; get; }
}

public struct ProcessOutput
{
    public string standardError { set; get; }

    public string standardOutput { set; get; }

    public int exitCode { set; get; }
}

public class LoadCompositionResponseStructure
{
    public string compositionId { set; get; }

    public IReadOnlyList<FileWithPath> filesAsFlatList { set; get; }

    public string urlInCommit { set; get; }
}


string GetSerialResponseFromSerialRequest(string serializedRequest)
{
    var request = JsonSerializer.Deserialize<RequestStructure>(serializedRequest);

    var response = GetResponseFromRequest(request);

    return JsonSerializer.Serialize(response);
}

ResponseStructure GetResponseFromRequest(RequestStructure request)
{
    var elmMakeRequest =
        request.ElmMakeRequest?.FirstOrDefault();

    if (elmMakeRequest != null)
    {
        return new ResponseStructure
        {
            ElmMakeResponse = ImmutableList.Create(ElmMake(elmMakeRequest))
        };
    }

    var formatElmModuleTextRequest =
        request.FormatElmModuleTextRequest?.FirstOrDefault();

    if (formatElmModuleTextRequest != null)
    {
        return new ResponseStructure
        {
            FormatElmModuleTextResponse = ImmutableList.Create(FormatElmModuleText(formatElmModuleTextRequest))
        };
    }

    var loadCompositionRequest =
        request.LoadCompositionRequest?.FirstOrDefault();

    if (loadCompositionRequest != null)
    {
        var sourcePath = loadCompositionRequest;

        if (!(Uri.TryCreate(sourcePath, UriKind.Absolute, out var uriResult)
            && (uriResult.Scheme == Uri.UriSchemeHttp || uriResult.Scheme == Uri.UriSchemeHttps)))
        {
            return new ResponseStructure
            {
                ErrorResponse = ImmutableList.Create("This string is not a supported URL: '" + sourcePath + "'")
            };
        }

        var loadFromGitResult = LoadFromGitHubOrGitLab.LoadFromUrl(sourcePath);

        return
            loadFromGitResult
            .Unpack(
                fromErr:
                err => new ResponseStructure
                {
                    ErrorResponse = ImmutableList.Create("Failed to load from path '" + sourcePath + "': " + err)
                },
                fromOk:
                loadFromGitOk =>
                {
                    if (loadFromGitOk?.tree == null)
                    {
                        return new ResponseStructure
                        {
                            ErrorResponse = ImmutableList.Create("Did not find a tree object at '" + sourcePath + "'")
                        };
                    }

                    var composition = FileTreeEncoding.Encode(loadFromGitOk.tree);

                    var compositionId =
                        Convert.ToHexStringLower(PineValueHashTree.ComputeHash(composition).Span);

                    var files =
                        loadFromGitOk.tree.EnumerateFilesTransitive()
                        .ToImmutableList();

                    var urlInCommit = loadFromGitOk.urlInCommit;

                    ResponseStructure responseErrorExceedingLimit(string limitName)
                    {
                        return new ResponseStructure
                        {
                            ErrorResponse = ["Composition " + compositionId + " from " + urlInCommit + " exceeds supported limits: " + limitName]
                        };
                    }

                    var fileCount = files.Count();

                    if (loadCompositionLimitFileCount < fileCount)
                    {
                        return responseErrorExceedingLimit("File count: " + fileCount);
                    }

                    var aggregateFileSize =
                        files.Sum(file => file.fileContent.Length);

                    var filesBySize =
                        files.OrderByDescending(file => file.fileContent.Length).ToImmutableList();

                    var largestFilesToDisplay =
                        filesBySize.Take(3).ToImmutableList();

                    if (loadCompositionLimitAggregateFileSize < aggregateFileSize)
                    {
                        var largestFilesDescriptions =
                            largestFilesToDisplay.Select(file => string.Join("/", file.path) + " (" + file.fileContent.Length + " bytes)");

                        return responseErrorExceedingLimit(
                            "Aggregate file size: " + aggregateFileSize +
                            " bytes. Following are the largest " + largestFilesToDisplay.Count +
                            " files:\n" + string.Join("\n", largestFilesDescriptions));
                    }

                    var maximumPathLength =
                        files.Max(file => file.path.Sum(pathElement => pathElement.Length));

                    if (loadCompositionLimitMaximumPathLength < maximumPathLength)
                    {
                        return responseErrorExceedingLimit("Maximum path length: " + maximumPathLength);
                    }

                    var filesAsFlatList =
                        files
                        .Select(file => new FileWithPath
                        {
                            path = file.path,
                            contentBase64 = Convert.ToBase64String(file.fileContent.ToArray()),
                        })
                        .ToImmutableList();

                    return new ResponseStructure
                    {
                        LoadCompositionResponse = ImmutableList.Create(
                            new LoadCompositionResponseStructure
                            {
                                compositionId = compositionId,
                                filesAsFlatList = filesAsFlatList,
                                urlInCommit = urlInCommit,
                            })
                    };
                });
    }

    return new ResponseStructure
    {
        ErrorResponse = ImmutableList.Create("This request does not encode any supported case.")
    };
}

// Keep the existing editor wire format. Both output channels describe the same compilation.
ProcessOutput Output(string error = "") =>
    new ProcessOutput { standardOutput = "", standardError = error, exitCode = error.Length == 0 ? 0 : 1 };

ElmMakeResponseStructure ElmMake(ElmMakeRequestStructure request)
{
    if (request.makeOptionDebug && request.makeOptionOptimize)
        return MakeFailure("Elm make cannot combine --debug and --optimize.");

    if (request.files == null || request.entryPointFilePathFromWorkingDirectory is not { Count: > 0 } ||
        request.files.Any(file => file?.path is not { Count: > 0 } || file.contentBase64 == null))
        return MakeFailure("Expected Elm project files and an entry point.");

    var javascript = request.outputType?.ElmMakeOutputTypeJs != null;
    var html = request.outputType?.ElmMakeOutputTypeHtml != null;
    if (javascript == html)
        return MakeFailure("Expected one Elm make output type.");

    var flavor =
        request.makeOptionDebug ? ElmMakeFlavor.Debug :
        request.makeOptionOptimize ? ElmMakeFlavor.Optimize :
        ElmMakeFlavor.Development;

    var outputType =
        javascript ? Pine.Elm019.ElmMakeOutputType.JavaScript : Pine.Elm019.ElmMakeOutputType.Html;

    FileTree files;
    try
    {
        files = FileTree.FromSetOfFilesWithStringPath(
            request.files.Select(file => (file.path, (ReadOnlyMemory<byte>)Convert.FromBase64String(file.contentBase64))));
    }
    catch (FormatException error)
    {
        return MakeFailure("Invalid base64 in Elm make input: " + error.Message);
    }

    var result = ElmMakeCompiler.CompileWithPackagesAsync(
        files,
        request.entryPointFilePathFromWorkingDirectory,
        outputType,
        flavor,
        workingDirectoryRelative: request.workingDirectoryPath ?? Array.Empty<string>())
        .GetAwaiter().GetResult();

    return result.Unpack(
        fromErr: error => CompilerFailure(error, files),
        fromOk: text => new ElmMakeResponseStructure
        {
            outputFileContentBase64 = Maybe<string>.just(Convert.ToBase64String(Encoding.UTF8.GetBytes(text))),
            processOutput = Output(),
            reportJsonProcessOutput = Output()
        });
}

// The editor decodes the classic Elm report schema, including one-based source regions.
ElmMakeResponseStructure MakeFailure(string message, object report = null) =>
    new ElmMakeResponseStructure
    {
        outputFileContentBase64 = Maybe<string>.nothing(),
        processOutput = Output(message),
        reportJsonProcessOutput = Output(JsonSerializer.Serialize(
            report ?? new { type = "error", path = (string)null, title = "Elm make", message = new[] { message } },
            new JsonSerializerOptions { PropertyNamingPolicy = JsonNamingPolicy.CamelCase }))
    };

ElmMakeResponseStructure CompilerFailure(ElmMakeError error, FileTree files)
{
    var problems = new List<(ElmMakeLocation location, string title, string message)>();

    switch (error)
    {
        case ElmMakeError.Diagnostics diagnostics:
            foreach (var problem in diagnostics.Problems)
            {
                var kind = problem.Kind;
                var message = kind.Code.ToString() +
                    (kind.Names.IsEmpty ? "" : ": " + string.Join(", ", kind.Names)) +
                    (kind.ExpectedArity is int expected ? $" (expected {expected}, got {kind.ActualArity})" : "") +
                    (kind.Details == null ? "" : "\n" + kind.Details);
                problems.Add((problem.Location, kind.Code.ToString(), message));
            }
            break;
        case ElmMakeError.Unsupported unsupported:
            var feature = unsupported.Problem;
            problems.Add((feature.Location, "Unsupported feature",
                "Unsupported feature: " + feature.Feature +
                (feature.Name == null ? "" : " " + feature.Name) +
                (feature.Arity == null ? "" : " (arity " + feature.Arity + ")")));
            break;
        case ElmMakeError.Internal failure:
            return MakeFailure(failure.Problem.Kind + ": " + failure.Problem.Context);
        default:
            throw new NotImplementedException(nameof(CompilerFailure) + " does not handle " + error.GetType().Name);
    }

    var messages = new List<string>();
    var entries = new List<(string path, ElmMakeFile file, object problem)>();

    foreach (var (location, title, message) in problems)
    {
        var file = location switch
        {
            ElmMakeLocation.Source source => source.FileId,
            ElmMakeLocation.File wholeFile => wholeFile.FileId,
            ElmMakeLocation.Project => null,
            _ => throw new NotImplementedException(nameof(CompilerFailure) + " does not handle " + location.GetType().Name)
        };

        if (file == null)
        {
            messages.Add(message);
            continue;
        }

        var path = file switch
        {
            ElmMakeFile.Application app => string.Join("/", app.Path),
            ElmMakeFile.Package package => "package:" + package.Identity + "/" + string.Join("/", package.Path),
            _ => throw new NotImplementedException(nameof(CompilerFailure) + " does not handle " + file.GetType().Name)
        };

        if (location is not ElmMakeLocation.Source located)
        {
            messages.Add(path + ": " + message);
            continue;
        }

        var start = located.Region.Start;
        messages.Add($"{path}:{start.Line}:{start.Column}: {message}");
        var problem = new { title, region = located.Region, message = new[] { message } };
        entries.Add((path, file, problem));
    }

    string ModuleName(ElmMakeFile file, string path)
    {
        if (file is ElmMakeFile.Application application &&
            files.GetNodeAtPath(application.Path) is FileTree.FileNode module)
        {
            var moduleName = ElmModule.ParseModuleName(Encoding.UTF8.GetString(module.Bytes.Span)).IsOkOrNull();
            if (moduleName != null)
                return string.Join(".", moduleName);
        }

        return path;
    }

    var text = string.Join("\n", messages);
    if (entries.Count != problems.Count)
        return MakeFailure(text);

    var errors = entries.GroupBy(entry => entry.path).Select(group => new
    {
        path = group.Key,
        name = ModuleName(group.First().file, group.Key),
        problems = group.Select(entry => entry.problem)
    });

    return MakeFailure(text, new { type = "compile-errors", errors });
}

FormatElmModuleTextResponseStructure FormatElmModuleText(string text)
{
    var result = ElmFormat.FormatModuleTextReportingSyntaxErrors(text);

    FormatElmModuleTextResponseStructure Failure(string message) =>
        new FormatElmModuleTextResponseStructure
        {
            formattedText = Maybe<string>.nothing(),
            processOutput = Output(message)
        };

    string Describe(Pine.Core.Elm.Syntax.Concrete.ParseError error) =>
        ElmSyntaxErrorRenderer.RenderPlainText(text, error, includeSource: true);

    return result.Unpack(
        fromErr: error => Failure(Describe(error)),
        fromOk: formatted => formatted.ParseErrors.Count > 0
            ? Failure(string.Join("\n", formatted.ParseErrors.Select(Describe)))
            : new FormatElmModuleTextResponseStructure
            {
                formattedText = Maybe<string>.just(formatted.FormattedText),
                processOutput = Output()
            });
}

string InterfaceToHost_Request(string request)
{
    return GetSerialResponseFromSerialRequest(request);
}
