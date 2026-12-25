using Pine.Core;
using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.Json;
using Pine.Core.PineLanguage;
using Pine.Elm;
using Pine.Elm019;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;

using CompilationIterationResult =
    Pine.Core.Functional.Result<
        System.Collections.Generic.IReadOnlyList<ElmTime.CompilerSerialInterface.LocatedCompilationError>,
        ElmTime.ElmAppCompilation.CompilationIterationSuccess>;

using CompilationResult =
    Pine.Core.Functional.Result<
        System.Collections.Generic.IReadOnlyList<ElmTime.ElmAppCompilation.LocatedCompilationError>,
        ElmTime.ElmAppCompilation.CompilationSuccess>;

namespace ElmTime
{
    public record ElmAppInterfaceConfig(
        IReadOnlyList<string> CompilationRootFilePath,
        bool SkipUnreferencedElmMake = false)
    {
        public static ElmAppInterfaceConfig Default =>
            new(
                CompilationRootFilePath: ["src", "Backend", "Main.elm"]);
    }

    public struct ElmAppInterfaceConvention
    {
        public static ImmutableList<string> CompilationInterfaceModuleNamePrefixes => ["CompilationInterface"];
    }

    public class ElmAppCompilation
    {
        private static readonly System.Diagnostics.Stopwatch cacheItemTimeSource =
            System.Diagnostics.Stopwatch.StartNew();

        private static readonly ConcurrentDictionary<string, (CompilationResult compilationResult, TimeSpan lastUseTime)>
            ElmAppCompilationCache =
            new();

        private static void ElmAppCompilationCacheRemoveOlderItems(long retainedSizeLimit) =>
            Cache.RemoveItemsToLimitRetainedSize(
                ElmAppCompilationCache,
                item => 1000 + EstimateCacheItemSizeInMemory(item.Value.compilationResult),
                item => item.Value.lastUseTime,
                retainedSizeLimit);

        public static CompilationResult AsCompletelyLoweredElmApp(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> sourceFiles,
            IReadOnlyList<string> workingDirectoryRelative,
            ElmAppInterfaceConfig interfaceConfig)
        {
            var elmCompilerCache = new ElmCompilerCache2024();

            return
                AsCompletelyLoweredElmApp(
                    sourceFiles,
                    workingDirectoryRelative,
                    interfaceConfig,
                    elmCompilerCache);
        }

        public static CompilationResult AsCompletelyLoweredElmApp(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> sourceFiles,
            IReadOnlyList<string> workingDirectoryRelative,
            ElmAppInterfaceConfig interfaceConfig,
            ElmCompilerCache2024 elmCompilerCache,
            ElmMakeCompilationCache? elmMakeCompilationCache = null)
        {
            elmMakeCompilationCache ??= new ElmMakeCompilationCache();
            var clock = System.Diagnostics.Stopwatch.StartNew();

            var sourceFilesHash =
                Convert.ToHexStringLower(
                    PineValueHashTree.ComputeHashSorted(
                        FileTree.FromSetOfFilesWithStringPath(sourceFiles)).Span);

            var compilationHash =
                System.Security.Cryptography.SHA256.HashData(
                    Encoding.UTF8.GetBytes(
                        System.Text.Json.JsonSerializer.Serialize(
                            new
                            {
                                sourceFilesHash,
                                interfaceConfig,
                            })));

            var compilationHashBase16 =
                Convert.ToHexStringLower(compilationHash);

            CompilationResult CompileNew() =>
                AsCompletelyLoweredElmApp(
                    sourceFiles,
                    workingDirectoryRelative: workingDirectoryRelative,
                    compilationRootFilePath: interfaceConfig.CompilationRootFilePath,
                    interfaceToHostRootModuleName: [.. InterfaceToHostRootModuleName.Split('.')],
                    skipUnreferencedElmMake: interfaceConfig.SkipUnreferencedElmMake,
                    elmCompilerCache,
                    elmMakeCompilationCache);

            (CompilationResult compilationResult, TimeSpan lastUseTime) BuildNextCacheEntry(
                CompilationResult? previousEntryCompilationResult)
            {
                if (previousEntryCompilationResult is CompilationResult.Ok ok)
                    return (previousEntryCompilationResult, cacheItemTimeSource.Elapsed);

                return (CompileNew(), cacheItemTimeSource.Elapsed);
            }

            var (compilationResult, _) =
                ElmAppCompilationCache.AddOrUpdate(
                    compilationHashBase16,
                    _ => BuildNextCacheEntry(null),
                    (_, previousEntry) => BuildNextCacheEntry(previousEntry.compilationResult));

            ElmAppCompilationCacheRemoveOlderItems(50_000_000);

            return compilationResult;
        }

        public record CompilationSuccess(
            CompilationIterationSuccess Result,
            IImmutableList<CompilationIterationReport> IterationsReports);

        public record CompilationIterationSuccess(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> CompiledFiles,
            Result<string, CompilerSerialInterface.ElmMakeEntryPointKind> RootModuleEntryPointKind);

        public record StackFrame(
            IImmutableList<(CompilerSerialInterface.DependencyKey key, ReadOnlyMemory<byte> value)> DiscoveredDependencies,
            CompilationIterationReport IterationReport);

        private static CompilationResult AsCompletelyLoweredElmApp(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> sourceFiles,
            IReadOnlyList<string> workingDirectoryRelative,
            IReadOnlyList<string> compilationRootFilePath,
            IReadOnlyList<string> interfaceToHostRootModuleName,
            bool skipUnreferencedElmMake,
            ElmCompilerCache2024 elmCompilerCache,
            ElmMakeCompilationCache elmMakeCompilationCache) =>
            AsCompletelyLoweredElmApp(
                sourceFiles,
                workingDirectoryRelative: workingDirectoryRelative,
                compilationRootFilePath: compilationRootFilePath,
                interfaceToHostRootModuleName,
                skipUnreferencedElmMake,
                ImmutableStack<StackFrame>.Empty,
                elmCompilerCache,
                elmMakeCompilationCache);

        private static CompilationResult AsCompletelyLoweredElmApp(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> sourceFiles,
            IReadOnlyList<string> workingDirectoryRelative,
            IReadOnlyList<string> compilationRootFilePath,
            IReadOnlyList<string> interfaceToHostRootModuleName,
            bool skipUnreferencedElmMake,
            IImmutableStack<StackFrame> stack,
            ElmCompilerCache2024 elmCompilerCache,
            ElmMakeCompilationCache elmMakeCompilationCache)
        {
            if (10 < stack.Count())
                throw new Exception("Iteration stack depth > 10");

            var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

            var dependencies =
                stack.SelectMany(frame => frame.DiscoveredDependencies)
                .ToImmutableList();

            var compilerElmProgramCodeFiles =
                CachedCompilerElmProgramCodeFilesForElmBackend.Value
                .Extract(
                    error => throw new Exception(nameof(CachedCompilerElmProgramCodeFilesForElmBackend) + ": " + error));

            var (compilationResult, compilationReport) =
                CachedElmAppCompilationIteration(
                    sourceFiles: sourceFiles,
                    compilationRootFilePath: compilationRootFilePath,
                    interfaceToHostRootModuleName: interfaceToHostRootModuleName,
                    skipUnreferencedElmMake: skipUnreferencedElmMake,
                    dependencies: dependencies,
                    elmCompilerCache)
                .Extract(error => throw new Exception(error));

            var currentIterationReport =
                new CompilationIterationReport(
                    Compilation: compilationReport,
                    DependenciesReports: null,
                    TotalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds);

            return
                compilationResult
                .Unpack(
                    fromOk:
                    compilationSuccess =>
                    {
                        return
                            CompilationResult.ok(
                                new CompilationSuccess(
                                    Result: compilationSuccess,
                                    stack.Select(frame => frame.IterationReport).ToImmutableList().Add(
                                        currentIterationReport)));
                    },
                    fromErr:
                    compilationErrors =>
                    {
                        var compilationErrorsMissingElmMakeDependencies =
                            compilationErrors
                            .SelectMany(
                                error =>
                                {
                                    var dependencyKey = error.Error?.MissingDependencyError?.FirstOrDefault();

                                    if (dependencyKey is not null)
                                        return ImmutableList.Create((error, dependencyKey));

                                    return [];
                                })
                            .ToImmutableList();

                        var otherErrors =
                            compilationErrors.Except(compilationErrorsMissingElmMakeDependencies.Select(e => e.error))
                            .ToImmutableList();

                        if (0 < otherErrors.Count)
                        {
                            return
                                (CompilationResult)
                                otherErrors.Select(
                                    error =>
                                    new LocatedCompilationError(
                                        error.Location,
                                        error: CompilationError.AsCompilationError(error.Error))).ToImmutableList();
                        }

                        Result<ElmMakeError, ReadOnlyMemory<byte>> BuildElmMakeDependency(
                            CompilerSerialInterface.ElmMakeRequestStructure request)
                        {
                            if (request.EnableDebug && request.EnableOptimize)
                            {
                                return
                                    new ElmMakeError.Internal(
                                        new(
                                            ElmMakeInternalProblemKind.InvalidRequest,
                                            "Elm make cannot combine --debug and --optimize."));
                            }

                            var elmCodeFiles =
                                request.Files.ToImmutableDictionary(
                                    entry => entry.Path,
                                    entry => (ReadOnlyMemory<byte>)Convert.FromBase64String(entry.Content.AsBase64),
                                    keyComparer: EnumerableExtensions.EqualityComparer<IReadOnlyList<string>>());

                            return
                                ElmMakeCompiler.CompileWithPackagesAsync(
                                    FileTree.FromSetOfFilesWithStringPath(elmCodeFiles),
                                    request.EntryPointFilePath,
                                    request.OutputType.ElmMakeOutputTypeJs is not null
                                    ?
                                    Pine.Elm019.ElmMakeOutputType.JavaScript
                                    :
                                    Pine.Elm019.ElmMakeOutputType.Html,
                                    request.EnableDebug
                                    ?
                                    Pine.Elm019.ElmMakeFlavor.Debug
                                    :
                                    request.EnableOptimize
                                    ?
                                    Pine.Elm019.ElmMakeFlavor.Optimize
                                    :
                                    Pine.Elm019.ElmMakeFlavor.Development,
                                    compilationCache: elmMakeCompilationCache,
                                    workingDirectoryRelative: workingDirectoryRelative)
                                .GetAwaiter().GetResult()
                                .Map(text => (ReadOnlyMemory<byte>)Encoding.UTF8.GetBytes(text));
                        }

                        var newDependencies =
                            compilationErrorsMissingElmMakeDependencies
                            .Select(
                                error =>
                                {
                                    var dependencyTotalStopwatch = System.Diagnostics.Stopwatch.StartNew();

                                    TimedReport<CompilationIterationDependencyReport> completeDependencyReport(
                                        CompilationIterationDependencyReport dependencyReport) =>
                                        new(
                                            Report: dependencyReport,
                                            TotalTimeSpentMilli: (int)dependencyTotalStopwatch.ElapsedMilliseconds);

                                    var dependencyKey = error.dependencyKey;

                                    var elmMakeRequest = dependencyKey.ElmMakeDependency?.FirstOrDefault();

                                    if (elmMakeRequest is not null)
                                    {
                                        var result =
                                            BuildElmMakeDependency(elmMakeRequest)
                                            .MapError(
                                                cause =>
                                                new LocatedCompilationError(
                                                    error.error.Location,
                                                    new CompilationError(
                                                        DependencyError:
                                                        new(
                                                            [.. workingDirectoryRelative],
                                                            [.. elmMakeRequest.EntryPointFilePath],
                                                            cause))));

                                        return
                                            (key: dependencyKey,
                                            result,
                                            report: completeDependencyReport(
                                                new CompilationIterationDependencyReport(
                                                    DependencyKeySummary: "ElmMake")));
                                    }

                                    throw new Exception(
                                        "Protocol error: Unknown type of dependency: " +
                                        DescribeCompilationError(error.error));
                                })
                            .ToImmutableList();

                        currentIterationReport =
                            currentIterationReport with
                            {
                                DependenciesReports = [.. newDependencies.Select(dependency => dependency.report)],
                                TotalTimeSpentMilli = (int)totalStopwatch.ElapsedMilliseconds
                            };

                        var newDependenciesWithError =
                            newDependencies
                            .Select(dependency => dependency.result.IsErrOrNull())
                            .OfType<LocatedCompilationError>()
                            .ToImmutableList();

                        if (0 < newDependenciesWithError.Count)
                            return (CompilationResult)newDependenciesWithError;

                        var newStackFrame =
                            new StackFrame(
                                DiscoveredDependencies:
                                newDependencies.Select(
                                    dependency =>
                                    (dependency.key,
                                    dependency.result.Extract(
                                        error => throw new InvalidOperationException(DescribeCompilationError(error)))))
                                .ToImmutableList(),
                                IterationReport: currentIterationReport);

                        return
                            AsCompletelyLoweredElmApp(
                                sourceFiles: sourceFiles,
                                workingDirectoryRelative: workingDirectoryRelative,
                                compilationRootFilePath: compilationRootFilePath,
                                interfaceToHostRootModuleName: interfaceToHostRootModuleName,
                                skipUnreferencedElmMake: skipUnreferencedElmMake,
                                stack: stack.Push(newStackFrame),
                                elmCompilerCache,
                                elmMakeCompilationCache);
                    });
        }

        private static Result<string, (CompilationIterationResult, CompilationIterationCompilationReport report)>
            CachedElmAppCompilationIteration(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> sourceFiles,
            IReadOnlyList<string> compilationRootFilePath,
            IReadOnlyList<string> interfaceToHostRootModuleName,
            bool skipUnreferencedElmMake,
            IReadOnlyList<(CompilerSerialInterface.DependencyKey key, ReadOnlyMemory<byte> value)> dependencies,
            ElmCompilerCache2024 elmCompilerCache)
        {
            var totalStopwatch = System.Diagnostics.Stopwatch.StartNew();

            /*
             * 
            module CompileElmAppMain exposing (..)

            import Bytes
            import CompileBackendApp
            import CompileElmApp
                exposing
                    ( CompilationIterationSuccess
                    , DependencyKey
                    , ElmMakeEntryPointKind
                    , EntryPointClass
                    , LocatedCompilationError
                    )
            import Dict


            type CompilationIterationSuccess
                = CompilationIterationSuccess (List ( List String, Bytes.Bytes )) (Result String ElmMakeEntryPointKind)


            asCompletelyLoweredElmApp :
                List ( List String, Bytes.Bytes )
                -> List ( DependencyKey, Bytes.Bytes )
                -> List String
                -> List String
                -> List String
                -> Result (List LocatedCompilationError) CompilationIterationSuccess
            asCompletelyLoweredElmApp sourceFiles dependencies compilationRootFilePath interfaceToHostRootModuleName interfaceElmModuleNamePrefixes =
                case
                    CompileElmApp.asCompletelyLoweredElmApp
                        defaultEntryPoints
                        { sourceFiles = Dict.fromList sourceFiles
                        , dependencies = dependencies
                        , compilationRootFilePath = compilationRootFilePath
                        , interfaceToHostRootModuleName = interfaceToHostRootModuleName
                        , compilationInterfaceElmModuleNamePrefixes = interfaceElmModuleNamePrefixes
                        }
                of
                    Err err ->
                        Err err

                    Ok success ->
                        Ok
                            (CompilationIterationSuccess
                                (Dict.toList success.compiledFiles)
                                success.rootModuleEntryPointKind
                            )


            defaultEntryPoints : List EntryPointClass
            defaultEntryPoints =
                List.concat
                    [ CompileElmApp.defaultEntryPoints
                    , CompileBackendApp.entryPoints
                    ]

            -- Imported from module CompileElmApp:


            type CompilationError
                = MissingDependencyError DependencyKey
                | OtherCompilationError String


            type alias LocationInSourceFiles =
                { filePath : List String
                , locationInModuleText : Elm.Syntax.Range.Range
                }


            type LocatedInSourceFiles a
                = LocatedInSourceFiles LocationInSourceFiles a


            type alias LocatedCompilationError =
                LocatedInSourceFiles CompilationError


            type DependencyKey
                = ElmMakeDependency ElmMakeRequestStructure


            type alias ElmMakeRequestStructure =
                { files : AppFiles
                , entryPointFilePath : List String
                , outputType : ElmMakeOutputType
                , enableDebug : Bool
                }

             * */

            var sourceFilesValues =
                sourceFiles
                .Select(
                    entry =>
                    {
                        return
                            PineValue.List(
                                [
                                PineListValueForElmListString(entry.Key),
                                ElmValueEncoding.AsElmBytesBytes(entry.Value)
                                ]);
                    })
                .ToImmutableArray();

            var dependenciesValues =
                dependencies
                .Select(
                    dependency =>
                    {
                        return
                            PineValue.List(
                                [
                                dependency.key.DependencyKeyValue
                                ?? throw new Exception("Protocol error: Missing dependency key value."),

                                ElmValueEncoding.AsElmBytesBytes(dependency.value)
                                ]);
                    })
                .ToImmutableArray();

            IReadOnlyList<PineValue> arguments =
                [
                    // Source files
                    PineValue.List([..sourceFilesValues]),

                    // Dependencies
                    PineValue.List([..dependenciesValues]),

                    // Compilation root file path
                    PineListValueForElmListString(compilationRootFilePath),

                    // Interface to host root module name
                    PineListValueForElmListString(interfaceToHostRootModuleName),

                    // Interface Elm module name prefixes
                    PineValue.List(
                        [
                        .. ElmAppInterfaceConvention.CompilationInterfaceModuleNamePrefixes.Select(
                            ElmValueEncoding.StringAsPineValue)
                        ]),

                    skipUnreferencedElmMake ? PineKernelValues.TrueValue : PineKernelValues.FalseValue,
                ];

            var argumentsInProcess =
                arguments.Select(PineValueInProcess.Create).ToList();

            var interpretResult =
                Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter.Interpret(
                    DeclQualifiedName.Create(
                        ["CompileElmAppMain"],
                        "asCompletelyLoweredElmApp"),
                    argumentsInProcess,
                    CompilerModulesPreparedForInterpreter.Value);

            {
                if (interpretResult.IsErrOrNull() is { } err)
                {
                    var callStackNames =
                        string.Join(
                            "\n  at ",
                            err.CallStack.Select(frame => frame.FunctionName.FullName));

                    return
                        "Failed interpreting function to lower Elm app: " + err.Message +
                        (err.CallStack.Count is 0 ? "" : "\n  at " + callStackNames);
                }
            }

            if (interpretResult.IsOkOrNull() is not { } interpretResultValue)
            {
                throw new NotImplementedException(
                    "Unexpected result type: " + interpretResult.GetType());
            }

            var applyResultValue = interpretResultValue.Evaluate();

            var compilationResult =
                ParseCompilationResult(
                    applyResultValue,
                    elmCompilerCache);

            return
                (compilationResult,
                new CompilationIterationCompilationReport(
                    TotalTimeSpentMilli: (int)totalStopwatch.ElapsedMilliseconds));
        }


        private static CompilationIterationResult ParseCompilationResult(
            PineValue response,
            ElmCompilerCache2024 elmCompilerCache)
        {
            return
                ElmValueInterop.ParseElmResultValue(
                    response,
                    err:
                    err =>
                    CompilationIterationResult.err(ParseLocatedCompilationErrors(err, elmCompilerCache)),

                    ok:
                    loweringOk =>
                    (CompilationIterationResult)
                    ParseCompilationSuccess(loweringOk, elmCompilerCache),

                    invalid:
                    err =>
                    throw new Exception("Invalid result shape: " + err));
        }

        private static IReadOnlyList<CompilerSerialInterface.LocatedCompilationError> ParseLocatedCompilationErrors(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            if (pineValue is not PineValue.ListValue list)
            {
                throw new Exception(
                    "Expected list value, got: " + pineValue);
            }

            var mapped = new CompilerSerialInterface.LocatedCompilationError[list.Items.Length];

            for (var i = 0; i < list.Items.Length; i++)
            {
                var locatedCompilationErrorValue = list.Items.Span[i];

                var locatedCompilationError =
                    ParseLocatedCompilationError(
                        locatedCompilationErrorValue,
                        elmCompilerCache);

                mapped[i] = locatedCompilationError;
            }

            return mapped;
        }

        private static CompilerSerialInterface.LocatedCompilationError ParseLocatedCompilationError(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            /*

            type alias LocationInSourceFiles =
                { filePath : List String
                , locationInModuleText : Elm.Syntax.Range.Range
                }


            type LocatedInSourceFiles a
                = LocatedInSourceFiles LocationInSourceFiles a


            type alias LocatedCompilationError =
                LocatedInSourceFiles CompilationError

             * */

            var parseTagResult = ElmValueEncoding.ParseAsTag(pineValue);

            if (parseTagResult.IsErrOrNull() is { } parseTagError)
                throw new Exception("Failed to parse Elm choice: " + parseTagError);

            if (parseTagResult.IsOkOrNullable() is not { } tag)
            {
                throw new NotImplementedException(
                    "Unexpected result type: " + parseTagResult.GetType().FullName);
            }

            if (tag.tagName is not "LocatedInSourceFiles")
            {
                throw new Exception(
                    "Expected tag 'LocatedInSourceFiles', got: " + tag.tagName);
            }

            if (tag.tagArguments.Length is not 2)
            {
                throw new Exception(
                    "Expected list with two elements in tag 'LocatedInSourceFiles', got: " +
                    tag.tagArguments.Length);
            }

            var locationInSourceFilesValue = tag.tagArguments.Span[0];

            var locationInSourceFiles =
                ParseLocationInSourceFiles(
                    locationInSourceFilesValue,
                    elmCompilerCache);

            var compilationErrorValue = tag.tagArguments.Span[1];

            var compilationError =
                ParseCompilationError(compilationErrorValue, elmCompilerCache);

            return
                new CompilerSerialInterface.LocatedCompilationError(
                    locationInSourceFiles,
                    compilationError);
        }

        public static CompilerSerialInterface.LocationInSourceFiles ParseLocationInSourceFiles(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            var asElmValueResult =
                elmCompilerCache.PineValueDecodedAsElmValue(pineValue);

            if (asElmValueResult.IsErrOrNull() is { } err)
            {
                throw new Exception("Failed parsing as Elm value: " + err);
            }

            if (asElmValueResult.IsOkOrNull() is not { } asElmValue)
            {
                throw new Exception(
                    "Unexpected result type: " + asElmValueResult.GetType());
            }

            if (asElmValue is not ElmValue.ElmRecord asElmRecord)
            {
                throw new Exception("Expected Elm record value, got: " + asElmValue);
            }

            var filePathValue = asElmRecord["filePath"];

            if (filePathValue is not ElmValue.ElmList filePathList)
            {
                throw new Exception("Expected Elm list value, got: " + filePathValue);
            }

            var filePath =
                filePathList.Items
                .Select(
                    pathElement =>
                    {
                        if (pathElement is not ElmValue.ElmString pathString)
                        {
                            throw new Exception("Expected Elm string value, got: " + pathElement);
                        }

                        return pathString.Value;
                    })
                .ToImmutableList();

            if (asElmRecord["locationInModuleText"] is not ElmValue.ElmRecord range)
                throw new InvalidOperationException("Expected a source range in the lowering error location.");

            static (int Row, int Column) ReadPosition(ElmValue? value)
            {
                if (value is not ElmValue.ElmRecord position ||
                    position["row"] is not ElmValue.ElmInteger row ||
                    position["column"] is not ElmValue.ElmInteger column)
                {
                    throw new InvalidOperationException("Expected a row and column in the lowering error location.");
                }

                return (checked((int)row.Value), checked((int)column.Value));
            }

            var start = ReadPosition(range["start"]);
            var end = ReadPosition(range["end"]);

            return
                new CompilerSerialInterface.LocationInSourceFiles(
                    FilePath: filePath,
                    Region:
                    start == (0, 0) && end == (0, 0)
                    ?
                    null
                    :
                    new(new(start.Row, start.Column), new(end.Row, end.Column)));
        }

        private static CompilerSerialInterface.CompilationError ParseCompilationError(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            /*

           type CompilationError
               = MissingDependencyError DependencyKey
               | OtherCompilationError String

           type DependencyKey
               = ElmMakeDependency ElmMakeRequestStructure

            * */

            var parseTagResult = ElmValueEncoding.ParseAsTag(pineValue);

            if (parseTagResult.IsErrOrNull() is { } parseTagError)
                throw new Exception("Failed to parse Elm choice: " + parseTagError);

            if (parseTagResult.IsOkOrNullable() is not { } tag)
            {
                throw new NotImplementedException(
                    "Unexpected result type: " + parseTagResult.GetType().FullName);
            }

            if (tag.tagName is "MissingDependencyError")
            {
                if (tag.tagArguments.Length is not 1)
                {
                    throw new Exception(
                        "Expected list with one element in tag 'MissingDependencyError', got: " +
                        tag.tagArguments.Length);
                }

                var dependencyKeyValue = tag.tagArguments.Span[0];

                var dependencyKey = ParseDependencyKey(dependencyKeyValue, elmCompilerCache);

                if (dependencyKey.ElmMakeDependency is null)
                {
                    throw new Exception(
                        "Expected Elm make dependency key, got: " + dependencyKey);
                }

                return
                    new CompilerSerialInterface.CompilationError(
                        MissingDependencyError:
                        [
                        new CompilerSerialInterface.DependencyKey(
                            dependencyKey.ElmMakeDependency,
                            DependencyKeyValue: dependencyKeyValue)
                        ]);
            }

            if (tag.tagName is "OtherCompilationError")
            {
                if (tag.tagArguments.Length is not 1)
                {
                    throw new Exception(
                        "Expected list with one element in tag 'OtherCompilationError', got: " +
                        tag.tagArguments.Length);
                }

                var argumentAsElmValueResult =
                    elmCompilerCache.PineValueDecodedAsElmValue(tag.tagArguments.Span[0]);

                {
                    if (argumentAsElmValueResult.IsErrOrNull() is { } err)
                    {
                        throw new Exception("Failed parsing as Elm value: " + err);
                    }
                }

                if (argumentAsElmValueResult.IsOkOrNull() is not { } argumentAsElmValue)
                {
                    throw new Exception("Unexpected result type: " + argumentAsElmValueResult.GetType());
                }

                if (argumentAsElmValue is not ElmValue.ElmString asElmString)
                {
                    throw new Exception(
                        "Expected Elm string value, got: " + argumentAsElmValue);
                }

                return
                    new CompilerSerialInterface.CompilationError(
                        OtherCompilationError: [asElmString.Value]);
            }

            throw new Exception("Unexpected tag name: " + tag.tagName);
        }

        private static CompilerSerialInterface.DependencyKey ParseDependencyKey(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            var asElmValueResult =
                elmCompilerCache.PineValueDecodedAsElmValue(pineValue);

            if (asElmValueResult.IsErrOrNull() is { } err)
            {
                throw new Exception("Failed parsing as Elm value: " + err);
            }

            if (asElmValueResult.IsOkOrNull() is not { } asElmValue)
            {
                throw new Exception("Unexpected result type: " + asElmValueResult.GetType());
            }

            if (asElmValue is not ElmValue.ElmTag asElmTag)
            {
                throw new Exception("Expected Elm tag value, got: " + asElmValue);
            }

            var tagName = asElmTag.TagName;

            if (tagName is "ElmMakeDependency")
            {
                var arguments = asElmTag.Arguments;

                if (arguments.Count is not 1)
                {
                    throw new Exception("Expected tag with one argument, got: " + arguments.Count);
                }

                var elmMakeRequestStructure =
                    ParseElmMakeRequestStructure(arguments[0]);

                return new CompilerSerialInterface.DependencyKey(ElmMakeDependency: [elmMakeRequestStructure]);
            }

            throw new Exception("Unexpected tag name: " + tagName);
        }

        private static CompilerSerialInterface.ElmMakeRequestStructure ParseElmMakeRequestStructure(
            ElmValue asElmValue)
        {
            if (asElmValue is not ElmValue.ElmRecord asElmRecord)
            {
                throw new Exception("Expected Elm record value, got: " + asElmValue);
            }

            var filesElmValue = asElmRecord["files"];

            if (filesElmValue is null)
            {
                throw new Exception("Expected field 'files' in Elm record.");
            }

            if (filesElmValue is not ElmValue.ElmList filesElmList)
            {
                throw new Exception("Expected Elm list value, got: " + filesElmValue);
            }

            IReadOnlyList<CompilerSerialInterface.AppCodeEntry> filesList =
                [
                .. filesElmList.Items
                .Select(
                    fileEntry =>
                    {
                        if (fileEntry is not ElmValue.ElmList fileEntryList)
                        {
                            throw new Exception("Expected Elm list value, got: " + fileEntry);
                        }

                        if (fileEntryList.Items.Count is not 2)
                        {
                            throw new Exception("Expected list with two elements, got: " + fileEntryList.Items.Count);
                        }

                        var pathValue = fileEntryList.Items[0];

                        if (pathValue is not ElmValue.ElmList pathList)
                        {
                            throw new Exception("Expected Elm list value, got: " + pathValue);
                        }

                        var path =
                            pathList.Items
                            .Select(
                                pathElement =>
                                {
                                    if (pathElement is not ElmValue.ElmString pathString)
                                    {
                                        throw new Exception("Expected Elm string value, got: " + pathElement);
                                    }

                                    return pathString.Value;
                                })
                            .ToImmutableList();

                        var contentValue = fileEntryList.Items[1];

                        if (contentValue is not ElmValue.ElmBytes contentBytes)
                        {
                            throw new Exception("Expected Elm bytes value, got: " + contentValue);
                        }

                        var contentBase64 = Convert.ToBase64String(contentBytes.Value.Span);

                        return
                            new CompilerSerialInterface.AppCodeEntry(
                                Path: path,
                                Content: new CompilerSerialInterface.BytesJson(contentBase64));
                    })
                ];

            var entryPointFilePathValue = asElmRecord["entryPointFilePath"];

            if (entryPointFilePathValue is not ElmValue.ElmList entryPointFilePathList)
            {
                throw new Exception("Expected Elm list value, got: " + entryPointFilePathValue);
            }

            var entryPointFilePath =
                entryPointFilePathList.Items
                .Select(
                    pathElement =>
                    {
                        if (pathElement is not ElmValue.ElmString pathString)
                        {
                            throw new Exception("Expected Elm string value, got: " + pathElement);
                        }

                        return pathString.Value;
                    })
                .ToImmutableList();

            var outputTypeValue = asElmRecord["outputType"];

            if (outputTypeValue is null)
            {
                throw new Exception("Expected field 'outputType' in Elm record.");
            }

            var outputType = ParseElmMakeOutputType(outputTypeValue);

            var enableDebugValue = asElmRecord["enableDebug"];

            if (enableDebugValue is null)
            {
                throw new Exception("Expected field 'enableDebug' in Elm record.");
            }

            if (enableDebugValue is not ElmValue.ElmTag enableDebugBoolTag)
            {
                throw new Exception("Expected Elm tag value, got: " + enableDebugValue);
            }

            var enableDebug =
                enableDebugBoolTag.TagName switch
                {
                    "True" => true,
                    "False" => false,

                    _ =>
                    throw new Exception("Unexpected tag name: " + enableDebugBoolTag.TagName)
                };

            return
                new CompilerSerialInterface.ElmMakeRequestStructure(
                    Files: filesList,
                    EntryPointFilePath: entryPointFilePath,
                    OutputType: outputType,
                    EnableDebug: enableDebug,
                    EnableOptimize: false);
        }

        private static CompilerSerialInterface.ElmMakeOutputType ParseElmMakeOutputType(ElmValue elmValue)
        {
            if (elmValue is not ElmValue.ElmTag elmTag)
            {
                throw new Exception("Expected tag value, got: " + elmValue);
            }

            if (elmTag.TagName is "ElmMakeOutputTypeJs")
            {
                return new CompilerSerialInterface.ElmMakeOutputType(ElmMakeOutputTypeJs: [new object()]);
            }

            if (elmTag.TagName is "ElmMakeOutputTypeHtml")
            {
                return new CompilerSerialInterface.ElmMakeOutputType(ElmMakeOutputTypeHtml: [new object()]);
            }

            throw new Exception("Unexpected tag name: " + elmTag.TagName);
        }

        private static CompilationIterationSuccess ParseCompilationSuccess(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            var parseTagResult = ElmValueEncoding.ParseAsTag(pineValue);

            if (parseTagResult.IsErrOrNull() is { } parseTagError)
                throw new Exception("Failed to parse Elm choice: " + parseTagError);

            if (parseTagResult.IsOkOrNullable() is not { } tag)
            {
                throw new NotImplementedException(
                    "Unexpected result type: " + parseTagResult.GetType().FullName);
            }

            if (tag.tagName is not "CompilationIterationSuccess")
            {
                throw new Exception(
                    "Expected tag 'CompilationIterationSuccess', got: " + tag.tagName);
            }

            if (tag.tagArguments.Length is not 2)
            {
                throw new Exception(
                    "Expected list with two elements in tag 'CompilationIterationSuccess', got: " +
                    tag.tagArguments.Length);
            }

            var compiledFilesValue = tag.tagArguments.Span[0];

            if (compiledFilesValue is not PineValue.ListValue compiledFilesList)
            {
                throw new Exception(
                    "Expected first element to be a list, got: " + compiledFilesValue);
            }

            var compiledFilesResult =
                elmCompilerCache.PineValueDecodedAsElmValue(compiledFilesValue);

            if (compiledFilesResult.IsErrOrNull() is { } err)
            {
                throw new Exception(
                    "Failed parsing compiled files: " + err);
            }

            if (compiledFilesResult.IsOkOrNull() is not { } compiledFilesElmValue)
            {
                throw new Exception(
                    "Unexpected result type: " + compiledFilesResult.GetType());
            }

            if (compiledFilesElmValue is not ElmValue.ElmList compiledFilesElmList)
            {
                throw new Exception(
                    "Expected list value, got: " + compiledFilesElmValue);
            }

            var compiledFiles =
                compiledFilesElmList.Items
                .Select(
                    compiledFileElmValue =>
                    {
                        if (compiledFileElmValue is not ElmValue.ElmList compiledFileElmList)
                        {
                            throw new Exception(
                                "Expected list value, got: " + compiledFileElmValue);
                        }

                        if (compiledFileElmList.Items.Count is not 2)
                        {
                            throw new Exception(
                                "Expected list with two elements, got: " + compiledFileElmList.Items.Count);
                        }

                        var pathElmValue = compiledFileElmList.Items[0];

                        if (pathElmValue is not ElmValue.ElmList pathElmList)
                        {
                            throw new Exception(
                                "Expected string value, got: " + pathElmValue);
                        }

                        var path =
                            pathElmList.Items
                            .Select(
                                pathElement =>
                                {
                                    if (pathElement is not ElmValue.ElmString pathString)
                                    {
                                        throw new Exception(
                                            "Expected string value, got: " + pathElement);
                                    }

                                    return pathString.Value;
                                })
                            .ToImmutableList();

                        var contentElmValue = compiledFileElmList.Items[1];

                        if (contentElmValue is not ElmValue.ElmBytes contentElmBytes)
                        {
                            throw new Exception(
                                "Expected bytes value, got: " + contentElmValue);
                        }

                        return (path, contentElmBytes.Value);
                    })
                .ToImmutableDictionary(
                    entry =>
                    (IReadOnlyList<string>)entry.path,
                    entry =>
                    entry.Value);

            var rootModuleEntryPointKindValue = tag.tagArguments.Span[1];

            var rootModuleEntryPointKindResult =
                ParseElmMakeEntryPointKindResult(
                    rootModuleEntryPointKindValue,
                    elmCompilerCache);

            return
                new CompilationIterationSuccess(
                    CompiledFiles: compiledFiles,
                    rootModuleEntryPointKindResult);
        }

        private static Result<string, CompilerSerialInterface.ElmMakeEntryPointKind> ParseElmMakeEntryPointKindResult(
            PineValue pineValue,
            ElmCompilerCache2024 elmCompilerCache)
        {
            var asElmValueResult =
                elmCompilerCache.PineValueDecodedAsElmValue(pineValue);

            if (asElmValueResult.IsErrOrNull() is { } err)
            {
                throw new Exception("Failed parsing as Elm value: " + err);
            }

            if (asElmValueResult.IsOkOrNull() is not { } asElmValue)
            {
                throw new Exception("Unexpected result type: " + asElmValueResult.GetType());
            }

            if (asElmValue is not ElmValue.ElmTag asElmTag)
            {
                throw new Exception("Expected Elm tag value, got: " + asElmValue);
            }

            if (asElmTag.TagName is "Err")
            {
                var arguments = asElmTag.Arguments;

                if (arguments.Count is not 1)
                {
                    throw new Exception("Expected tag with one argument, got: " + arguments.Count);
                }

                var errValue = arguments[0];

                if (errValue is not ElmValue.ElmString errString)
                {
                    throw new Exception("Expected Elm string value, got: " + errValue);
                }

                return Result<string, CompilerSerialInterface.ElmMakeEntryPointKind>.err(errString.Value);
            }

            if (asElmTag.TagName is "Ok")
            {
                var arguments = asElmTag.Arguments;

                if (arguments.Count is not 1)
                {
                    throw new Exception("Expected tag with one argument, got: " + arguments.Count);
                }

                var okValue = arguments[0];

                var okResult = ParseElmMakeEntryPointKind(okValue);

                return Result<string, CompilerSerialInterface.ElmMakeEntryPointKind>.ok(okResult);
            }

            throw new Exception("Unexpected tag name: " + asElmTag.TagName);
        }

        private static CompilerSerialInterface.ElmMakeEntryPointKind ParseElmMakeEntryPointKind(
            ElmValue asElmValue)
        {
            /*
             * 

            type ElmMakeEntryPointKind
                = ClassicMakeEntryPoint ElmMakeEntryPointStruct
                | BlobMakeEntryPoint ElmMakeEntryPointStruct


            type alias ElmMakeEntryPointStruct =
                { elmMakeJavaScriptFunctionName : String
                }

             * */

            if (asElmValue is not ElmValue.ElmTag asElmTag)
            {
                throw new Exception("Expected Elm tag value, got: " + asElmValue);
            }

            var tagName = asElmTag.TagName;

            if (tagName is "ClassicMakeEntryPoint")
            {
                return new CompilerSerialInterface.ElmMakeEntryPointKind.ClassicMakeEntryPoint();
            }

            if (tagName is "BlobMakeEntryPoint")
            {
                return new CompilerSerialInterface.ElmMakeEntryPointKind.BlobMakeEntryPoint();
            }

            throw new Exception("Unexpected tag name: " + tagName);
        }

        private static PineValue PineListValueForElmListString(IEnumerable<string> strings) =>
            PineValue.List([.. strings.Select(ElmValueEncoding.StringAsPineValue)]);


        public static string InterfaceToHostRootModuleName => "Backend.InterfaceToHost_Root";

        public static readonly Lazy<Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>>>
            CachedCompilerElmProgramCodeFilesForElmBackend =
            new(LoadCompilerElmProgramCodeFilesForElmBackend);

        /// <summary>
        /// The Elm compiler modules (the <c>CompileElmAppMain</c> program and its transitive
        /// dependencies) parsed and canonicalized for evaluation with
        /// <see cref="Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter"/>. This replaces the previous
        /// approach of applying the compiled compiler environment from
        /// <see cref="BundledElmEnvironments"/> via <see cref="ElmCompilerInElm2024"/>.
        /// </summary>
        public static readonly Lazy<Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter.Prepared>
            CompilerModulesPreparedForInterpreter =
            new(PrepareCompilerModulesForInterpreter);

        private static Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter.Prepared PrepareCompilerModulesForInterpreter()
        {
            var containerTree =
                Pine.Core.Elm.ElmInElm.BundledFiles.CompilerSourceContainerFilesDefault.Value;

            var kernelTree =
                Pine.Core.Elm.ElmInElm.BundledFiles.ElmKernelModulesDefault.Value;

            static IEnumerable<string> EnumerateElmModuleTexts(FileTree tree) =>
                tree.EnumerateFilesTransitive()
                .Where(
                    file => file.path.Count > 0 && file.path[^1].EndsWith(".elm", StringComparison.OrdinalIgnoreCase))
                .Select(file => Encoding.UTF8.GetString(file.fileContent.Span));

            var rootModuleText =
                Encoding.UTF8.GetString(
                    (containerTree.GetNodeAtPath(["src", "CompileElmAppMain.elm"])
                    as FileTree.FileNode
                    ?? throw new Exception("Did not find src/CompileElmAppMain.elm in bundled compiler source."))
                    .Bytes.Span);

            // The compiler program depends on the elm-kernel-modules standard library as well as
            // the modules shipped inside the compiler-source container (elm-syntax, Base64, and the
            // 'src' compiler modules). The 'tests' modules are excluded because they are not part of
            // the compiler program and can introduce conflicting/duplicate module names.
            var availableModulesTexts =
                EnumerateElmModuleTexts(kernelTree)
                .Concat(
                    containerTree.EnumerateFilesTransitive()
                    .Where(
                        file =>
                        file.path.Count > 0 &&
                        file.path[^1].EndsWith(".elm", StringComparison.OrdinalIgnoreCase) &&
                        file.path[0] is not "tests")
                    .Select(file => Encoding.UTF8.GetString(file.fileContent.Span)))
                .ToImmutableArray();

            var orderedModulesTexts =
                Pine.Core.Elm.Syntax.ElmModule.ModulesTextOrderedForCompilationByDependencies(
                    rootModulesTexts: [rootModuleText],
                    availableModulesTexts: availableModulesTexts);

            return
                Pine.Core.Elm.Syntax.Interpreter.ElmSyntaxInterpreter.PrepareModules(orderedModulesTexts)
                .Extract(err => throw new Exception("Failed preparing compiler modules for interpreter: " + err));
        }

        public static Result<string, IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>>> LoadCompilerElmProgramCodeFilesForElmBackend() =>
            Pine.Core.Elm.ElmInElm.BundledFiles.LoadElmCompilerSourceCodeFiles();

        public static string CompileCompilationErrorsDisplayText(
            IReadOnlyList<LocatedCompilationError>? compilationErrors)
        {
            var errorsText =
                compilationErrors is null
                ?
                null
                :
                string.Join("\n\n", compilationErrors.Select(DescribeCompilationError));

            return
                "Compilation failed with " + compilationErrors?.Count + " error" +
                (compilationErrors?.Count is 1 ? "" : "s") +
                ":\n\n" +
                errorsText;
        }

        public static string DescribeCompilationError(LocatedCompilationError locatedCompilationError)
        {
            var (location, error) = locatedCompilationError;

            var source =
                location is null ? "without location information" : "in file " + string.Join('/', location.FilePath);

            if (error.DependencyError is not null && location?.Region is { } region)
                source += ":" + DescribeRegion(region);

            return source + ": " + DescribeCompilationError(error);
        }

        private static string DescribeCompilationError(
            CompilerSerialInterface.LocatedCompilationError locatedCompilationError) =>
            "in file " + string.Join('/', locatedCompilationError.Location.FilePath) + ": " +
            DescribeCompilationError(locatedCompilationError.Error);

        private static string DescribeCompilationError(CompilationError compilationError)
        {
            if (compilationError.OtherError is { } otherError)
                return otherError;

            if (compilationError.DependencyError is { } dependencyError)
                return DescribeElmMakeDependencyFailure(dependencyError);

            throw new Exception(
                "Unexpected shape of value " +
                System.Text.Json.JsonSerializer.Serialize(
                    compilationError,
                    new System.Text.Json.JsonSerializerOptions
                    {
                        DefaultIgnoreCondition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull,
                        WriteIndented = true
                    }));
        }

        private static string DescribeElmMakeDependencyFailure(ElmMakeDependencyFailure failure)
        {
            var workingDirectory =
                failure.WorkingDirectoryRelative.IsEmpty
                ?
                ""
                :
                " (relative to '" + string.Join('/', failure.WorkingDirectoryRelative) + "')";

            var cause =
                failure.Cause switch
                {
                    ElmMakeError.Diagnostics diagnostics =>
                    string.Join("\n", diagnostics.Problems.Select(DescribeElmMakeProblem)),

                    ElmMakeError.Unsupported unsupported =>
                    DescribeElmMakeLocation(unsupported.Problem.Location) + ": Unsupported feature: " +
                    unsupported.Problem.Feature +
                    (unsupported.Problem.Name is { } name ? " (" + name + ")" : "") +
                    (unsupported.Problem.Arity is { } arity ? " (arity " + arity + ")" : ""),

                    ElmMakeError.Internal failureDetails =>
                    "Internal ElmMake error (" + failureDetails.Problem.Kind + "): " + failureDetails.Problem.Context,

                    _ =>
                    throw new NotImplementedException(
                        nameof(DescribeElmMakeDependencyFailure) + " does not handle error variant: " +
                        failure.Cause.GetType().Name),
                };

            return
                "Dependency Error: ElmMake failed for '" + string.Join('/', failure.EntryPointFilePath) + "'" +
                workingDirectory + ":\n" + cause;
        }

        private static string DescribeElmMakeProblem(ElmMakeProblem problem)
        {
            var kind = problem.Kind;

            return
                DescribeElmMakeLocation(problem.Location) + ": " + kind.Code +
                (kind.Names.IsEmpty ? "" : ": " + string.Join(", ", kind.Names)) +
                (kind.ExpectedArity is { } expected ? " (expected " + expected + ", got " + kind.ActualArity + ")" : "") +
                (kind.Details is { } details ? "\n" + details : "");
        }

        private static string DescribeElmMakeLocation(ElmMakeLocation location) =>
            location switch
            {
                ElmMakeLocation.Project => "project",
                ElmMakeLocation.File file => file.FileId.FormatPath(),
                ElmMakeLocation.Source source => source.FileId.FormatPath() + ":" + DescribeRegion(source.Region),

                _ =>
                throw new NotImplementedException(
                    nameof(DescribeElmMakeLocation) + " does not handle location variant: " + location.GetType().Name),
            };

        private static string DescribeRegion(ElmMakeRegion region) =>
            FormattableString.Invariant(
                $"{region.Start.Line}:{region.Start.Column}-{region.End.Line}:{region.End.Column}");

        private static string DescribeCompilationError(CompilerSerialInterface.CompilationError compilationError)
        {
            var otherCompilationError =
                compilationError?.OtherCompilationError?.FirstOrDefault();

            if (otherCompilationError is { } otherError)
                return otherError;

            return
                System.Text.Json.JsonSerializer.Serialize(
                    compilationError,
                    new System.Text.Json.JsonSerializerOptions
                    {
                        DefaultIgnoreCondition = System.Text.Json.Serialization.JsonIgnoreCondition.WhenWritingNull,
                        WriteIndented = true
                    });
        }

        private static long EstimateCacheItemSizeInMemory(
            CompilationIterationSuccess compilationIterationSuccess) =>
            EstimateCacheItemSizeInMemory(compilationIterationSuccess.CompiledFiles);

        private static long EstimateCacheItemSizeInMemory(CompilationResult item) =>
            item.Unpack(
                fromErr: errors => errors.Sum(EstimateCacheItemSizeInMemory),
                fromOk: EstimateCacheItemSizeInMemory);

        private static long EstimateCacheItemSizeInMemory(CompilationSuccess compilationSuccess) =>
            EstimateCacheItemSizeInMemory(compilationSuccess.Result);

        private static long EstimateCacheItemSizeInMemory(
            IImmutableDictionary<IReadOnlyList<string>, ReadOnlyMemory<byte>> item) =>
            item?.Sum(file => file.Key.Sum(e => e.Length) + file.Value.Length) ?? 0;

        private static long EstimateCacheItemSizeInMemory(LocatedCompilationError compilationError) =>
            100 + (compilationError.location?.FilePath.Sum(e => e.Length) ?? 0) +
            EstimateCacheItemSizeInMemory(compilationError.error);

        private static long EstimateCacheItemSizeInMemory(CompilationError compilationError)
        {
            if (compilationError.DependencyError is not { } dependencyError)
                return (compilationError.OtherError?.Length ?? 0) * 2L;

            var contextSize =
                dependencyError.WorkingDirectoryRelative.Sum(part => part.Length) +
                dependencyError.EntryPointFilePath.Sum(part => part.Length);

            var causeSize =
                dependencyError.Cause switch
                {
                    ElmMakeError.Diagnostics diagnostics =>
                    diagnostics.Problems.Sum(
                        problem => 100L + problem.Kind.Names.Sum(name => name.Length) +
                            (problem.Kind.Details?.Length ?? 0)),

                    ElmMakeError.Unsupported unsupported => 100L + (unsupported.Problem.Name?.Length ?? 0),
                    ElmMakeError.Internal failure => (long)failure.Problem.Context.Length,

                    _ =>
                    throw new NotImplementedException(
                        nameof(EstimateCacheItemSizeInMemory) + " does not handle error variant: " +
                        dependencyError.Cause.GetType().Name),
                };

            return (contextSize + causeSize) * 2;
        }

        public record CompilationIterationReport(
            CompilationIterationCompilationReport Compilation,
            IReadOnlyList<TimedReport<CompilationIterationDependencyReport>>? DependenciesReports,
            int? TotalTimeSpentMilli);

        public record CompilationIterationCompilationReport(
            int TotalTimeSpentMilli);

        public record CompilationIterationDependencyReport(
            string DependencyKeySummary);

        public record TimedReport<T>(T Report, int TotalTimeSpentMilli);

        /// <summary>The request path is relative to <see cref="WorkingDirectoryRelative"/> in the supplied source tree.</summary>
        public sealed record ElmMakeDependencyFailure(
            ImmutableArray<string> WorkingDirectoryRelative,
            ImmutableArray<string> EntryPointFilePath,
            ElmMakeError Cause);

        public record CompilationError(
            ElmMakeDependencyFailure? DependencyError = null,
            string? OtherError = null)
        {
            public static CompilationError AsCompilationError(
                CompilerSerialInterface.CompilationError compilationError) =>
                new(
                    OtherError:
                    compilationError.OtherCompilationError?.Single() ??
                    throw new InvalidOperationException(
                        "Expected a non-dependency lowering error: " +
                        DescribeCompilationError(compilationError)));
        }

        public record LocatedCompilationError(
            CompilerSerialInterface.LocationInSourceFiles? location,
            CompilationError error);
    }

    namespace CompilerSerialInterface
    {
        [System.Text.Json.Serialization.JsonConverter(typeof(JsonConverterForChoiceType))]
        public abstract record ElmMakeEntryPointKind
        {
            public record ClassicMakeEntryPoint
                : ElmMakeEntryPointKind;

            public record BlobMakeEntryPoint
                : ElmMakeEntryPointKind;
        }

        public record CompilationError(
            IReadOnlyList<string>? OtherCompilationError = null,
            IReadOnlyList<DependencyKey>? MissingDependencyError = null);

        public record LocatedCompilationError(
            LocationInSourceFiles Location,
            CompilationError Error);

        public record LocationInSourceFiles(
            IReadOnlyList<string> FilePath,
            ElmMakeRegion? Region = null);

        public record DependencyKey(
            IReadOnlyList<ElmMakeRequestStructure> ElmMakeDependency,
            PineValue? DependencyKeyValue = null);

        public record ElmMakeRequestStructure(
            IReadOnlyList<AppCodeEntry> Files,
            IReadOnlyList<string> EntryPointFilePath,
            ElmMakeOutputType OutputType,
            bool EnableDebug,
            bool EnableOptimize);

        public record ElmMakeOutputType(
            IReadOnlyList<object>? ElmMakeOutputTypeHtml = null,
            IReadOnlyList<object>? ElmMakeOutputTypeJs = null);

        public record AppCodeEntry(
            IReadOnlyList<string> Path,
            BytesJson Content);

        public record BytesJson(string AsBase64)
        {
            public static BytesJson AsJson(ReadOnlyMemory<byte> bytes) =>
                new(AsBase64: Convert.ToBase64String(bytes.Span));
        }
    }
}
