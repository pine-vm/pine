using AwesomeAssertions;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Elm.LanguageServer;
using Pine.Core.Files;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.LanguageServerProtocol;
using Pine.Core.PineLanguage;
using Pine.Core.Tests.Elm.LanguageServer;
using Pine.Elm;
using Pine.Elm.LanguageServerAdapters;
using StreamJsonRpc;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Threading.Tasks;
using Xunit;

using ElmLanguageServer = Pine.Core.Elm.LanguageServer.LanguageServer;

namespace Pine.IntegrationTests;

public class ElmLanguageServerTests
{
    [Fact]
    public async Task Production_language_server_compiles_import_and_declaration_leaves_but_only_caches_declarations()
    {
        var bundle = LanguageServiceBundle.Embedded;
        var leafCalls = new ConcurrentDictionary<PineValue, int>();
        var cachedLeaves = bundle.Leaves.Keys.Intersect(bundle.CacheConfiguration.AlwaysCacheExpressions).ToArray();
        cachedLeaves.Should().HaveCount(2);
        var importLeaf = bundle.Leaves.Keys.Except(cachedLeaves).Should().ContainSingle().Which;

        using var server =
            LanguageServerComposition.CreateLanguageServer(
                pineAppVersionId: "representation-policy-test",
                logDelegate: Console.WriteLine,
                elmPackagesSearchDirectories: [],
                collectInvocationCacheStatistics: true,
                reportExitPrecompiledLeaf:
                (expression, _, result) =>
                {
                    if (result is not null && bundle.Leaves.ContainsKey(expression))
                        leafCalls.AddOrUpdate(expression, 1, (_, count) => count + 1);
                });

        server.Initialize(new InitializeParams(null, new ClientCapabilities(null, null), null, null, [], null));
        await server.WorkspaceInitializationTask!;

        var source =
            "module Reuse exposing (..)\n\nlarge = [" + string.Join(", ", Enumerable.Repeat("123", 128)) +
            "]\n\nimport Maybe exposing (Maybe(..))\n\nsmall = 1\n";

        var edited = source.Replace("small = 1", "small = 2", StringComparison.Ordinal);

        const string Uri = "file:///representation-policy/Reuse.elm";
        await server.TextDocument_didOpenAsync(new TextDocumentItem(Uri, "elm", 1, source));
        AssertSymbols(Uri);

        AssertDeclarationCalls(2);
        leafCalls.TryGetValue(importLeaf, out var initialImportCalls).Should().BeTrue();

        var beforeEdit = server.GetInvocationCacheStatistics()!.PerExpression;
        await server.TextDocument_didChangeAsync(new(Uri, 2), [new(null, null, edited)]);
        AssertSymbols(Uri);

        AssertDeclarationCalls(3);
        var afterEditImportCalls = leafCalls[importLeaf];
        afterEditImportCalls.Should().BeGreaterThan(initialImportCalls);

        var afterEdit = server.GetInvocationCacheStatistics()!.PerExpression;

        foreach (var key in cachedLeaves)
            afterEdit[key].HitCount.Should().BeGreaterThan(beforeEdit[key].HitCount);

        const string IdenticalUri = "file:///representation-policy/Identical.elm";
        await server.TextDocument_didOpenAsync(new TextDocumentItem(IdenticalUri, "elm", 1, edited));
        AssertSymbols(IdenticalUri);
        AssertDeclarationCalls(3);
        leafCalls[importLeaf].Should().Be(afterEditImportCalls);

        var afterIdentical = server.GetInvocationCacheStatistics()!.PerExpression;

        foreach (var key in bundle.CacheConfiguration.AlwaysCacheExpressions.Except(bundle.Leaves.Keys))
            afterIdentical[key].HitCount.Should().BeGreaterThan(afterEdit[key].HitCount);

        server.GetInvocationCacheLearningState().Should().BeNull();

        void AssertDeclarationCalls(int expected)
        {
            foreach (var key in cachedLeaves)
                leafCalls[key].Should().Be(expected);
        }

        void AssertSymbols(string uri) =>
            server.TextDocument_documentSymbol(new TextDocumentIdentifier(uri))
            .Select(symbol => symbol.Name)
            .Should().Contain(["large", "small"]);
    }

    [Fact]
    public async Task CodeLens_counts_workspace_references_for_an_escaped_document_uri()
    {
        var workspace = Directory.CreateTempSubdirectory("pine-codelens-\u00e9-");

        try
        {
            const string Declaration =
                """
                module Helpers exposing (..)

                helper : Int
                helper = 1
                """;

            var declarationPath = Path.Combine(workspace.FullName, "Helpers.elm");
            var callerPath = Path.Combine(workspace.FullName, "Caller.elm");
            File.WriteAllText(declarationPath, Declaration);

            File.WriteAllText(
                callerPath,
                """
                module Caller exposing (value)

                import Helpers

                value = Helpers.helper
                """);

            using var server =
                LanguageServerComposition.CreateLanguageServer(
                    pineAppVersionId: "escaped-uri-test",
                    elmPackagesSearchDirectories: []);

            server.Initialize(
                new InitializeParams(
                    ProcessId: null,
                    Capabilities: new ClientCapabilities(null, null),
                    RootPath: null,
                    RootUri: new Uri(workspace.FullName).AbsoluteUri,
                    WorkspaceFolders: [],
                    ClientInfo: null));

            await server.WorkspaceInitializationTask!;

            var document = new TextDocumentIdentifier(new Uri(declarationPath).AbsoluteUri);
            await server.TextDocument_didOpenAsync(new(document.Uri, "elm", 1, Declaration));

            var lens = server.TextDocument_codeLens(new(document)).Should().ContainSingle().Which;
            var resolved = server.CodeLens_resolve(lens);
            resolved.Command.Should().NotBeNull();
            resolved.Command!.Title.Should().Be("1 reference");

            var reference =
                server.TextDocument_references(
                    new ReferenceParams(document, new Position(Line: 3, Character: 0), new(IncludeDeclaration: false)))
                .Should().ContainSingle().Which;

            new Uri(reference.Uri).LocalPath.Should().Be(callerPath);
        }
        finally
        {
            workspace.Delete(recursive: true);
        }
    }

    [Fact]
    public async Task CodeLens_counts_StringParsing_references_with_VSCode_Windows_URIs()
    {
        const string DiskRoot = "file:///K:/Source/Repos/elm-time/implement/elm-in-elm/pine-elm-syntax/";
        const string EditorRoot = "file:///k%3A/Source/Repos/elm-time/implement/elm-in-elm/pine-elm-syntax/";
        const string ParserPath = "src/ElmSyntax/Concrete/Parser/";

        var files = new FileStoreFromConcurrentDictionary();
        var sources = BundledFiles.CompilerSourceContainerFilesDefault.Value;

        foreach (var fileName in new[] { "StringParsing.elm", "FromString.elm", "TokensFromString.elm" })
        {
            var path = (ParserPath + fileName).Split('/').ToImmutableList();
            var file = (FileTree.FileNode)sources.GetNodeAtPath(path.Insert(0, "pine-elm-syntax"))!;
            files.SetFileContent(path, file.Bytes);
        }

        var workspace = new WorkspaceFromFileStoreMounts([new FileStoreMount(new Uri(DiskRoot), files)]);

        using var server =
            new ElmLanguageServer(
                LanguageServerComposition.CreateSessionFactory("windows-codelens-test"),
                workspace,
                EmptyElmPackageSource.Instance,
                new StubDiagnosticsProvider(),
                new StubDocumentFormatter(source => Result<DocumentFormattingError, string>.ok(source)),
                new LanguageServerOptions("windows-codelens-test"));

        server.Initialize(new InitializeParams(null, new ClientCapabilities(null, null), null, EditorRoot, [], null));
        await server.WorkspaceInitializationTask!;

        const string DeclarationPath = ParserPath + "StringParsing.elm";
        const string CallerPath = ParserPath + "FromString.elm";
        var declarationSource = ReadSource(DeclarationPath);

        var implementationLine =
            Array.FindIndex(
                declarationSource.Split('\n'),
                line => line.StartsWith("isIdentifierStart character", StringComparison.Ordinal));

        implementationLine.Should().BeGreaterThan(0);

        var position = new Position(Line: (uint)implementationLine, Character: 0);
        var diskDocument = new TextDocumentIdentifier(DiskRoot + DeclarationPath);
        var editorDocument = new TextDocumentIdentifier(EditorRoot + DeclarationPath);
        var indexedReferences = References(diskDocument);

        indexedReferences.Should().Contain(location => location.Uri == DiskRoot + CallerPath);
        indexedReferences.Should().Contain(location => location.Uri == DiskRoot + ParserPath + "TokensFromString.elm");

        await server.TextDocument_didOpenAsync(new(EditorRoot + CallerPath, "elm", 1, ReadSource(CallerPath)));
        await server.TextDocument_didOpenAsync(new(editorDocument.Uri, "elm", 1, declarationSource));

        var lens =
            server.TextDocument_codeLens(new(editorDocument))
            .Should().ContainSingle(item => item.Range.Start.Line == position.Line - 1).Which;

        var resolved = server.CodeLens_resolve(lens);
        resolved.Command.Should().NotBeNull();
        resolved.Command!.Title.Should().Be(indexedReferences.Count + " references");
        References(editorDocument).Should().BeEquivalentTo(indexedReferences);

        string ReadSource(string path) =>
            Encoding.UTF8.GetString(files.GetFileContent(path.Split('/').ToImmutableList())!.Value.Span);

        IReadOnlyList<Location> References(TextDocumentIdentifier document) =>
            server.TextDocument_references(new(document, position, new(IncludeDeclaration: false)));
    }

    [Fact]
    public async Task Language_server_reports_capabilities_Async()
    {
        var executablePath = FindPineExecutableFilePath();

        using var lspProcess =
            Process.Start(
                new ProcessStartInfo(executablePath)
                {
                    Arguments = "  lsp  --log-dir=.",
                    RedirectStandardInput = true,
                    RedirectStandardOutput = true,
                }) ?? throw new Exception("Failed starting process");

        try
        {
            var handler =
                new HeaderDelimitedMessageHandler(
                    sendingStream: lspProcess.StandardInput.BaseStream,
                    receivingStream: lspProcess.StandardOutput.BaseStream,
                    formatter: LanguageServerRpcTarget.JsonRpcMessageFormatterDefault());

            using var jsonRpc = new JsonRpc(handler);

            jsonRpc.StartListening();

            var initParams =
                new InitializeParams(
                    ProcessId: Environment.ProcessId,
                    Capabilities: new ClientCapabilities(Workspace: null, TextDocument: null),
                    RootPath: null,
                    RootUri: null,
                    WorkspaceFolders: [],
                    ClientInfo: null);

            Console.WriteLine(
                "initParams:\n" +
                JsonSerializer.Serialize(initParams));

            var initResponse =
                await jsonRpc.InvokeWithParameterObjectAsync<object>(
                    "initialize",
                    initParams);

            Console.WriteLine(
                "initResponse:\n" +
                JsonSerializer.Serialize(initResponse));

            /*
             * Example from deno lsp:
             * {"capabilities":{"textDocumentSync":{"openClose":true,"change":2,"save":{}},"selectionRangeProvider":true,"hoverProvider":true,"completionProvider":{"resolveProvider":true,"triggerCharacters":[".","\u0022","\u0027","\u0060","/","@","\u003C","#"],"allCommitCharacters":[".",";","("]},"signatureHelpProvider":{"triggerCharacters":[",","(","\u003C"],"retriggerCharacters":[")"]},"definitionProvider":true,"typeDefinitionProvider":true,"implementationProvider":true,"referencesProvider":true,"documentHighlightProvider":true,"documentSymbolProvider":{"label":"Deno"},"workspaceSymbolProvider":true,"codeActionProvider":true,"codeLensProvider":{"resolveProvider":true},"documentFormattingProvider":true,"renameProvider":true,"foldingRangeProvider":true,"executeCommandProvider":{"commands":["deno.cache","deno.reloadImportRegistries"]},"workspace":{"workspaceFolders":{"supported":true,"changeNotifications":true}},"callHierarchyProvider":true,"semanticTokensProvider":{"legend":{"tokenTypes":["class","enum","interface","namespace","typeParameter","type","parameter","variable","enumMember","property","function","method"],"tokenModifiers":["declaration","static","async","readonly","defaultLibrary","local"]},"range":true,"full":true},"inlayHintProvider":true,"experimental":{"denoConfigTasks":true,"testingApi":true}},"serverInfo":{"name":"deno-language-server","version":"2.0.0 (release, x86_64-pc-windows-msvc)"}}
             * */
        }
        finally
        {
            lspProcess.Kill();
        }
    }

    static string FindPineExecutableFilePath()
    {
        /*
         * Navigate from current working directory to the first parent named "implement", then to "pine", then to "pine.exe"
         * Then find the pine executable file in "/pine/ ** /bin/*"
         * */

        var currentDirectory = Directory.GetCurrentDirectory();

        var implementDirectory = new DirectoryInfo(currentDirectory);

        while (implementDirectory.Name is not "implement")
        {
            implementDirectory =
                implementDirectory.Parent ?? throw new Exception("Could not find 'implement' directory");
        }

        var pineDirectoryPath = Path.Combine(implementDirectory.FullName, "pine");

        var pineDirectory =
            new FileStoreFromSystemIOFile(pineDirectoryPath);

        /*
         * The executable file name can differ depending on the platform, e.g. "pine.exe" on Windows, "pine" on Linux
         * */

        var allFiles =
            pineDirectory.ListFiles().ToImmutableArray();

        foreach (var fileSubPath in allFiles)
        {
            if (!fileSubPath.Contains("bin"))
                continue;

            var fileName = fileSubPath.Last();

            /*
             * The directory containing the executable file can also contain a file named "pine.pdb",
             * therefore, only accept the file if it has the name "pine" or "pine.exe"
             * */

            if (fileName is "pine" or "pine.exe")
                return Path.Combine(pineDirectoryPath, string.Join('/', fileSubPath));
        }

        throw new Exception("Could not find 'pine' executable");
    }

    public record TextEditTestCase(
        string OriginalText,
        IReadOnlyList<TextEdit> Edits,
        string ExpectedText);

    public record FormatDocumentTestCase(
        string OriginalText,
        string NewText,
        IReadOnlyList<TextEdit>? ExpectedEdits);

    [Fact]
    public void Apply_text_edits()
    {
        IReadOnlyList<TextEditTestCase> testCases =
            [
            new(
                OriginalText: "Hello World",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 0),
                            End: new Position(Line: 0, Character: 1)),
                        NewText: "h")
                ],
                ExpectedText: "hello World"),

            // Test case 2: Insert at middle of line
            new(
                OriginalText: "Hello World",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 5),
                            End: new Position(Line: 0, Character: 5)),
                        NewText: " Beautiful")
                ],
                ExpectedText: "Hello Beautiful World"),

            // Test case 3: Replacement at end of line
            new(
                OriginalText: "Hello World",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 6),
                            End: new Position(Line: 0, Character: 11)),
                        NewText: "Pine")
                ],
                ExpectedText: "Hello Pine"),

            // Test case 4: Multi-line text with edits
            new(
                OriginalText: "Line 1\nLine 2\nLine 3",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 1, Character: 5),
                            End: new Position(Line: 1, Character: 6)),
                        NewText: "Two")
                ],
                ExpectedText: "Line 1\nLine Two\nLine 3"),

            // Test case 5: Multi-line edit (spanning lines)
            new(
                OriginalText: "Line 1\nLine 2\nLine 3",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 4),
                            End: new Position(Line: 2, Character: 4)),
                        NewText: " X\nNew Line")
                ],
                ExpectedText: "Line X\nNew Line 3"),

            // Test case 6: Multiple edits in different order (should be applied correctly)
            new(
                OriginalText: "ABCDEF",
                Edits:
                [
                new TextEdit(
                    Range:
                    new Core.LanguageServerProtocol.Range(
                        Start: new Position(Line: 0, Character: 3),
                        End: new Position(Line: 0, Character: 3)),
                    NewText: "X"),
                new TextEdit(
                    Range:
                    new Core.LanguageServerProtocol.Range(
                        Start: new Position(Line: 0, Character: 0),
                        End: new Position(Line: 0, Character: 1)),
                    NewText: "Z")
                ],
                ExpectedText: "ZBCXDEF"),

            // Test case 7: Delete only (empty replacement)
            new(
                OriginalText: "Hello Beautiful World",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 5),
                            End: new Position(Line: 0, Character: 15)),
                        NewText: "")
                ],
                ExpectedText: "Hello World"),

            // Test case 8: Insert at start of document
            new(
                OriginalText: "World",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 0),
                            End: new Position(Line: 0, Character: 0)),
                        NewText: "Hello ")
                ],
                ExpectedText: "Hello World"),

            // Test case 9: Insert at end of document
            new(
                OriginalText: "Hello",
                Edits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 5),
                            End: new Position(Line: 0, Character: 5)),
                        NewText: " World")
                ],
                ExpectedText: "Hello World"),

            // Test case 10: No edits (empty list)
            new(
                OriginalText: "No changes",
                Edits: [],
                ExpectedText: "No changes")
            ];

        for (var testCaseIndex = 0; testCaseIndex < testCases.Count; testCaseIndex++)
        {
            var testCase = testCases[testCaseIndex];

            try
            {
                var result = ElmLanguageServer.ApplyTextEdits(testCase.OriginalText, testCase.Edits);

                result.Should().Be(testCase.ExpectedText);
            }
            catch (Exception ex)
            {
                throw new Exception(
                    "Failed in test case " + testCaseIndex + ":\n" + testCase.OriginalText,
                    innerException: ex);
            }
        }
    }

    [Fact]
    public void Computes_text_edits_for_format_document_request()
    {
        IReadOnlyList<FormatDocumentTestCase> testCases =
            [
            new(
                OriginalText: "line 1\nline 2\nline 3",
                NewText: "line 1\nline 2\nline 3",
                ExpectedEdits: []),

            new(
                OriginalText: "old line 1\nline 2\nline 3",
                NewText: "new line 1\nline 2\nline 3",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 0),
                            End: new Position(Line: 0, Character: 10)),
                        NewText: "new line 1")
                ]),

            new(
                OriginalText: "line 1\nold line 2\nline 3",
                NewText: "line 1\nnew line 2\nline 3",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 1, Character: 0),
                            End: new Position(Line: 1, Character: 10)),
                        NewText: "new line 2")
                ]),

            new(
                OriginalText: "line 1\nline 2\nold line 3",
                NewText: "line 1\nline 2\nnew line 3",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 2, Character: 0),
                            End: new Position(Line: 2, Character: 10)),
                        NewText: "new line 3")
                ]),

            new(
                OriginalText: "line 1\nold line 2\nold line 3\nline 4",
                NewText: "line 1\nnew line 2\nnew line 3\nline 4",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 1, Character: 0),
                            End: new Position(Line: 2, Character: 10)),
                        NewText: "new line 2\nnew line 3")
                ]),

            new(
                OriginalText: "old line 1\nold line 2",
                NewText: "new line 1\nnew line 2",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 0, Character: 0),
                            End: new Position(Line: 1, Character: 10)),
                        NewText: "new line 1\nnew line 2")
                ]),

            new(
                OriginalText: "line 1\nline 2",
                NewText: "line 1\nline 2\nline 3",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 1, Character: 6),
                            End: new Position(Line: 1, Character: 6)),
                        NewText: "\nline 3")
                ]),

            new(
                OriginalText: "line 1\nline 2\nline 3",
                NewText: "line 1\nline 2",
                ExpectedEdits:
                [
                    new TextEdit(
                        Range:
                        new Core.LanguageServerProtocol.Range(
                            Start: new Position(Line: 1, Character: 6),
                            End: new Position(Line: 2, Character: 6)),
                        NewText: "")
                ]),

            new(
                OriginalText:
                "dec_a = 11\n\n\n\ndecl_b = 13",
                NewText:
                "dec_a = 11\n\n\ndecl_b = 13",
                ExpectedEdits: null),

            new(
                OriginalText:
                "dec_a = 11\n\ndecl_b = 13",
                NewText:
                "dec_a = 11\n\n\ndecl_b = 13",
                ExpectedEdits: null),

            new(
                OriginalText:
                """
                decl =
                    func
                        [ 
                            argA
                        , argB
                        ]
                """,
                NewText:
                """
                decl =
                    func
                        [ argA
                        , argB
                        ]
                """,
                ExpectedEdits: null
                ),
            ];

        for (var testCaseIndex = 0; testCaseIndex < testCases.Count; testCaseIndex++)
        {
            var testCase = testCases[testCaseIndex];

            try
            {
                var actualEdits =
                    ElmLanguageServer.ComputeTextEditsForDocumentFormat(
                        testCase.OriginalText,
                        testCase.NewText);

                Console.WriteLine(
                    "Derived " + actualEdits.Count + " edits:\n" +
                    string.Join('\n', actualEdits.Select(e => JsonSerializer.Serialize(e))));

                for (var editIndex = 0; editIndex < actualEdits.Count; editIndex++)
                {
                    var edit = actualEdits[editIndex];

                    edit.Range.Start.Line.Should().BeGreaterThanOrEqualTo(0);
                    edit.Range.Start.Character.Should().BeGreaterThanOrEqualTo(0);
                    edit.Range.End.Line.Should().BeGreaterThanOrEqualTo(0);
                    edit.Range.End.Character.Should().BeGreaterThanOrEqualTo(0);

                    // Ensure the end position is after the start position
                    edit.Range.End.Line.Should().BeGreaterThanOrEqualTo(edit.Range.Start.Line);

                    if (edit.Range.End.Line == edit.Range.Start.Line)
                    {
                        edit.Range.End.Character.Should().BeGreaterThanOrEqualTo(edit.Range.Start.Character);
                    }
                }

                var resultingText =
                    ElmLanguageServer.ApplyTextEdits(testCase.OriginalText, actualEdits);

                resultingText.Should().Be(testCase.NewText);

                // For most test cases, also verify the exact edit format
                // (Skip exact format verification for cases that might have multiple valid representations)
                if (testCase.ExpectedEdits is { } expectedEdits)
                {
                    actualEdits.Should().BeEquivalentTo(expectedEdits);
                }
            }
            catch (Exception ex)
            {
                throw new Exception(
                    "Failed in test case " + testCaseIndex + ":\n" +
                    "Original: " + testCase.OriginalText + "\n" +
                    "New: " + testCase.NewText,
                    innerException: ex);
            }
        }
    }

    [Fact]
    public void TextDocument_formatting_returns_minimal_edits()
    {
        // Test that the actual document formatting process now returns multiple edits instead of single whole-document replacement

        var originalContent =
            "function hello() {\n  console.log(  'hello'  );\n}\n\nfunction goodbye() {\n  console.log('goodbye');\n}";

        var formattedContent =
            "function hello() {\n  console.log('hello');\n}\n\nfunction goodbye() {\n  console.log('goodbye');\n}";

        var edits = ElmLanguageServer.ComputeTextEditsForDocumentFormat(originalContent, formattedContent);

        // Should return a minimal edit for just the changed line, not a whole document replacement
        edits.Count.Should().BeGreaterThanOrEqualTo(1);

        // The edit should not span the entire document (old behavior would replace everything)
        var firstEdit = edits[0];

        var isWholeDocumentReplacement =
            firstEdit.Range.Start.Line is 0 &&
            firstEdit.Range.Start.Character is 0 &&
            firstEdit.Range.End.Line >= Core.Elm.Syntax.ElmModule.ModuleLines(originalContent).Count();

        isWholeDocumentReplacement.Should().BeFalse(
            "formatting should return minimal edits, not whole document replacement");

        // Verify the result is correct
        var result = ElmLanguageServer.ApplyTextEdits(originalContent, edits);
        result.Should().Be(formattedContent);
    }

    [Fact]
    public void ComputeSyntaxErrorDiagnostics_returns_empty_for_valid_module()
    {
        var content =
            "module Test exposing (..)\n\n\nalfa =\n    \"a\"\n";

        var diagnostics = ElmLanguageServer.ComputeSyntaxErrorDiagnostics(content);

        diagnostics.Should().BeEmpty();
    }

    [Fact]
    public void ComputeSyntaxErrorDiagnostics_reports_error_for_incomplete_declaration()
    {
        // 'beta = ?' is an incomplete declaration in an otherwise formattable module.
        var content =
            "module Test_A exposing (..)\n\n\nalfa =\n    \"a\"\n\nbeta = ?\n\n\ngamma =\n    [ 1, 2, 3 ]\n";

        var diagnostics = ElmLanguageServer.ComputeSyntaxErrorDiagnostics(content);

        diagnostics.Should().HaveCount(1);

        var diagnostic = diagnostics[0];

        diagnostic.Severity.Should().Be(DiagnosticSeverity.Error);
        diagnostic.Source.Should().Be("elm syntax");
        diagnostic.Message.Should().Be("Unexpected syntax at this location.");

        // The parser reports 1-based row/column; LSP positions are 0-based.
        // The error is on the 'beta' line (row 7 -> line 6) at the '?' token (column 8 -> char 7).
        diagnostic.Range.Start.Line.Should().Be(6);
        diagnostic.Range.Start.Character.Should().Be(7);
        diagnostic.Range.End.Should().Be(diagnostic.Range.Start);
    }

    [Fact]
    public void ComputeSyntaxErrorDiagnostics_reports_fatal_primary_region()
    {
        var diagnostics = ElmLanguageServer.ComputeSyntaxErrorDiagnostics("\n{- unclosed\n");
        var diagnostic = diagnostics.Should().ContainSingle().Subject;

        diagnostic.Range.Start.Should().Be(new Position(1, 0));
        diagnostic.Range.End.Should().Be(new Position(1, 2));
        diagnostic.Severity.Should().Be(DiagnosticSeverity.Error);
        diagnostic.Source.Should().Be("elm syntax");
        diagnostic.Message.Should().StartWith("I cannot find the end of this multi-line comment:");
        diagnostic.Message.Should().Contain("Add a -} somewhere after this to end the comment.");
    }
}
