using Pine.Core.Elm.Syntax;
using Pine.Core.Files;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>Only specialize functions whose implementation comes from the bundled kernel module.</summary>
internal sealed class BundledModule(string name)
{
    private readonly Lazy<Syntax.Concrete.File> _syntax =
        new(
            () =>
            {
                var file =
                    ElmInElm.BundledFiles.ElmKernelModulesDefault.Value.GetNodeAtPath([name + ".elm"]) as
                    FileTree.FileNode ??
                    throw new InvalidOperationException($"Missing the bundled {name} module.");

                return
                    ElmSyntaxParser.ParseModuleText(Encoding.UTF8.GetString(file.Bytes.Span))
                    .Extract(error => throw new InvalidOperationException($"Invalid bundled {name} module: " + error));
            });

    internal bool Matches(
        string module,
        FileTree sources,
        IReadOnlyDictionary<string, string> paths,
        bool includeBundledKernelModules,
        IReadOnlyDictionary<string, Syntax.Concrete.File>? parsedSources)
    {
        if (!paths.TryGetValue(module, out var path))
            return false;

        // Package resolution may rewrite the module header. Verify the syntax the compiler
        // will consume, not the rewritten source bytes, in that case.
        if (parsedSources?.TryGetValue(module, out var supplied) is true)
        {
            return
                supplied.Declarations.SequenceEqual(_syntax.Value.Declarations) &&
                supplied.Imports.SequenceEqual(_syntax.Value.Imports);
        }

        var bundled = ElmInElm.BundledFiles.ElmKernelModulesDefault.Value;
        var segments = path.Split('/');

        var actual =
            (includeBundledKernelModules ? bundled.GetNodeAtPath(segments) : null) ?? sources.GetNodeAtPath(segments);

        return
            actual is FileTree.FileNode file &&
            bundled.GetNodeAtPath([name + ".elm"]) is FileTree.FileNode standard &&
            file.Bytes.Span.SequenceEqual(standard.Bytes.Span);
    }
}
