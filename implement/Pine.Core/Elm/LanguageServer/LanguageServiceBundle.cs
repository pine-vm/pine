using Pine.Core.Addressing;
using Pine.Core.CodeAnalysis;
using Pine.Core.DotNet;
using Pine.Core.Encodings;
using Pine.Core.Optimization;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using Pine.Core.Runtime.IntermediateVM;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.Loader;

namespace Pine.Core.Elm.LanguageServer;

/// <summary>Builds and loads the fixed production language-service representation.</summary>
public sealed class LanguageServiceBundle
{
    private const string Prefix = "language-service/v1/";

    private const string LeafNamespace = "Pine.Generated.LanguageService";

    private const string DispatchMethod = "Invoke";

    private static readonly (DeclQualifiedName Declaration, string? LeafClass, bool AlwaysCache)[] s_targets =
        [
            (DeclQualifiedName.Create(["ElmSyntax", "Concrete", "Parser", "FromString"], "parseFile"), null, true),
            (DeclQualifiedName.Create(["ElmSyntax", "Concrete", "Parser", "FromString"], "parseChunk"),
            "ParseChunk",
            true),
            (DeclQualifiedName.Create(["ElmSyntax", "Concrete", "Parser", "FromString"], "parseImportChunk"),
            "ParseImportChunk",
            false),
            (DeclQualifiedName.Create(["ElmSyntax", "Abstract", "ConvertFromConcrete"], "fromFile"), null, true),
            (DeclQualifiedName.Create(["ElmSyntax", "Abstract", "ConvertFromConcrete"], "fromDeclaration"),
            "FromDeclaration",
            true)
        ];

    internal static IEnumerable<DeclQualifiedName> CompilationRoots => s_targets.Select(target => target.Declaration);

    private static readonly Lazy<LanguageServiceBundle> s_bundled = new(LoadEmbedded);

    /// <summary>The language service built into the release artifact.</summary>
    public static LanguageServiceBundle Embedded => s_bundled.Value;

    /// <summary>The compiled Elm environment used by the production language server.</summary>
    public PineValue Environment { get; }

    /// <summary>The fixed cache-admission exceptions to the normal VM work thresholds.</summary>
    public InvocationCacheConfiguration CacheConfiguration { get; }

    /// <summary>Compiled syntax workers, keyed by their Pine expression encoding.</summary>
    public IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf> Leaves { get; }

    private LanguageServiceBundle(
        PineValue environment,
        InvocationCacheConfiguration cacheConfiguration,
        IReadOnlyDictionary<PineValue, CancellablePrecompiledLeaf> leaves)
    {
        Environment = environment;
        CacheConfiguration = cacheConfiguration;
        Leaves = leaves;
    }

    /// <summary>Builds the environment, cache targets, and native leaves for the release bundle.</summary>
    public static IReadOnlyDictionary<string, PineValue> Build(Action<string>? log = null)
    {
        var sourceTree = LanguageServiceCompilation.BuildLanguageServiceSourceTree();

        var environment =
            LanguageServiceCompilation.CompileLanguageServiceEnv(sourceTree, cache: null, log)
            .Extract(error => throw new InvalidOperationException(error));

        var result = new Dictionary<string, PineValue> { [Prefix + "environment"] = environment };
        var parseCache = new PineVMParseCache();
        var hashCache = new ConcurrentPineValueHashCache();

        var naming =
            PineCSharpMethodNaming.Default(hashCache) with { GetDispatchMethodName = static _ => DispatchMethod };

        var leaves = new List<PineCSharpCompilation>();

        foreach (var (root, leafClass, _) in s_targets)
        {
            var (_, function) =
                ElmInteractiveEnvironment.ParseFunctionFromElmModule(
                    environment,
                    string.Join('.', root.Namespaces),
                    root.DeclName,
                    parseCache)
                .Extract(error => throw new InvalidOperationException(error));

            result.Add(Prefix + root.FullName, ExpressionEncoding.EncodeExpressionAsValue(function.InnerFunction));

            if (leafClass is null)
                continue;

            log?.Invoke("Compiling language service leaf " + root.FullName);

            var constraint =
                PineValueClass.Create(
                    [new KeyValuePair<IReadOnlyList<int>, PineValue>([0], PineValue.List(function.EnvFunctions))]);

            var compilation =
                PineCSharpCompiler.Compile(
                    naming,
                    function.InnerFunction,
                    [constraint],
                    new(
                        IncludeGenericEntry: false,
                        ClassName: leafClass,
                        LiteralsClassName: leafClass + "Literals",
                        ContainerNamespace: LeafNamespace,
                        GuardExecutionStack: true),
                    parseCache: parseCache,
                    canonicalHashCache: hashCache)
                .Extract(error => throw new InvalidOperationException(root.FullName + ": " + error.Describe()));

            leaves.Add(compilation);
        }

        result.Add(
            Prefix + "leaves",
            PineValue.Blob(
                PineCSharpAssembly.Emit("Pine.Generated.LanguageService", leaves)
                .Extract(errors => throw new InvalidOperationException(string.Join("\n", errors)))));

        return result;
    }

    private static LanguageServiceBundle LoadEmbedded()
    {
        var declarations = ReusedInstances.Instance.BundledDeclarations?.EmbeddedDeclarations;

        PineValue Get(string name) =>
            declarations?.TryGetValue(Prefix + name, out var value) is true
            ?
            value
            :
            throw new InvalidDataException(
                "Missing bundled language service artifact '" + name +
                "'. Run implement/prebuild before building Pine.");

        var environment = Get("environment");

        var targets =
            s_targets.Select(target => (Key: Get(target.Declaration.FullName), target.LeafClass, target.AlwaysCache))
            .ToArray();

        if (Get("leaves") is not PineValue.BlobValue image)
            throw new InvalidDataException("Invalid bundled language service assembly.");

        using var stream = new MemoryStream(image.Bytes.ToArray(), writable: false);
        var assembly = AssemblyLoadContext.Default.LoadFromStream(stream);

        var leaves = new Dictionary<PineValue, CancellablePrecompiledLeaf>();

        foreach (var (key, leafClass, _) in targets)
        {
            if (leafClass is null)
                continue;

            var method =
                assembly.GetType(LeafNamespace + "." + leafClass, throwOnError: true)!
                .GetMethod(DispatchMethod, BindingFlags.Public | BindingFlags.Static)
                ?? throw new MissingMethodException(leafClass, DispatchMethod);

            var invoke = method.CreateDelegate<CancellablePrecompiledLeaf>();

            leaves.Add(
                key,
                (input, token) =>
                {
                    try
                    {
                        return invoke(input, token);
                    }
                    catch (InsufficientExecutionStackException)
                    {
                        // Deep syntax can still run on the VM's explicit stack.
                        return null;
                    }
                });
        }

        return
            new(
                environment,
                InvocationCacheConfiguration.Default with
                {
                    AlwaysCacheExpressions =
                    [
                    .. targets.Where(target => target.AlwaysCache).Select(target => target.Key)
                    ]
                },
                leaves.ToFrozenDictionary());
    }
}
