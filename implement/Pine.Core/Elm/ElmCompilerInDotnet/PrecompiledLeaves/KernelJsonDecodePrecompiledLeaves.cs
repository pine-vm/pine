using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Elm.Syntax.Interpreter;
using Pine.Core.Encodings;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Elm.ElmCompilerInDotnet.PrecompiledLeaves;

/// <summary>
/// Precompiled leaves for recursive functions in the kernel <c>Json.Decode</c> module.
/// </summary>
public static class KernelJsonDecodePrecompiledLeaves
{
    internal static DeclQualifiedName SourceDeclaration { get; } =
        DeclQualifiedName.Create(["Json", "Decode"], "parseValue");

    /// <summary>
    /// Pine value key for the precompiled <c>Json.Decode.parseValue</c> leaf.
    /// </summary>
    public static PineValue ParseValueLeafKey => s_parseValueLeafInfo.Value.leafKey;

    private static readonly Lazy<(PineValue leafKey, PineValue envFunctionsValue)> s_parseValueLeafInfo =
        new(BuildParseValueLeafInfo);

    private static (PineValue leafKey, PineValue envFunctionsValue) BuildParseValueLeafInfo()
    {
        var kernelModulesTree = BundledFiles.ElmKernelModulesDefault.Value;

        var compiledEnv =
            ElmCompiler.CompileInteractiveEnvironment(
                kernelModulesTree,
                rootDeclarations: [SourceDeclaration])
            .Map(result => result.compiledEnvValue)
            .Extract(
                error => throw new Exception(
                    "Failed compiling kernel Json.Decode module to derive leaf info: " + error));

        var parsedEnv =
            ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiledEnv)
            .Extract(
                error => throw new Exception(
                    "Failed parsing kernel Json.Decode module to derive leaf info: " + error));

        var jsonDecodeModule =
            parsedEnv.Modules
            .First(module => module.moduleName is "Json.Decode")
            .moduleContent;

        var record =
            FunctionRecord.ParseFunctionRecordTagged(
                jsonDecodeModule.FunctionDeclarations["parseValue"],
                new PineVMParseCache())
            .Extract(
                error => throw new Exception(
                    "Failed parsing Json.Decode.parseValue function record to derive leaf info: " + error));

        return
            (ExpressionEncoding.EncodeExpressionAsValue(record.InnerFunction),
            PineValue.List([.. record.EnvFunctions.ToArray()]));
    }

    /// <summary>
    /// Executes <c>Json.Decode.parseValue</c> directly, or returns <c>null</c> for an unexpected environment.
    /// </summary>
    public static PineValueInProcess? ParseValueLeafDelegate(PineValueInProcess environment)
    {
        if (!PineValueInProcess.AreEqual(
            environment.GetElementAt(0),
            s_parseValueLeafInfo.Value.envFunctionsValue))
        {
            return null;
        }

        return
            ElmSyntaxInterpreter.JsonDecodeParseValue(
                environment.ValueFromPathOrEmptyList([1]),
                environment.ValueFromPathOrEmptyList([2]));
    }

    /// <summary>
    /// Default precompiled-leaves dictionary contributed by the kernel <c>Json.Decode</c> module.
    /// </summary>
    public static IReadOnlyDictionary<PineValue, PrecompiledLeaf> DefaultLeaves =>
        s_defaultLeaves.Value;

    private static readonly Lazy<IReadOnlyDictionary<PineValue, PrecompiledLeaf>> s_defaultLeaves =
        new(
            () =>
            ImmutableDictionary<PineValue, PrecompiledLeaf>.Empty
            .Add(ParseValueLeafKey, ParseValueLeafDelegate));
}
