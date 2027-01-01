using Pine.Core.Bundle;
using Pine.Core.Elm.LanguageServer;
using Pine.Core.Files;
using Pine.Core.Optimization;
using Pine.Core.PineLanguage;
using Pine.Elm019;
using System;
using System.Collections.Generic;
using System.Linq;

namespace prebuild;

public class Program
{
    public const string DestinationDirectory = "./Pine.Core/";

    public static void Main()
    {
        Console.WriteLine(
            "Current working directory: " + Environment.CurrentDirectory);

        var precompiledLeafValues =
            Pine.Core.IntermediateVM.SetupVM.BuildDefaultPrecompiledLeafValues();

        var languageService = LanguageServiceBundle.Build(Console.WriteLine);
        Console.WriteLine("Compiling the Elm-to-JavaScript compiler environment.");
        var elmMake = ElmMakeCompiler.BuildVmBundleDeclaration();

        var fromFreshBuild =
            ReusedInstances.BuildPineListValueReusedInstances(
                ReusedInstances.ExpressionsSource(),
                additionalRoots: precompiledLeafValues.Values);

        var namedReusedValues =
            ReusedInstances.PrebuildListEntries(fromFreshBuild)
            .Concat(precompiledLeafValues)
            .Concat(languageService)
            .Append(elmMake)
            .ToDictionary();

        BundledDeclarations.CompressAndWriteBundleFile(
            compiledEnvironments: new Dictionary<FileTree, PineValue>(),
            otherReusedValues: namedReusedValues,
            destinationDirectory: DestinationDirectory);
    }
}
