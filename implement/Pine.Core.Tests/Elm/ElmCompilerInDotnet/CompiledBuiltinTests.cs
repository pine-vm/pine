using AwesomeAssertions;
using Pine.Core.Bundle;
using Pine.Core.Encodings;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet;

public class CompiledBuiltinTests
{
    [Theory]
    [InlineData("Pine_kernel", "int_is_sorted_asc")]
    [InlineData("Pine_builtin", "int_is_sorted_asc")]
    [InlineData("Pine_kernel", "negate")]
    [InlineData("Pine_builtin", "negate")]
    [InlineData("Pine_builtin", "unknown_function")]
    public void Unknown_builtin_is_a_compilation_error(string module, string name)
    {
        var source = $"module Test exposing (test)\n\ntest value = {module}.{name} value";

        Action compile = () => ElmCompilerTestHelper.CompileElmModules([source], disableInlining: false);

        compile.Should().Throw<Exception>().WithMessage($"*Unknown Pine builtin*{name}*");
    }

    [Fact]
    public void Prebuilt_environments_use_supported_builtins()
    {
        // A source-only build can run without a prebuilt resource.
        var assembly = typeof(BundledDeclarations).Assembly;

        if (Array.Exists(
            assembly.GetManifestResourceNames(),
            name => name.EndsWith("reused-pine-values-and-builds.gzip", StringComparison.Ordinal)))
        {
            var bundle = BundledDeclarations.LoadFromEmbedded(assembly);
            bundle.Should().NotBeNull();
            AssertSupportedBuiltins(bundle!.EmbeddedDeclarations.Values);
        }
    }

    // Only for controlled compiler fixtures. Inspect values inside literals too:
    // the recursive program passed to Eval often lives in a literal.
    internal static void AssertSupportedBuiltins(IEnumerable<PineValue> roots)
    {
        var builtin = StringEncoding.ValueFromString("Builtin");
        var sorted = StringEncoding.ValueFromString("int_is_sorted_asc");
        var negate = StringEncoding.ValueFromString("negate");
        var pending = new Stack<PineValue>(roots);
        var visited = new HashSet<PineValue>();

        while (pending.TryPop(out var value))
        {
            if (value is not PineValue.ListValue list || !visited.Add(value))
                continue;

            if (list.Items.Span is [var tag, var name, _] && tag == builtin)
                name.Should().NotBe(sorted).And.NotBe(negate);

            foreach (var item in list.Items.Span)
                pending.Push(item);
        }
    }
}
