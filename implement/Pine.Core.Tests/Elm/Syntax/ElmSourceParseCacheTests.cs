using AwesomeAssertions;
using Pine.Core.Elm.Syntax;
using Pine.Core.Functional;
using System.Linq;
using System.Text;
using System.Threading.Tasks;
using Xunit;

namespace Pine.Core.Tests.Elm.Syntax;

public class ElmSourceParseCacheTests
{
    [Fact]
    public async Task ElmSourceParseCache_SharesConcurrentExactContentAcrossBuffers()
    {
        var cache = new ElmSourceParseCache();
        const string source = "module A exposing (value)\n\nvalue = \"café\"\n";
        var start = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);

        var tasks =
            Enumerable.Range(0, 8).Select(
                async _ =>
                {
                    await start.Task;
                    return cache.Parse(Encoding.UTF8.GetBytes(source));
                }).ToArray();

        start.SetResult();
        var results = await Task.WhenAll(tasks);

        results[0].IsOkOrNull().Should().NotBeNull();
        results.Should().AllSatisfy(result => result.Should().BeSameAs(results[0]));
        cache.Parse(source).Should().BeSameAs(results[0]);

        var edited = source + "-- edit\n";
        var editedResult = cache.Parse(edited);
        editedResult.Should().NotBeSameAs(results[0]);
        cache.Parse(Encoding.UTF8.GetBytes(edited)).Should().BeSameAs(editedResult);
    }

    [Fact]
    public void ElmSourceParseCache_DoesNotAliasEditorTextThatRequiresReplacementEncoding()
    {
        var cache = new ElmSourceParseCache();
        const string Source = "module A exposing (..)\n\nvalue = 1\n-- \uD800\n";
        var replaced = cache.Parse(Encoding.UTF8.GetBytes(Source));

        var parsed = cache.Parse(Source).IsOkOrNull();
        parsed.Should().NotBeNull();
        parsed!.Comments.Should().ContainSingle().Which.Value.Should().Be("-- \uD800");
        cache.Parse(Source).Should().NotBeSameAs(replaced);
    }

    [Fact]
    public void ElmSourceParseCache_EvictsLeastRecentlyUsedContentAndRetainsErrors()
    {
        var cache = new ElmSourceParseCache(sourceByteBudget: 8192);
        var invalid = Encoding.UTF8.GetBytes("not a module");
        var b = Encoding.UTF8.GetBytes("module B exposing (..)\n\nb = 2\n");
        var c = Encoding.UTF8.GetBytes("module C exposing (..)\n\nc = 3\n");

        var error = cache.Parse(invalid);
        error.IsErrOrNullable().Should().NotBeNull();
        var parsedB = cache.Parse(b);
        cache.Parse(invalid).Should().BeSameAs(error);
        cache.Parse(c);
        cache.Parse(invalid).Should().BeSameAs(error);
        cache.Parse(b).Should().NotBeSameAs(parsedB);
    }
}
