using AwesomeAssertions;
using Pine.Core.IO;
using System;
using System.IO;
using System.Runtime.InteropServices;
using Xunit;

namespace Pine.Core.Tests.IO;

public class PineStoragePathsTests
{
    [Theory]
    [InlineData(null)]
    [InlineData("")]
    [InlineData("relative")]
    public void Linux_storage_resolves_independent_XDG_roots(string? stateOverride)
    {
        var home = Path.Combine(Path.GetTempPath(), "home");
        var cache = Path.Combine(Path.GetTempPath(), "cache");

        string? Variable(string name) =>
            name switch
            {
                "XDG_CACHE_HOME" => cache,
                "XDG_STATE_HOME" => stateOverride,

                _ =>
                null
            };

        Filesystem.ResolvePineDirectory(OSPlatform.Linux, cache: true, Variable, _ => home)
            .Should().Be(Path.Combine(cache, "pine"));

        Filesystem.ResolvePineDirectory(OSPlatform.Linux, cache: false, Variable, _ => home)
            .Should().Be(Path.Combine(home, ".local", "state", "pine"));

        var state = Path.Combine(Path.GetTempPath(), "state");

        Filesystem.ResolvePineDirectory(
            OSPlatform.Linux,
            cache: false,
            name => name == "XDG_STATE_HOME" ? state : null,
            _ => throw new InvalidOperationException("The state override does not need a home directory."))
            .Should().Be(Path.Combine(state, "pine"));

        Filesystem.ResolvePineDirectory(OSPlatform.Linux, cache: true, _ => "", _ => home)
            .Should().Be(Path.Combine(home, ".cache", "pine"));
    }

    [Fact]
    public void macOS_and_Windows_storage_use_native_directories()
    {
        var home = Path.Combine(Path.GetTempPath(), "home");
        var local = Path.Combine(home, "AppData", "Local");
        string Variable(string name) => name == "HOME" ? home : Path.Combine(home, "override");

        Filesystem.ResolvePineDirectory(OSPlatform.OSX, cache: true, Variable, _ => "")
            .Should().Be(Path.Combine(home, "Library", "Caches", "Pine"));

        Filesystem.ResolvePineDirectory(OSPlatform.OSX, cache: false, Variable, _ => "")
            .Should().Be(Path.Combine(home, "Library", "Application Support", "Pine"));

        Filesystem.ResolvePineDirectory(OSPlatform.Windows, cache: true, Variable, Folder)
            .Should().Be(Path.Combine(local, "pine", ".cache"));

        Filesystem.ResolvePineDirectory(OSPlatform.Windows, cache: false, Variable, Folder)
            .Should().Be(Path.Combine(local, "pine"));

        string Folder(Environment.SpecialFolder folder) =>
            folder is Environment.SpecialFolder.LocalApplicationData ? local : "";
    }
}
