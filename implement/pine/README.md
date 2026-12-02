Pine is the cross-platform Elm runtime environment.
It's built on .NET and runs on Linux, Windows, and macOS.

## Local storage

| Platform | Rebuildable cache | Local state |
| --- | --- | --- |
| Linux | `$XDG_CACHE_HOME/pine`, default `~/.cache/pine` | `$XDG_STATE_HOME/pine`, default `~/.local/state/pine` |
| macOS | `~/Library/Caches/Pine` | `~/Library/Application Support/Pine` |
| Windows | `%LOCALAPPDATA%\pine\.cache` | `%LOCALAPPDATA%\pine` |

On Linux, empty or relative XDG paths use the defaults.

## Resources

+ Website: <https://pine.build>
+ Source repository: <https://github.com/pine-vm/pine>
+ Issue tracker: <https://github.com/pine-vm/pine/issues>
+ Community dicsussions: <https://github.com/pine-vm/pine/discussions>
