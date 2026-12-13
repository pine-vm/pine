Pine is the cross-platform Elm runtime environment.
It's built on .NET and runs on Linux, Windows, and macOS.

+ Pine supports building and running Elm programs natively on .NET without JavaScript.
+ The Elm compilation interfaces support the customization of code generation at build time.
+ Pine comes bundled with a web server and database management system for building full-stack web applications.

## Persisting sequential IR

`StackInstructionTraceRenderer` supports inspection and lossless persistence through the same
instruction and literal rendering functions:

```csharp
var rendered = StackInstructionTraceRenderer.RenderStackFrameInstructions(
    frame, StackInstructionTraceRenderer.RenderingOptions.Persistence);

// Store rendered.Text and rendered.ObservedValues separately.
// The dictionary keys are full, lowercase canonical Pine value SHA256 hashes.
var restored = StackInstructionTextFormat.ParseStackFrameInstructions(
    rendered.Text, hash => rendered.ObservedValues.GetValueOrDefault(hash));
```

Use `RenderInstructions` and `ParseInstructions` for a bare instruction sequence, including
an empty sequence. Passing `new RenderingOptions()` selects compact inspection output;
`HashHexLength` configures inspection reference lengths. Persistence always uses 64 hex digits.
The existing string-returning rendering overloads remain available.

The `pine-ir 2` format replaces version 1; regenerate older caches. It retains addressed instruction listings, blob lengths and bounded
content summaries, list sizes, switch cases, absolute jump destinations, and incoming-jump
annotations. Persistence uses named operands to distinguish every optional instruction field.
`In` and `Out` list frame-relative indices in source and destination order.
`Work` (default 1) and `Builds` (default 0) preserve accounting across fusion.
Compiler-only fragments such as `Local_Get` or `Push_Literal` are not persistable.
Values fall back to canonical SHA256 references, and expressions reference their canonically
encoded values. Even simple blob literals carry full references in persistence mode, preserving
noncanonical encodings exactly. Large integer operands, slot-index lists, list prefixes,
switch tables, and incoming-jump annotations use value references instead of unbounded inline text.

Frame sections preserve parameter paths, environment constraints (including null versus empty),
allocated `Slots`, entry and cross-block `Bindings`, diagnostic `LogicalSlots`,
and shared or cyclic links. Invocation metadata preserves both the expression
and its original encoded value. Referenced metadata values encode parameter paths as lists of
integer lists, constraints as lists of `[path, value]` pairs, and complete template plans as
lists with a postordered recipe-node table. Recipe references preserve DAG sharing without
expanding shared subtrees. These encodings are part of the text format's version.

The loader requests concrete referenced values through its delegate and verifies their hashes.
Redundant inspection summaries and absolute destinations are ignored. Invalid syntax, missing
or mismatched values, and malformed metadata raise `FormatException`; storage-delegate failures
propagate unchanged. Full frame loading checks operand counts, slot bounds, jump targets and
contiguous return ranges. Bare sequences do not carry a frame contract.
These APIs perform no file I/O and do not yet enable a persisted compilation cache in PineVM.

## SSH

`Pine.Core.IO.SshConnection` connects with password authentication and verifies
an independently trusted SHA-256 fingerprint before authenticating. Reuse a
connection for multiple commands, disposing each command and then the connection.

```csharp
using var connection = await SshConnection.ConnectAsync(host, user, password, trustedFingerprint);
using var command = connection.StartCommand("cat", commandTimeout: TimeSpan.FromSeconds(30));

var copy = command.StandardOutput.CopyToAsync(output);
var errors = command.StandardError.CopyToAsync(errorOutput);

using (var stdin = command.OpenStandardInput())
    await input.CopyToAsync(stdin);

await Task.WhenAll(copy, errors);
var status = await command.WaitForExitAsync();
```

Disposing stdin signals EOF while leaving the output streams open. The
remote login shell interprets the command text. Cancellation and timeouts
request termination; they do not prove that the remote command stopped.

## Resources

+ Website: <https://pine.build>
+ Source repository: <https://github.com/pine-vm/pine>
+ Issue tracker: <https://github.com/pine-vm/pine/issues>
+ Community dicsussions: <https://github.com/pine-vm/pine/discussions>
