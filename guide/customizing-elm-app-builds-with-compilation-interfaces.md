# Customizing Elm App Builds with Compilation Interfaces

The compilation interfaces enable customization and extension of how an Elm app or test program is built and composed.

But why customize the build process in the first place? For example, these customizations enable us to:

+ Pass a JSON file or other test fixture into a test suite.
+ Bundle an application with resources like images or audio files into a single HTML file, making it easier to distribute the app.

There are dedicated Elm compilation interfaces for various kinds of data sources and transformations:

+ Generate JSON encoders/decoders to/from Elm values -> `GenerateJsonConverters` module
+ Integrate and read source files of any type -> `SourceFiles` module
+ Build JavaScript or HTML with Pine’s Elm compiler -> `ElmMake` module.
+ Integrate files from other sources into the compilation and build process.

### `CompilationInterface.GenerateJsonConverters` Module

The `GenerateJsonConverters` module provides automatically generated JSON encoders and decoders for Elm types.

Adding a declaration in this module instructs the compiler to generate a JSON encoder or decoder.

This automation is often used when building full-stack applications in Elm: JSON offers a way to serialize Elm values to enable exchanging them between the backend and the frontend. Using this compilation interface means we can delegate the writing of the JSON encoders and decoders for these messages to the machine.

In this module, we can freely choose the names for declarations, as we only need type annotations to tell the compiler what we want to have generated.

To encode to JSON, add a function which takes the Elm type to serialize as parameter and returns a `Json.Encode.Value`:

```Elm
jsonEncodeMessageToClient : FrontendBackendInterface.MessageToClient -> Json.Encode.Value
jsonEncodeMessageToClient =
    always (Json.Encode.string "The compiler replaces this declaration.")
```

To get a JSON decoder, add a declaration for an instance of `Json.Decode.Decoder`:

```Elm
jsonDecodeMessageToClient : Json.Decode.Decoder FrontendBackendInterface.MessageToClient
jsonDecodeMessageToClient =
    Json.Decode.fail "The compiler replaces this declaration."
```

As the examples above show, we keep a placeholder value in each declaration with a matching type. Using this form in the source code means the interface Elm module syntax remains compatible with type-checking tools. The insertion of the actual implementation happens automatically under the hood every time we build the app.

In the example above, we use a type declared in another module.
We are free to distribute the type declarations over any number of modules. The parser follows imports to recursively collect the graph of type declarations until it reaches atomic Elm types at the leaves.

### `CompilationInterface.SourceFiles` Module

The `SourceFiles` module provides access to the source files, regardless of file type or other usage.

In addition to individual files, this module also supports reading whole directories.

Adding a declaration to this module lets us pick a source file and read its contents. The compilation step for this module happens before the one for the `ElmMake` module. Therefore, the values of embedded source files are available for both frontend and backend apps.

`SourceFiles` and `ElmMake` replace the placeholder expression, leaving module documentation, type annotations, and declaration headers intact.

```Elm
module CompilationInterface.SourceFiles exposing (..)


type FileTreeNode blobStructure
    = BlobNode blobStructure
    | TreeNode (List ( String, FileTreeNode blobStructure ))


file_tree____static : FileTreeNode { base64 : String }
file_tree____static =
    TreeNode []


file____src_Backend_VolatileProcess_csx : { utf8 : String }
file____src_Backend_VolatileProcess_csx =
    { utf8 = "The compiler replaces this declaration." }


file_tree____elm_core_modules_implicit_import : FileTreeNode { utf8 : String }
file_tree____elm_core_modules_implicit_import =
    BlobNode { utf8 = "The compiler replaces this declaration." }


file_tree____elm_core_modules_explicit_import : FileTreeNode { utf8 : String }
file_tree____elm_core_modules_explicit_import =
    BlobNode { utf8 = "The compiler replaces this declaration." }
```

To map the source file path to a name in this module, replace any non-alphanumeric character with an underscore. The directory separator (a slash or backslash on many operating systems) also becomes an underscore. Here are some examples:

| file path                         | Name in the Elm module                    |
| --------------------------------  | --------------------------                |
| `README.md`                       | `file____README_md`                       |
| `static/README.md`                | `file____static_README_md`                |
| `static/chat.message-added.0.mp3` | `file____static_chat_message_added_0_mp3` |

The compilation will fail if this module contains a name that matches more than one or none of the source files.

Using the record type on a function declaration, we can choose from the encodings `bytes`, `base64` and `utf8`.

For some examples of typical usages, see <https://github.com/pine-vm/pine/blob/c764a804d90f1fa1002e1690b04487f7c06f765e/implement/example-apps/elm-editor/src/CompilationInterface/SourceFiles.elm>

In the example module linked above, we use this interface to get the contents of various files in the app code directory. Some of these files are used in the front end, and some are used in the back end.

### `CompilationInterface.ElmMake` Module

Pine builds HTML and JavaScript in-process with its Elm compiler. Run either command from the directory containing `elm.json` to build a frontend directly.

```sh
pine elm make src/Frontend/Main.elm --output=frontend.html
pine elm make src/Frontend/Main.elm --optimize --output=frontend.js
```

To embed the same output in another Elm program, declare it in `CompilationInterface.ElmMake`. Pine replaces each placeholder expression with the requested output when you build the app. For remote deployments, the receiving server runs the build.
When `pine elm make` builds an entry point that does not directly or transitively import an `ElmMake` interface, it skips the nested builds. This lets you build a frontend directly from the same source tree as its packaging entry point.
For qualified uses that access only a subfield, `pine elm make` generates only the corresponding outputs. Imports with `exposing` and uses that pass the whole value still generate all applicable outputs.

If compilation fails, `pine compile` writes a compilation report and exits with a nonzero status without producing a composition.

The declaration name identifies the source file. Its type signature must be a record type or an alias of a record type declared in the same module. The field names specify the build mode, output type, and encoding.

+ Use `debug` or `optimize` for a particular output, or omit both for a development build. As with `--debug` and `--optimize` on the command line, the two modes are mutually exclusive.
+ Choose `javascript` or `html`. The default is HTML.
+ Choose `bytes`, `base64`, or `utf8` for the encoding.

Here is an example that compiles a source file located at path `src/Frontend/Main.elm`:

```Elm
module CompilationInterface.ElmMake exposing (..)

import Bytes
import Bytes.Encode


elm_make____src_Frontend_Main_elm : { bytes : Bytes.Bytes }
elm_make____src_Frontend_Main_elm =
    { bytes =
        "The compiler replaces this value."
            |> Bytes.Encode.string
            |> Bytes.Encode.encode
    }

```

We can also get the output encoded as a base64 string instead of `Bytes.Bytes`, by using the field name `base64`:

```Elm
elm_make____src_Frontend_Main_elm : { base64 : String }
elm_make____src_Frontend_Main_elm =
    { base64 = "The compiler replaces this value." }
```

We use nested record types to combine multiple of those names. For example, this declaration gets us two compilation variants of the same file, one without flags and one compiled the `--debug` flag:

```Elm
elm_make____src_Frontend_Main_elm : { debug : { javascript : { base64 : String } }, javascript : { base64 : String } }
elm_make____src_Frontend_Main_elm =
    { javascript = { base64 = "The compiler replaces this value." }
    , debug = { javascript = { base64 = "The compiler replaces this value." } }
    }
```

In the example above, the tree structure of the declaration type has two leaves:

+ `debug.javascript.base64 : String`
+ `javascript.base64 : String`

Since the compilation flags differ between the two paths, Pine builds a separate output for each set of flags.

If a nested build fails, Pine reports the requesting declaration in `CompilationInterface.ElmMake` and the requested entry point. The nested compiler diagnostics retain their own locations, including package names and versions for errors in dependencies.

For web-service builds, Pine caches successful `ElmMake` output on disk across invocations. It resolves packages before checking the cache and rebuilds when the compiler, source or resolved package contents, entry point, output type, or build flags change. Development, debug, and optimized outputs are cached separately. The `elm-make-ecmascript/output-v1` subdirectory of Pine's data cache can be deleted to force a rebuild.

The backend can send the generated frontend in an HTTP response, as shown in the [example app](https://github.com/pine-vm/pine/blob/3a5c9d0052ab344984bafa5094d2debc3ad1ecb7/implement/example-apps/docker-image-default-app/src/Backend/Main.elm#L46-L62) mentioned earlier.

```Elm
    httpResponse =
        if
            httpRequestEvent.request.uri
                |> Url.fromString
                |> Maybe.map urlLeadsToFrontendHtmlDocument
                |> Maybe.withDefault False
        then
            { statusCode = 200
            , body =
                CompilationInterface.ElmMake.elm_make____src_Frontend_Main_elm.debug.base64
                    |> Base64.toBytes
            , headersToAdd =
                [ { name = "Content-Type", values = [ "text/html" ] }
                ]
            }

        else
```
