module Frontend.ElmMakeRequest exposing (encodeFiles, fromDependency)

import Base64
import CompileElmApp
import FrontendBackendInterface exposing (ElmMakeOutputType(..), ElmMakeRequestStructure, FileWithPath)


fromDependency : List String -> CompileElmApp.ElmMakeRequestStructure -> ElmMakeRequestStructure
fromDependency workingDirectory dependency =
    { files = encodeFiles dependency.files
    , workingDirectoryPath = workingDirectory
    , entryPointFilePathFromWorkingDirectory = dependency.entryPointFilePath
    , makeOptionDebug = dependency.enableDebug
    , makeOptionOptimize = dependency.enableOptimize
    , outputType =
        case dependency.outputType of
            CompileElmApp.ElmMakeOutputTypeHtml ->
                ElmMakeOutputTypeHtml

            CompileElmApp.ElmMakeOutputTypeJs ->
                ElmMakeOutputTypeJs
    }


encodeFiles : CompileElmApp.AppFiles -> List FileWithPath
encodeFiles =
    List.map
        (\( path, bytes ) ->
            { path = path
            , contentBase64 = Base64.fromBytes bytes |> Maybe.withDefault "Error encoding in base64"
            }
        )
