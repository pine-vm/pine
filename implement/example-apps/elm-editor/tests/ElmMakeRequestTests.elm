module ElmMakeRequestTests exposing (optimizedDependency)

import Bytes.Encode
import CompileElmApp exposing (CompilationError(..), DependencyKey(..), LocatedInSourceFiles(..))
import Expect
import Frontend.ElmMakeRequest
import FrontendBackendInterface
import Test


optimizedDependency : Test.Test
optimizedDependency =
    Test.test "ElmMake.optimize reaches the editor backend and has a distinct dependency key" <|
        \_ ->
            let
                file path content =
                    ( "app" :: path, Bytes.Encode.encode (Bytes.Encode.string content) )

                files =
                    [ file [ "elm.json" ] """{"source-directories":["src"]}"""
                    , file [ "src", "Main.elm" ] "module Main exposing (main)\nimport Html\nmain = Html.text \"test\""
                    , file [ "src", "CompilationInterface", "ElmMake.elm" ]
                        """module CompilationInterface.ElmMake exposing (..)

elm_make____src_Main_elm : { optimize : { javascript : { utf8 : String } } }
elm_make____src_Main_elm =
    { optimize = { javascript = { utf8 = "" } } }
"""
                    ]

                result =
                    CompileElmApp.asCompletelyLoweredElmApp CompileElmApp.defaultEntryPoints
                        { sourceFiles = files
                        , compilationInterfaceElmModuleNamePrefixes = [ "CompilationInterface" ]
                        , dependencies = []
                        , compilationRootFilePath = [ "app", "src", "Main.elm" ]
                        , interfaceToHostRootModuleName = []
                        }
            in
            case result of
                Err [ LocatedInSourceFiles _ (MissingDependencyError (ElmMakeDependency dependency)) ] ->
                    let
                        request =
                            Frontend.ElmMakeRequest.fromDependency [ "app" ] dependency
                    in
                    Expect.equal
                        { debug = False, optimize = True, directory = [ "app" ], entry = [ "src", "Main.elm" ], output = FrontendBackendInterface.ElmMakeOutputTypeJs, sameKey = False }
                        { debug = request.makeOptionDebug
                        , optimize = request.makeOptionOptimize
                        , directory = request.workingDirectoryPath
                        , entry = request.entryPointFilePathFromWorkingDirectory
                        , output = request.outputType
                        , sameKey = CompileElmApp.elmMakeRequestsAreEqual dependency { dependency | enableOptimize = False }
                        }

                _ ->
                    Expect.fail "Expected one ElmMake dependency"
