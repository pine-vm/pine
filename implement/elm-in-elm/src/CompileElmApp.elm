module CompileElmApp exposing (..)

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Common
import CompileElmAppListExtra
import Dict
import Elm.Parser
import Elm.Syntax.Declaration
import Elm.Syntax.Encode.TypeAnnotation
import Elm.Syntax.Exposing
import Elm.Syntax.Expression
import Elm.Syntax.File
import Elm.Syntax.Module
import Elm.Syntax.ModuleName
import Elm.Syntax.Node
import Elm.Syntax.Range
import Elm.Syntax.Signature
import Elm.Syntax.Type
import Elm.Syntax.TypeAlias
import Elm.Syntax.TypeAnnotation
import FNV1a
import FileTree
import Json.Decode
import Json.Encode
import List
import List.Extra
import Parser
import Set


type alias CompilationArguments =
    { sourceFiles : AppFiles
    , compilationInterfaceElmModuleNamePrefixes : List String
    , dependencies : List ( DependencyKey, Bytes.Bytes )
    , compilationRootFilePath : List String
    , interfaceToHostRootModuleName : List String
    }


type alias SourceDirectories =
    { mainSourceDirectoryPath : List String
    , elmJsonDirectoryPath : List String
    , secondarySourceDirectories : List (List String)
    }


type alias ElmJson =
    { sourceDirectories : List String
    }


encodingModuleImportBytes : ( List String, Maybe String )
encodingModuleImportBytes =
    ( [ "CompilerGenerated", "EncodeBytes" ], Just "EncodeBytes" )


encodingModuleImportBase64 : ( List String, Maybe String )
encodingModuleImportBase64 =
    ( [ "CompilerGenerated", "Base64" ], Just "Base64" )


type alias CompilationIterationSuccess =
    { compiledFiles : AppFiles
    , rootModuleEntryPointKind : Result String ElmMakeEntryPointKind
    }


type ElmMakeEntryPointKind
    = ClassicMakeEntryPoint
    | BlobMakeEntryPoint


type alias AppFiles =
    List ( List String, Bytes.Bytes )


type CompilationError
    = MissingDependencyError DependencyKey
    | OtherCompilationError String


type alias LocationInSourceFiles =
    { filePath : List String
    , locationInModuleText : Elm.Syntax.Range.Range
    }


type LocatedInSourceFiles a
    = LocatedInSourceFiles LocationInSourceFiles a


type alias LocatedCompilationError =
    LocatedInSourceFiles CompilationError


type DependencyKey
    = ElmMakeDependency ElmMakeRequestStructure


type alias ElmMakeRequestStructure =
    { files : AppFiles
    , entryPointFilePath : List String
    , outputType : ElmMakeOutputType
    , enableDebug : Bool
    , enableOptimize : Bool
    }


type CompilationInterfaceRecordTreeNode leaf
    = RecordTreeLeaf leaf
    | RecordTreeBranch (List ( String, CompilationInterfaceRecordTreeNode leaf ))


type alias InterfaceElmMakeFunctionConfig =
    CompilationInterfaceRecordTreeNode InterfaceElmMakeFunctionLeafConfig


type alias InterfaceElmMakeFunctionLeafConfig =
    { elmMakeConfig : InterfaceElmMakeConfig
    , emitBlob : RecordTreeEmit
    }


type alias InterfaceElmMakeConfig =
    { outputType : ElmMakeOutputType
    , enableDebug : Bool
    , enableOptimize : Bool
    }


type alias ElmMakeRecordTreeLeafEmit =
    { blob : Bytes.Bytes
    , emitBlob : RecordTreeEmit
    , valueFunctionName : String
    }


type ElmMakeOutputType
    = ElmMakeOutputTypeHtml
    | ElmMakeOutputTypeJs


type InterfaceBlobSingleEncoding
    = Base64Encoding
    | Utf8Encoding
    | BytesEncoding
    | Uint32Uint8Encoding


type alias InterfaceSourceFilesFunctionConfig =
    { variant : InterfaceSourceFilesFunctionVariant
    , encoding : CompilationInterfaceRecordTreeNode InterfaceBlobSingleEncoding
    }


type InterfaceSourceFilesFunctionVariant
    = SourceFile
    | SourceFileTree


{-| Generic enough to be used in source files trees: We can use the `valueModule` function for each blob contained in the tree.
The signature of the `valueModule` function allows for encoding (e.g. `utf8`) to fail
-}
type alias RecordTreeEmit =
    { interfaceModule : RecordTreeEmitInterfaceModule
    , valueModule : RecordTreeEmitValueModule
    }


type alias RecordTreeEmitElmMake =
    { interfaceModule : RecordTreeEmitInterfaceModule
    , valueModule : { expression : String }
    }


type alias RecordTreeEmitInterfaceModule =
    CompilationInterfaceRecordTreeNode ({ sourceExpression : String } -> String)


type alias RecordTreeEmitValueModule =
    Bytes.Bytes -> Result String (List ( String, { expression : String } ))


type alias RecordTreeEmitBlobIntermediateResult =
    { interfaceModule : { sourceExpression : String } -> String
    , valueModule : { fieldName : String, encoding : InterfaceBlobSingleEncoding }
    }


type alias SourceParsedElmModule =
    { fileText : String
    , parsedSyntax : Elm.Syntax.File.File
    , moduleName : List String
    }


type alias EntryPointClass =
    SourceParsedElmModule -> Result { supportedDeclarationNames : List String } ProcessEntryPoint


type alias ProcessEntryPoint =
    CompileEntryPointConfig
    -> AppFiles
    ->
        Result
            (List (LocatedInSourceFiles CompilationError))
            { compiledFiles : AppFiles, rootModuleEntryPointKind : ElmMakeEntryPointKind }


type alias CompileEntryPointConfig =
    { compilationRootFilePath : List String
    , compilationRootModule : SourceParsedElmModule
    , interfaceToHostRootModuleName : List String
    , originalSourceModules : List ( List String, SourceParsedElmModule )
    }


type Range
    = Range ( Int, Int ) ( Int, Int )


defaultEntryPoints : List EntryPointClass
defaultEntryPoints =
    [ entryPointClassFromSetOfEquallyProcessedFunctionNames
        [ "blobMain" ]
        (\_ _ compiledFiles ->
            Ok
                { compiledFiles = compiledFiles
                , rootModuleEntryPointKind = BlobMakeEntryPoint
                }
        )
    , entryPointClassFromSetOfEquallyProcessedFunctionNames
        [ "main" ]
        (\_ _ compiledFiles ->
            Ok
                { compiledFiles = compiledFiles
                , rootModuleEntryPointKind = ClassicMakeEntryPoint
                }
        )
    ]


entryPointClassFromSetOfEquallyProcessedFunctionNames :
    List String
    -> (Elm.Syntax.Expression.Function -> ProcessEntryPoint)
    -> EntryPointClass
entryPointClassFromSetOfEquallyProcessedFunctionNames supportedDeclarationNames processEntryPoint sourceModule =
    entryPointClassFromSetOfEquallyProcessedNames
        supportedDeclarationNames
        (\declaration ->
            case declaration of
                Elm.Syntax.Declaration.FunctionDeclaration functionDeclaration ->
                    processEntryPoint functionDeclaration

                _ ->
                    \config _ ->
                        Err
                            [ LocatedInSourceFiles
                                { filePath = config.compilationRootFilePath
                                , locationInModuleText = Elm.Syntax.Range.emptyRange
                                }
                                (OtherCompilationError "Is not a function declaration")
                            ]
        )
        sourceModule


entryPointClassFromSetOfEquallyProcessedNames :
    List String
    -> (Elm.Syntax.Declaration.Declaration -> ProcessEntryPoint)
    -> EntryPointClass
entryPointClassFromSetOfEquallyProcessedNames supportedDeclarationNames processEntryPoint sourceModule =
    case
        sourceModule.parsedSyntax.declarations
            |> Common.listMapFind
                (\(Elm.Syntax.Node.Node _ declaration) ->
                    case declaration of
                        Elm.Syntax.Declaration.FunctionDeclaration functionDeclaration ->
                            let
                                (Elm.Syntax.Node.Node _ functionDeclarationDecl) =
                                    functionDeclaration.declaration

                                (Elm.Syntax.Node.Node _ functionDeclarationName) =
                                    functionDeclarationDecl.name
                            in
                            if List.member functionDeclarationName supportedDeclarationNames then
                                Just
                                    ( functionDeclarationName
                                    , declaration
                                    )

                            else
                                Nothing

                        _ ->
                            Nothing
                )
    of
        Nothing ->
            Err { supportedDeclarationNames = supportedDeclarationNames }

        Just ( _, declaration ) ->
            Ok (processEntryPoint declaration)


{-| This function returns an Err if the needed dependencies for ElmMake are not yet in the arguments.
The integrating software can then perform the ElmMake, insert it into the dependencies dict and retry.
-}
asCompletelyLoweredElmApp :
    List EntryPointClass
    -> CompilationArguments
    -> Result (List LocatedCompilationError) CompilationIterationSuccess
asCompletelyLoweredElmApp =
    asCompletelyLoweredElmAppWithOptions False


asCompletelyLoweredElmAppWithOptions :
    Bool
    -> List EntryPointClass
    -> CompilationArguments
    -> Result (List LocatedCompilationError) CompilationIterationSuccess
asCompletelyLoweredElmAppWithOptions skipUnreferencedElmMake entryPointClasses arguments =
    case findSourceDirectories arguments of
        Err err ->
            Err
                [ LocatedInSourceFiles
                    { filePath = arguments.compilationRootFilePath
                    , locationInModuleText = Elm.Syntax.Range.emptyRange
                    }
                    (OtherCompilationError ("Failed to find source directories: " ++ err))
                ]

        Ok sourceDirs ->
            let
                sourceModuleResults =
                    elmModulesDictFromAppFiles arguments.sourceFiles

                sourceModules : List ( List String, SourceParsedElmModule )
                sourceModules =
                    sourceModuleResults
                        |> List.filterMap
                            (\( filePath, moduleResult ) ->
                                case moduleResult of
                                    Err _ ->
                                        Nothing

                                    Ok moduleParsed ->
                                        Just ( filePath, moduleParsed )
                            )

                usedCompilationInterfaceModules : List String
                usedCompilationInterfaceModules =
                    sourceModules
                        |> List.concatMap
                            (\( _, sourceModule ) ->
                                List.concatMap
                                    (\compilationInterfacePrefix ->
                                        case sourceModule.moduleName of
                                            [] ->
                                                []

                                            firstDirectory :: afterCommonPrefix ->
                                                if firstDirectory /= compilationInterfacePrefix then
                                                    []

                                                else
                                                    case List.reverse afterCommonPrefix of
                                                        lastPathComponent :: _ ->
                                                            [ lastPathComponent
                                                            , String.join "." afterCommonPrefix
                                                            ]

                                                        [] ->
                                                            []
                                    )
                                    arguments.compilationInterfaceElmModuleNamePrefixes
                            )
                        |> Common.listUnique

                modulesToAdd : List String
                modulesToAdd =
                    usedCompilationInterfaceModules
                        |> List.concatMap
                            (\moduleName ->
                                case Common.assocListGet moduleName compilationInterfaceModuleDependencies of
                                    Nothing ->
                                        []

                                    Just moduleDependencies ->
                                        moduleDependencies
                            )
            in
            {-
               TODO: Reorder lowering so that one lowering stage can reuse results from another one.
               This will require building a dependency graph of lowering stages.
            -}
            case
                arguments.sourceFiles
                    |> addModulesFromTextToAppFiles sourceDirs modulesToAdd
                    |> applyLoweringUnderPrefixes
                        (mapSourceFilesModuleText
                            sourceDirs
                        )
                        { prefixes = List.map (String.split ".") arguments.compilationInterfaceElmModuleNamePrefixes
                        , moduleNameEnd = [ "SourceFiles" ]
                        }
                        locatedInSourceFilesFromJustFilePath
                        sourceDirs
            of
                Err err ->
                    Err
                        [ mapLocatedInSourceFiles OtherCompilationError err ]

                Ok loweredSourceFiles ->
                    case
                        applyLoweringUnderPrefixes
                            (mapJsonConvertersModuleText { originalSourceModules = sourceModules, sourceDirs = sourceDirs })
                            { prefixes = List.map (String.split ".") arguments.compilationInterfaceElmModuleNamePrefixes
                            , moduleNameEnd = [ "GenerateJsonConverters" ]
                            }
                            locatedInSourceFilesFromJustFilePath
                            sourceDirs
                            loweredSourceFiles
                    of
                        Err err ->
                            Err
                                [ mapLocatedInSourceFiles OtherCompilationError err ]

                        Ok loweredJsonConverters ->
                            case
                                if skipUnreferencedElmMake && not (entryPointImportsElmMake arguments sourceModules) then
                                    Ok loweredJsonConverters

                                else
                                    applyLoweringUnderPrefixes
                                        (mapElmMakeModuleText sourceDirs
                                            arguments.dependencies
                                            (if skipUnreferencedElmMake && List.length sourceModules == List.length sourceModuleResults then
                                                Just (List.map Tuple.second sourceModules)

                                             else
                                                Nothing
                                            )
                                        )
                                        { prefixes = List.map (String.split ".") arguments.compilationInterfaceElmModuleNamePrefixes
                                        , moduleNameEnd = [ "ElmMake" ]
                                        }
                                        (\context ->
                                            OtherCompilationError
                                                >> locatedInSourceFilesFromJustFilePath context
                                                >> List.singleton
                                        )
                                        sourceDirs
                                        loweredJsonConverters
                            of
                                Err err ->
                                    Err err

                                Ok loweredElmMakeFiles ->
                                    loweredForCompilationRoot
                                        entryPointClasses
                                        { originalSourceModules = sourceModules
                                        , compilationRootFilePath = arguments.compilationRootFilePath
                                        , interfaceToHostRootModuleName = arguments.interfaceToHostRootModuleName
                                        }
                                        loweredElmMakeFiles


entryPointImportsElmMake : CompilationArguments -> List ( List String, SourceParsedElmModule ) -> Bool
entryPointImportsElmMake arguments sourceModules =
    case Common.assocListGet arguments.compilationRootFilePath sourceModules of
        Nothing ->
            True

        Just root ->
            let
                prefixes =
                    List.map (String.split ".") arguments.compilationInterfaceElmModuleNamePrefixes

                importsByModule =
                    List.foldl
                        (\( _, parsed ) ->
                            Dict.update parsed.moduleName
                                (\previous ->
                                    Just
                                        (List.map
                                            (Elm.Syntax.Node.value >> .moduleName >> Elm.Syntax.Node.value)
                                            parsed.parsedSyntax.imports
                                            ++ Maybe.withDefault [] previous
                                        )
                                )
                        )
                        Dict.empty
                        sourceModules

                visit seen pending =
                    case pending of
                        [] ->
                            False

                        name :: rest ->
                            if Set.member name seen then
                                visit seen rest

                            else if
                                CompileElmAppListExtra.isSuffixOf [ "ElmMake" ] name
                                    && List.any (\prefix -> CompileElmAppListExtra.isPrefixOf prefix name) prefixes
                            then
                                True

                            else
                                visit
                                    (Set.insert name seen)
                                    (Maybe.withDefault [] (Dict.get name importsByModule) ++ rest)
            in
            visit Set.empty [ root.moduleName ]


compilationInterfaceModuleDependencies : List ( String, List String )
compilationInterfaceModuleDependencies =
    [ ( "SourceFiles", modulesToAddForBytesCoding )
    , ( "ElmMake", modulesToAddForBytesCoding )
    , ( "GenerateJsonConverters", modulesToAddForBase64Coding )
    ]


findSourceDirectories :
    { a | compilationRootFilePath : List String, sourceFiles : AppFiles }
    -> Result String SourceDirectories
findSourceDirectories arguments =
    let
        searchRecursive : List String -> Result String SourceDirectories
        searchRecursive currentDirectory =
            case Common.assocListGet (currentDirectory ++ [ "elm.json" ]) arguments.sourceFiles of
                Nothing ->
                    if currentDirectory == [] then
                        Err "Did not find elm.json"

                    else
                        searchRecursive
                            (List.take (List.length currentDirectory - 1) currentDirectory)

                Just elmJsonFile ->
                    case stringFromFileContent elmJsonFile of
                        Nothing ->
                            Err "Failed to decode file content as string"

                        Just elmJsonString ->
                            case decodeElmJsonString elmJsonString of
                                Err err ->
                                    Err ("Failed to decode elm.json: " ++ Json.Decode.errorToString err)

                                Ok elmJson ->
                                    let
                                        parsedSourceDirs =
                                            List.map parseElmJsonSourceDirectoryPath elmJson.sourceDirectories

                                        compilationRootFilePathFromElmJson =
                                            List.drop
                                                (List.length currentDirectory)
                                                arguments.compilationRootFilePath
                                    in
                                    case
                                        parsedSourceDirs
                                            |> Common.listFind
                                                (\c ->
                                                    {- TODO:
                                                       Technically, the one containing compilationRootFilePath could also be one with parentLevel > 0.
                                                    -}
                                                    (c.parentLevel == 0)
                                                        && CompileElmAppListExtra.isPrefixOf c.subdirectories compilationRootFilePathFromElmJson
                                                )
                                    of
                                        Nothing ->
                                            Err
                                                (String.join " "
                                                    [ "Did not find a matching directory in source-directories"
                                                    , "(currentDirectory: " ++ String.join "/" currentDirectory ++ ")"
                                                    ]
                                                )

                                        Just matchingSourceDirectory ->
                                            let
                                                secondarySourceDirectories =
                                                    parsedSourceDirs
                                                        |> CompileElmAppListExtra.remove matchingSourceDirectory
                                                        |> List.map
                                                            (\parsedDir ->
                                                                List.take (List.length currentDirectory - parsedDir.parentLevel) currentDirectory
                                                                    ++ parsedDir.subdirectories
                                                            )
                                            in
                                            Ok
                                                { mainSourceDirectoryPath =
                                                    currentDirectory ++ matchingSourceDirectory.subdirectories
                                                , elmJsonDirectoryPath = currentDirectory
                                                , secondarySourceDirectories = secondarySourceDirectories
                                                }
    in
    searchRecursive arguments.compilationRootFilePath


parseElmJsonSourceDirectoryPath : String -> { parentLevel : Int, subdirectories : List String }
parseElmJsonSourceDirectoryPath pathInJson =
    if String.contains "\\" pathInJson then
        parseElmJsonSourceDirectoryPath (String.replace "\\" "/" pathInJson)

    else
        let
            pathItems =
                String.split "/" pathInJson
                    |> List.Extra.dropWhile String.isEmpty
        in
        List.foldl
            (\nextSegment { parentLevel, subdirectories } ->
                case nextSegment of
                    ".." ->
                        if 0 < List.length subdirectories then
                            { parentLevel = parentLevel
                            , subdirectories = List.take (List.length subdirectories - 1) subdirectories
                            }

                        else
                            { parentLevel = parentLevel + 1
                            , subdirectories = subdirectories
                            }

                    "." ->
                        { parentLevel = parentLevel, subdirectories = subdirectories }

                    _ ->
                        { parentLevel = parentLevel
                        , subdirectories = subdirectories ++ [ nextSegment ]
                        }
            )
            { parentLevel = 0, subdirectories = [] }
            pathItems


decodeElmJsonString : String -> Result Json.Decode.Error ElmJson
decodeElmJsonString elmJsonString =
    Json.Decode.decodeString decodeElmJson (String.trim elmJsonString)


decodeElmJson : Json.Decode.Decoder ElmJson
decodeElmJson =
    Json.Decode.map ElmJson
        (Json.Decode.field "source-directories" (Json.Decode.list Json.Decode.string))


applyLoweringUnderPrefixes :
    (( AppFiles, List String, String ) -> Result err ( AppFiles, String ))
    -> { prefixes : List (List String), moduleNameEnd : List String }
    -> ({ filePath : List String } -> String -> err)
    -> SourceDirectories
    -> AppFiles
    -> Result err AppFiles
applyLoweringUnderPrefixes lowerModule { prefixes, moduleNameEnd } errFromString sourceDirs sourceFiles =
    listFoldlToAggregateResult
        (\prefix ->
            applyLoweringUnderPrefix
                lowerModule
                { prefix = prefix, moduleNameEnd = moduleNameEnd }
                errFromString
                sourceDirs
        )
        (Ok sourceFiles)
        prefixes


{-| Consider restricting the interface of `applyLoweringUnderPrefix` to not support arbitrary changes to app code but only addition of expose syntax and new modules.
-}
applyLoweringUnderPrefix :
    (( AppFiles, List String, String ) -> Result err ( AppFiles, String ))
    -> { prefix : List String, moduleNameEnd : List String }
    -> ({ filePath : List String } -> String -> err)
    -> SourceDirectories
    -> AppFiles
    -> Result err AppFiles
applyLoweringUnderPrefix lowerModule { prefix, moduleNameEnd } errFromString sourceDirs sourceFiles =
    listFoldlToAggregateResult
        (\filePath intermediateFiles ->
            case elmModuleNameFromFilePath sourceDirs filePath of
                Nothing ->
                    Ok intermediateFiles

                Just moduleName ->
                    if not (CompileElmAppListExtra.isPrefixOf prefix moduleName) then
                        Ok intermediateFiles

                    else if not (CompileElmAppListExtra.isSuffixOf moduleNameEnd moduleName) then
                        Ok intermediateFiles

                    else
                        case Common.assocListGet filePath intermediateFiles of
                            Nothing ->
                                Ok intermediateFiles

                            Just elmModuleFile ->
                                case stringFromFileContent elmModuleFile of
                                    Nothing ->
                                        Err (errFromString { filePath = filePath } "Failed to decode file content as string")

                                    Just moduleText ->
                                        case lowerModule ( intermediateFiles, filePath, moduleText ) of
                                            Err err ->
                                                Err err

                                            Ok ( newAppCode, newModuleText ) ->
                                                Ok
                                                    (Common.assocListInsert
                                                        filePath
                                                        (Bytes.Encode.encode (Bytes.Encode.string newModuleText))
                                                        newAppCode
                                                    )
        )
        (Ok sourceFiles)
        (List.map Tuple.first sourceFiles)


loweredForCompilationRoot :
    List EntryPointClass
    ->
        { compilationRootFilePath : List String
        , interfaceToHostRootModuleName : List String
        , originalSourceModules : List ( List String, SourceParsedElmModule )
        }
    -> AppFiles
    -> Result (List (LocatedInSourceFiles CompilationError)) CompilationIterationSuccess
loweredForCompilationRoot entryPointClasses config sourceFiles =
    case Common.assocListGet config.compilationRootFilePath config.originalSourceModules of
        Nothing ->
            Err
                [ LocatedInSourceFiles
                    { filePath = config.compilationRootFilePath
                    , locationInModuleText = Elm.Syntax.Range.emptyRange
                    }
                    (OtherCompilationError ("Did not find file " ++ String.join "/" config.compilationRootFilePath))
                ]

        Just compilationRootModule ->
            let
                entryPointMatchesResults : List (Result { supportedDeclarationNames : List String } ProcessEntryPoint)
                entryPointMatchesResults =
                    entryPointClasses
                        |> List.map ((|>) compilationRootModule)
            in
            case
                entryPointMatchesResults
                    |> Common.listMapFind Result.toMaybe
            of
                Nothing ->
                    let
                        allSupportedDeclarationNames : List String
                        allSupportedDeclarationNames =
                            entryPointMatchesResults
                                |> List.foldl
                                    (\entryPointMatchesResult aggregate ->
                                        case entryPointMatchesResult of
                                            Err { supportedDeclarationNames } ->
                                                List.concat [ supportedDeclarationNames, aggregate ]

                                            Ok _ ->
                                                aggregate
                                    )
                                    []
                                |> Common.listUnique
                    in
                    Ok
                        { compiledFiles = sourceFiles
                        , rootModuleEntryPointKind =
                            Err
                                ("Found no declaration of an entry point. I only support the following "
                                    ++ String.fromInt (List.length allSupportedDeclarationNames)
                                    ++ " names for entry points declarations: "
                                    ++ String.join ", " allSupportedDeclarationNames
                                )
                        }

                Just buildEntryPoint ->
                    case
                        buildEntryPoint
                            { compilationRootFilePath = config.compilationRootFilePath
                            , compilationRootModule = compilationRootModule
                            , interfaceToHostRootModuleName = config.interfaceToHostRootModuleName
                            , originalSourceModules = config.originalSourceModules
                            }
                            sourceFiles
                    of
                        Ok buildEntryPointOk ->
                            Ok
                                { compiledFiles = buildEntryPointOk.compiledFiles
                                , rootModuleEntryPointKind = Ok buildEntryPointOk.rootModuleEntryPointKind
                                }

                        Err err ->
                            Err err


sourceFileFunctionNameStart : String
sourceFileFunctionNameStart =
    "file"


sourceFileTreeFunctionNameStart : String
sourceFileTreeFunctionNameStart =
    "file_tree"


elmMakeFunctionNameStart : String
elmMakeFunctionNameStart =
    "elm_make"


functionNameFlagsSeparator : String
functionNameFlagsSeparator =
    "____"


mapJsonConvertersModuleText :
    { originalSourceModules : List ( List String, SourceParsedElmModule )
    , sourceDirs : SourceDirectories
    }
    -> ( AppFiles, List String, String )
    -> Result (LocatedInSourceFiles String) ( AppFiles, String )
mapJsonConvertersModuleText { originalSourceModules, sourceDirs } ( sourceFiles, moduleFilePath, moduleText ) =
    case parseElmModuleText moduleText of
        Err err ->
            Err
                (locatedInSourceFilesFromRange moduleFilePath
                    (Elm.Syntax.Node.Node (syntaxRangeCoveringCompleteString moduleText)
                        (String.concat
                            [ "Failed to parse Elm module text: "
                            , parserDeadEndsToString moduleText err
                            ]
                        )
                    )
                )

        Ok parsedModule ->
            let
                (Elm.Syntax.Node.Node _ moduleDefinition) =
                    parsedModule.moduleDefinition

                interfaceModuleName : Elm.Syntax.ModuleName.ModuleName
                interfaceModuleName =
                    Elm.Syntax.Module.moduleName moduleDefinition
            in
            parsedModule.declarations
                -- TODO: Also share the 'map all functions' part with `mapSourceFilesModuleText`
                |> List.filterMap
                    (\(Elm.Syntax.Node.Node _ declaration) ->
                        case declaration of
                            Elm.Syntax.Declaration.FunctionDeclaration functionDeclaration ->
                                Just functionDeclaration

                            _ ->
                                Nothing
                    )
                |> Common.resultListMapCombine
                    (\functionDeclaration ->
                        case functionDeclaration.signature of
                            Nothing ->
                                Err
                                    (LocatedInSourceFiles
                                        { filePath = moduleFilePath
                                        , locationInModuleText = Elm.Syntax.Node.range functionDeclaration.declaration
                                        }
                                        "Missing function signature"
                                    )

                            Just (Elm.Syntax.Node.Node functionSignatureRange functionSignature) ->
                                let
                                    (Elm.Syntax.Node.Node _ functionName) =
                                        functionSignature.name
                                in
                                case parseJsonConverterDeclarationType functionSignature of
                                    Err error ->
                                        Err
                                            (LocatedInSourceFiles
                                                { filePath = moduleFilePath
                                                , locationInModuleText = functionSignatureRange
                                                }
                                                ("Failed parsing json coding function type: " ++ error)
                                            )

                                    Ok functionType ->
                                        case
                                            parseElmTypeAndDependenciesRecursivelyFromAnnotation
                                                originalSourceModules
                                                ( ( moduleFilePath, parsedModule ), functionType.typeAnnotation )
                                        of
                                            Err err ->
                                                Err
                                                    (mapLocatedInSourceFiles
                                                        ((++)
                                                            ("Failed to prepare mapping '"
                                                                ++ functionName
                                                                ++ "': Failed to parse type annotation: "
                                                            )
                                                        )
                                                        err
                                                    )

                                            Ok ( parsedTypeAnnotation, dependencies ) ->
                                                Ok
                                                    { declarationRange = Elm.Syntax.Node.range functionDeclaration.declaration
                                                    , functionName = functionName
                                                    , functionType = functionType
                                                    , parsedTypeAnnotation = parsedTypeAnnotation
                                                    , dependencies = dependencies
                                                    }
                    )
                |> Result.andThen
                    (\functionsToReplace ->
                        let
                            ( appFiles, { generatedModuleName, modulesToImport } ) =
                                mapAppFilesToSupportJsonConverters
                                    { generatedModuleNamePrefix = interfaceModuleName
                                    , sourceDirs = sourceDirs
                                    }
                                    (functionsToReplace |> List.map .parsedTypeAnnotation)
                                    (functionsToReplace |> List.map .dependencies |> List.concat |> Common.listUnique)
                                    sourceFiles
                        in
                        case
                            functionsToReplace
                                |> listFoldlToAggregateResult
                                    (\functionToReplace previousModuleText ->
                                        let
                                            functionName : String
                                            functionName =
                                                functionToReplace.functionName

                                            functionsNamesInGeneratedModules : { encodeFunction : { name : String, text : String }, decodeFunction : { name : String, text : String } }
                                            functionsNamesInGeneratedModules =
                                                buildJsonConverterFunctionsForTypeAnnotation
                                                    functionToReplace.parsedTypeAnnotation

                                            newFunction : String
                                            newFunction =
                                                functionName
                                                    ++ " =\n    "
                                                    ++ String.join "."
                                                        (generatedModuleName
                                                            ++ [ if functionToReplace.functionType.isDecoder then
                                                                    functionsNamesInGeneratedModules.decodeFunction.name

                                                                 else
                                                                    functionsNamesInGeneratedModules.encodeFunction.name
                                                               ]
                                                        )

                                            mapFunctionDeclarationLines : List String -> List String
                                            mapFunctionDeclarationLines originalFunctionTextLines =
                                                [ originalFunctionTextLines |> List.take 1
                                                , [ newFunction ]
                                                ]
                                                    |> List.concat
                                        in
                                        case
                                            addOrUpdateFunctionInElmModuleText
                                                { functionName = functionName
                                                , mapFunctionLines = Maybe.withDefault [] >> mapFunctionDeclarationLines
                                                }
                                                previousModuleText
                                        of
                                            Ok newModuleText ->
                                                Ok newModuleText

                                            Err err ->
                                                Err
                                                    (Elm.Syntax.Node.Node functionToReplace.declarationRange
                                                        ("Failed to replace function text: " ++ err)
                                                    )
                                    )
                                    (addImportsInElmModuleText
                                        (modulesToImport
                                            |> Common.listUnique
                                            |> List.map (Tuple.pair >> (|>) Nothing)
                                        )
                                        moduleText
                                        |> Result.mapError (Elm.Syntax.Node.Node (syntaxRangeCoveringCompleteString moduleText))
                                    )
                        of
                            Ok newModuleText ->
                                Ok ( appFiles, newModuleText )

                            Err err ->
                                Err (locatedInSourceFilesFromRange moduleFilePath err)
                    )


{-| Combines two transformations of the app files to support JSON converters:

  - Exposes the choice type tags from declaring modules where necessary to implement JSON decoders.
  - Adds a module containing generated JSON conversion functions for the given list of type annotations and choice types.

-}
mapAppFilesToSupportJsonConverters :
    { generatedModuleNamePrefix : List String
    , sourceDirs : SourceDirectories
    }
    -> List ElmTypeAnnotation
    -> List ( ( List String, String ), ElmChoiceTypeStruct )
    -> AppFiles
    -> ( AppFiles, { generatedModuleName : List String, modulesToImport : List (List String) } )
mapAppFilesToSupportJsonConverters { generatedModuleNamePrefix, sourceDirs } typeAnnotationsBeforeDeduplicating choiceTypes appFilesBefore =
    let
        generatedFunctions :
            { generatedFunctions : List GenerateFunctionFromTypeResult
            , modulesToImportForChoiceTypes : List (List String)
            }
        generatedFunctions =
            buildJsonConverterFunctionsForMultipleTypes
                typeAnnotationsBeforeDeduplicating
                choiceTypes

        modulesToImport : List (List String)
        modulesToImport =
            List.concat
                [ List.concatMap .modulesToImport generatedFunctions.generatedFunctions
                , generatedFunctions.modulesToImportForChoiceTypes
                ]
                |> Common.listUnique

        generatedModuleModulesToImport : List ( List String, Maybe String )
        generatedModuleModulesToImport =
            encodingModuleImportBase64
                :: (modulesToImport
                        |> List.map (\moduleName -> ( moduleName, Nothing ))
                   )

        appFilesAfterExposingChoiceTypesInModules : AppFiles
        appFilesAfterExposingChoiceTypesInModules =
            generatedFunctions.modulesToImportForChoiceTypes
                |> List.foldl (exposeAllInElmModuleInAppFiles sourceDirs) appFilesBefore

        generatedModuleTextWithoutModuleDeclaration : String
        generatedModuleTextWithoutModuleDeclaration =
            [ [ generatedModuleModulesToImport
                    |> List.map importSyntaxTextFromModuleNameAndAlias
                    |> List.sort
                    |> String.join "\n"
              ]
            , generatedFunctions.generatedFunctions |> List.map .functionText
            ]
                |> List.concat
                |> List.map String.trim
                |> String.join "\n\n\n"

        generatedModuleName : List String
        generatedModuleName =
            List.concat [ generatedModuleNamePrefix, [ "Generated_JsonConverters" ] ]

        generatedModulePath : List String
        generatedModulePath =
            filePathFromElmModuleName sourceDirs generatedModuleName

        generatedModuleText : String
        generatedModuleText =
            [ "module " ++ String.join "." generatedModuleName ++ " exposing (..)"
            , generatedModuleTextWithoutModuleDeclaration
            ]
                |> String.join "\n\n"

        appFiles : AppFiles
        appFiles =
            appFilesAfterExposingChoiceTypesInModules
                |> updateFileContentAtPath
                    (always (fileContentFromString generatedModuleText))
                    generatedModulePath
    in
    ( appFiles
    , { generatedModuleName = generatedModuleName
      , modulesToImport = generatedModuleName :: modulesToImport
      }
    )


type alias GenerateFunctionsFromTypesConfig =
    { generateFromTypeAnnotation : ElmTypeAnnotation -> List GenerateFunctionFromTypeResult
    , generateFromChoiceType : ( ( List String, String ), ElmChoiceTypeStruct ) -> List GenerateFunctionFromTypeResult
    }


type alias GenerateFunctionFromTypeResult =
    { functionName : String
    , functionText : String
    , modulesToImport : List (List String)
    }


buildJsonConverterFunctionsForMultipleTypes :
    List ElmTypeAnnotation
    -> List ( ( List String, String ), ElmChoiceTypeStruct )
    ->
        { generatedFunctions : List GenerateFunctionFromTypeResult
        , modulesToImportForChoiceTypes : List (List String)
        }
buildJsonConverterFunctionsForMultipleTypes typeAnnotations choiceTypes =
    let
        defaultModulesToImportForFunction : List (List String)
        defaultModulesToImportForFunction =
            [ [ "Dict" ]
            , [ "Set" ]
            , [ "Array" ]
            , [ "Json", "Decode" ]
            , [ "Json", "Encode" ]
            , [ "Bytes" ]
            , [ "Bytes", "Decode" ]
            , [ "Bytes", "Encode" ]
            ]

        generatedFunctionsForTypes :
            { generatedFunctions : List GenerateFunctionFromTypeResult
            , modulesToImportForChoiceTypes : List (List String)
            }
        generatedFunctionsForTypes =
            generateFunctionsForMultipleTypes
                { generateFromTypeAnnotation =
                    buildJsonConverterFunctionsForTypeAnnotation
                        >> (\functionsForType ->
                                [ functionsForType.encodeFunction, functionsForType.decodeFunction ]
                                    |> List.map
                                        (\function ->
                                            { functionName = function.name
                                            , functionText = function.text
                                            , modulesToImport = defaultModulesToImportForFunction
                                            }
                                        )
                           )
                , generateFromChoiceType =
                    \( choiceTypeName, choiceType ) ->
                        let
                            functionsForType =
                                jsonConverterFunctionFromChoiceType
                                    { choiceTypeName = choiceTypeName
                                    , encodeValueExpression = jsonEncodeParamName
                                    , typeArgLocalName = "type_arg"
                                    }
                                    choiceType
                        in
                        [ functionsForType.encodeFunction, functionsForType.decodeFunction ]
                            |> List.map
                                (\function ->
                                    { functionName = function.name
                                    , functionText = function.text
                                    , modulesToImport = defaultModulesToImportForFunction
                                    }
                                )
                }
                typeAnnotations
                choiceTypes

        generatedFunctions : List GenerateFunctionFromTypeResult
        generatedFunctions =
            List.concat
                [ generatedFunctionsForTypes.generatedFunctions
                , jsonConverterSupportingFunctionsTexts
                ]
    in
    { generatedFunctions = generatedFunctions
    , modulesToImportForChoiceTypes = generatedFunctionsForTypes.modulesToImportForChoiceTypes
    }


generateFunctionsForMultipleTypes :
    GenerateFunctionsFromTypesConfig
    -> List ElmTypeAnnotation
    -> List ( ( List String, String ), ElmChoiceTypeStruct )
    ->
        { generatedFunctions : List GenerateFunctionFromTypeResult
        , modulesToImportForChoiceTypes : List (List String)
        }
generateFunctionsForMultipleTypes config typeAnnotationsBeforeDeduplicating choiceTypes =
    let
        modulesToImportForChoiceTypes : List (List String)
        modulesToImportForChoiceTypes =
            choiceTypes
                |> List.map (\( ( typeModuleName, _ ), _ ) -> typeModuleName)
                |> Common.listUnique

        generatedFunctionsFromTypeAnnotations : List GenerateFunctionFromTypeResult
        generatedFunctionsFromTypeAnnotations =
            typeAnnotationsBeforeDeduplicating
                |> Common.listUnique
                |> List.concatMap config.generateFromTypeAnnotation

        generatedFunctionsFromChoiceTypes : List GenerateFunctionFromTypeResult
        generatedFunctionsFromChoiceTypes =
            choiceTypes
                |> List.concatMap config.generateFromChoiceType

        generatedFunctions : List GenerateFunctionFromTypeResult
        generatedFunctions =
            generatedFunctionsFromTypeAnnotations ++ generatedFunctionsFromChoiceTypes
    in
    { generatedFunctions = generatedFunctions
    , modulesToImportForChoiceTypes = modulesToImportForChoiceTypes
    }


buildJsonConverterFunctionsForTypeAnnotation :
    ElmTypeAnnotation
    -> { encodeFunction : { name : String, text : String }, decodeFunction : { name : String, text : String } }
buildJsonConverterFunctionsForTypeAnnotation typeAnnotation =
    let
        jsonConverterExpressions : { encodeExpression : String, decodeExpression : String }
        jsonConverterExpressions =
            jsonConverterExpressionFromType
                { encodeValueExpression = jsonEncodeParamName
                , typeArgLocalName = "type_arg"
                }
                ( typeAnnotation, [] )

        typeAnnotationText : String
        typeAnnotationText =
            buildTypeAnnotationText typeAnnotation

        nameCommonPart : String
        nameCommonPart =
            typeAnnotationText
                |> FNV1a.hash
                |> String.fromInt
                |> String.left 10

        encodeFunctionName : String
        encodeFunctionName =
            jsonEncodeFunctionNamePrefix ++ nameCommonPart

        decodeFunctionName : String
        decodeFunctionName =
            jsonDecodeFunctionNamePrefix ++ nameCommonPart

        encodeFunctionText : String
        encodeFunctionText =
            encodeFunctionName
                ++ " "
                ++ jsonEncodeParamName
                ++ " =\n"
                ++ indentElmCodeLines 1 jsonConverterExpressions.encodeExpression

        decodeFunctionText : String
        decodeFunctionText =
            decodeFunctionName
                ++ " =\n"
                ++ indentElmCodeLines 1 jsonConverterExpressions.decodeExpression
    in
    { encodeFunction = { name = encodeFunctionName, text = encodeFunctionText }
    , decodeFunction = { name = decodeFunctionName, text = decodeFunctionText }
    }


buildEstimateJsonEncodeLengthFunctionForTypeAnnotation : ElmTypeAnnotation -> { name : String, text : String }
buildEstimateJsonEncodeLengthFunctionForTypeAnnotation typeAnnotation =
    let
        jsonConverterExpressions : { estimateExpression : String }
        jsonConverterExpressions =
            estimateJsonEncodeLengthExpressionFromType
                { encodeValueExpression = estimateJsonEncodeLengthParamName
                , typeArgLocalName = "type_arg"
                }
                ( typeAnnotation, [] )

        typeAnnotationText : String
        typeAnnotationText =
            buildTypeAnnotationText typeAnnotation

        nameCommonPart : String
        nameCommonPart =
            typeAnnotationText
                |> FNV1a.hash
                |> String.fromInt
                |> String.left 10

        encodeFunctionName : String
        encodeFunctionName =
            estimateJsonEncodeLengthFunctionNamePrefix ++ nameCommonPart

        estimateFunctionText : String
        estimateFunctionText =
            encodeFunctionName
                ++ " "
                ++ estimateJsonEncodeLengthParamName
                ++ " =\n"
                ++ indentElmCodeLines 1 jsonConverterExpressions.estimateExpression
    in
    { name = encodeFunctionName, text = estimateFunctionText }


mapSourceFilesModuleText :
    SourceDirectories
    -> ( AppFiles, List String, String )
    -> Result (LocatedInSourceFiles String) ( AppFiles, String )
mapSourceFilesModuleText sourceDirs ( sourceFiles, moduleFilePath, moduleText ) =
    let
        mapErrorStringForFunctionDeclaration : Elm.Syntax.Node.Node { a | declaration : Elm.Syntax.Node.Node { b | name : Elm.Syntax.Node.Node String } } -> String -> String
        mapErrorStringForFunctionDeclaration (Elm.Syntax.Node.Node _ functionDeclaration) baseErr =
            let
                (Elm.Syntax.Node.Node _ declaration) =
                    functionDeclaration.declaration

                (Elm.Syntax.Node.Node _ functionName) =
                    declaration.name
            in
            String.concat
                [ "Failed to replace function '" ++ functionName ++ "': "
                , baseErr
                ]

        sourceFilesInterfaceModuleAddedFunctionsNames =
            List.map .functionName sourceFilesInterfaceModuleAddedFunctions
    in
    case parseElmModuleText moduleText of
        Err err ->
            Err
                (locatedInSourceFilesFromRange
                    moduleFilePath
                    (Elm.Syntax.Node.Node
                        (syntaxRangeCoveringCompleteString moduleText)
                        (String.concat
                            [ "Failed to parse Elm module text: "
                            , parserDeadEndsToString moduleText err
                            ]
                        )
                    )
                )

        Ok parsedModule ->
            (case
                parsedModule.declarations
                    -- TODO: Also share the 'map all functions' part with `mapJsonConvertersModuleText`
                    -- Remember: The module to interface with git services will probably use similar functionality.
                    |> List.filterMap
                        (\declNode ->
                            case declarationWithRangeAsFunctionDeclaration declNode of
                                Nothing ->
                                    Nothing

                                Just ((Elm.Syntax.Node.Node _ declarationFunction) as functionDeclarationNode) ->
                                    let
                                        (Elm.Syntax.Node.Node _ declaration) =
                                            declarationFunction.declaration

                                        (Elm.Syntax.Node.Node _ functionName) =
                                            declaration.name
                                    in
                                    if List.member functionName sourceFilesInterfaceModuleAddedFunctionsNames then
                                        Nothing

                                    else
                                        Just functionDeclarationNode
                        )
                    |> Common.resultListMapCombine
                        (\((Elm.Syntax.Node.Node functionDeclarationRange _) as functionDeclaration) ->
                            case
                                prepareReplaceFunctionInSourceFilesModuleText
                                    sourceDirs
                                    sourceFiles
                                    ( moduleFilePath, parsedModule )
                                    functionDeclaration
                            of
                                Err err ->
                                    Err
                                        (Elm.Syntax.Node.Node
                                            functionDeclarationRange
                                            (mapErrorStringForFunctionDeclaration functionDeclaration err)
                                        )

                                Ok inte ->
                                    Ok ( functionDeclaration, inte )
                        )
             of
                Err err ->
                    Err err

                Ok preparedFunctions ->
                    let
                        (Elm.Syntax.Node.Node _ moduleDefinition) =
                            parsedModule.moduleDefinition

                        interfaceModuleName : Elm.Syntax.ModuleName.ModuleName
                        interfaceModuleName =
                            Elm.Syntax.Module.moduleName moduleDefinition

                        generatedModuleTypeDeclarations : List String
                        generatedModuleTypeDeclarations =
                            [ """
type FileTreeNode blobStructure
    = BlobNode blobStructure
    | TreeNode (List ( String, FileTreeNode blobStructure ))
"""
                            ]

                        generatedModuleDeclarationsBeforeRemovingDuplicates =
                            generatedModuleTypeDeclarations
                                ++ List.map (Tuple.second >> .valueFunctionText) preparedFunctions

                        generatedModuleDeclarations : Set.Set String
                        generatedModuleDeclarations =
                            Set.fromList generatedModuleDeclarationsBeforeRemovingDuplicates

                        generatedModuleTextWithoutModuleDeclaration : String
                        generatedModuleTextWithoutModuleDeclaration =
                            String.join "\n\n" (Set.toList generatedModuleDeclarations)

                        generatedModuleName : Elm.Syntax.ModuleName.ModuleName
                        generatedModuleName =
                            List.concat
                                [ interfaceModuleName
                                , [ "Generated_SourceFiles" ]
                                ]

                        generatedModulePath : List String
                        generatedModulePath =
                            filePathFromElmModuleName sourceDirs generatedModuleName

                        generatedModuleText : String
                        generatedModuleText =
                            [ "module " ++ String.join "." generatedModuleName ++ " exposing (..)"
                            , generatedModuleTextWithoutModuleDeclaration
                            ]
                                |> String.join "\n\n"

                        appFiles : AppFiles
                        appFiles =
                            sourceFiles
                                |> updateFileContentAtPath
                                    (always (fileContentFromString generatedModuleText))
                                    generatedModulePath

                        interfaceModuleDeclaresTypeFileTreeNode : Bool
                        interfaceModuleDeclaresTypeFileTreeNode =
                            parsedModule.declarations
                                |> List.any
                                    (\(Elm.Syntax.Node.Node _ declaration) ->
                                        case declaration of
                                            Elm.Syntax.Declaration.CustomTypeDeclaration choiceTypeDeclaration ->
                                                let
                                                    (Elm.Syntax.Node.Node _ choiceTypeDeclarationName) =
                                                        choiceTypeDeclaration.name
                                                in
                                                choiceTypeDeclarationName == "FileTreeNode"

                                            _ ->
                                                False
                                    )

                        addMappingFunctionIfTypeIsPresent : String -> Result String String
                        addMappingFunctionIfTypeIsPresent =
                            if interfaceModuleDeclaresTypeFileTreeNode then
                                \moduleTextBefore ->
                                    List.foldl
                                        (\addedFunction previousResult ->
                                            case previousResult of
                                                Ok previousAggregate ->
                                                    addOrUpdateFunctionInElmModuleText
                                                        { functionName = addedFunction.functionName
                                                        , mapFunctionLines = addedFunction.mapFunctionLines { generatedModuleName = generatedModuleName }
                                                        }
                                                        previousAggregate

                                                Err err ->
                                                    Err err
                                        )
                                        (Ok moduleTextBefore)
                                        sourceFilesInterfaceModuleAddedFunctions

                            else
                                Ok
                    in
                    case
                        addImportsInElmModuleText
                            [ encodingModuleImportBytes
                            , ( generatedModuleName, Nothing )
                            ]
                            moduleText
                    of
                        Err err ->
                            Err
                                (Elm.Syntax.Node.Node
                                    (syntaxRangeCoveringCompleteString moduleText)
                                    err
                                )

                        Ok addImportsOk ->
                            case addMappingFunctionIfTypeIsPresent addImportsOk of
                                Err err ->
                                    Err
                                        (Elm.Syntax.Node.Node
                                            (syntaxRangeCoveringCompleteString moduleText)
                                            err
                                        )

                                Ok addMappingFunctionOk ->
                                    case
                                        preparedFunctions
                                            |> listFoldlToAggregateResult
                                                (\( functionDeclaration, replaceFunction ) previousAggregate ->
                                                    case
                                                        replaceFunction.updateInterfaceModuleText
                                                            { generatedModuleName = generatedModuleName }
                                                            previousAggregate
                                                    of
                                                        Err err ->
                                                            Err
                                                                (Elm.Syntax.Node.Node
                                                                    (syntaxRangeCoveringCompleteString moduleText)
                                                                    (mapErrorStringForFunctionDeclaration functionDeclaration err)
                                                                )

                                                        Ok updatedModuleText ->
                                                            Ok updatedModuleText
                                                )
                                                (Ok addMappingFunctionOk)
                                    of
                                        Ok newModuleText ->
                                            Ok
                                                ( appFiles
                                                , newModuleText
                                                )

                                        Err err ->
                                            Err err
            )
                |> Result.mapError (locatedInSourceFilesFromRange moduleFilePath)


{-| An empty projection means the whole value can escape. For exposing imports,
leave all outputs available instead of trying to resolve unqualified bindings.
-}
elmMakeOutputUses : List String -> List SourceParsedElmModule -> Maybe (Dict.Dict String (List (List String)))
elmMakeOutputUses moduleName sourceModules =
    let
        usesFromModule sourceModule accumulated =
            let
                imports =
                    sourceModule.parsedSyntax.imports
                        |> List.map Elm.Syntax.Node.value
                        |> List.filter (\item -> Elm.Syntax.Node.value item.moduleName == moduleName)

                qualifiers =
                    List.map
                        (\item -> Elm.Syntax.Node.value (Maybe.withDefault item.moduleName item.moduleAlias))
                        imports
                        ++ (if sourceModule.moduleName == moduleName then
                                [ [], moduleName ]

                            else
                                []
                           )

                scan expression uses =
                    collectElmMakeUses qualifiers [] expression uses

                scanDeclaration declaration uses =
                    case Elm.Syntax.Node.value declaration of
                        Elm.Syntax.Declaration.FunctionDeclaration function ->
                            scan (Elm.Syntax.Node.value function.declaration).expression uses

                        Elm.Syntax.Declaration.Destructuring _ expression ->
                            scan expression uses

                        _ ->
                            uses
            in
            if List.any (\item -> item.exposingList /= Nothing) imports then
                Nothing

            else if List.isEmpty qualifiers then
                accumulated

            else
                Maybe.map
                    (\uses -> List.foldl scanDeclaration uses sourceModule.parsedSyntax.declarations)
                    accumulated
    in
    List.foldl usesFromModule (Just Dict.empty) sourceModules


collectElmMakeUses :
    List (List String)
    -> List String
    -> Elm.Syntax.Node.Node Elm.Syntax.Expression.Expression
    -> Dict.Dict String (List (List String))
    -> Dict.Dict String (List (List String))
collectElmMakeUses qualifiers projection expression uses =
    let
        scan =
            collectElmMakeUses qualifiers []

        scanList children =
            List.foldl scan uses children

        implementation function =
            (Elm.Syntax.Node.value function.declaration).expression
    in
    case Elm.Syntax.Node.value expression of
        Elm.Syntax.Expression.FunctionOrValue qualifier name ->
            if List.member qualifier qualifiers then
                Dict.update name (\paths -> Just (projection :: Maybe.withDefault [] paths)) uses

            else
                uses

        Elm.Syntax.Expression.RecordAccess record field ->
            collectElmMakeUses qualifiers (Elm.Syntax.Node.value field :: projection) record uses

        Elm.Syntax.Expression.ParenthesizedExpression inner ->
            collectElmMakeUses qualifiers projection inner uses

        Elm.Syntax.Expression.Application items ->
            scanList items

        Elm.Syntax.Expression.OperatorApplication _ _ left right ->
            scanList [ left, right ]

        Elm.Syntax.Expression.IfBlock condition yes no ->
            scanList [ condition, yes, no ]

        Elm.Syntax.Expression.Negation inner ->
            scan inner uses

        Elm.Syntax.Expression.TupledExpression items ->
            scanList items

        Elm.Syntax.Expression.ListExpr items ->
            scanList items

        Elm.Syntax.Expression.LambdaExpression lambda ->
            scan lambda.expression uses

        Elm.Syntax.Expression.CaseExpression case_ ->
            scanList (case_.expression :: List.map Tuple.second case_.cases)

        Elm.Syntax.Expression.LetExpression let_ ->
            scanList
                (let_.expression
                    :: List.map
                        (\declaration ->
                            case Elm.Syntax.Node.value declaration of
                                Elm.Syntax.Expression.LetFunction function ->
                                    implementation function

                                Elm.Syntax.Expression.LetDestructuring _ item ->
                                    item
                        )
                        let_.declarations
                )

        Elm.Syntax.Expression.RecordExpr setters ->
            scanList (List.map (Elm.Syntax.Node.value >> Tuple.second) setters)

        Elm.Syntax.Expression.RecordUpdateExpression base setters ->
            let
                updatedUses =
                    scanList (List.map (Elm.Syntax.Node.value >> Tuple.second) setters)
            in
            if List.member [] qualifiers then
                Dict.update (Elm.Syntax.Node.value base) (\paths -> Just ([] :: Maybe.withDefault [] paths)) updatedUses

            else
                updatedUses

        _ ->
            uses


mapElmMakeModuleText :
    SourceDirectories
    -> List ( DependencyKey, Bytes.Bytes )
    -> Maybe (List SourceParsedElmModule)
    -> ( AppFiles, List String, String )
    -> Result (List LocatedCompilationError) ( AppFiles, String )
mapElmMakeModuleText sourceDirs dependencies consumers ( sourceFiles, moduleFilePath, moduleText ) =
    case parseElmModuleText moduleText of
        Err err ->
            Err
                [ locatedInSourceFilesFromRange moduleFilePath
                    (Elm.Syntax.Node.Node (syntaxRangeCoveringCompleteString moduleText)
                        (OtherCompilationError
                            ("Failed to parse Elm module text: " ++ parserDeadEndsToString moduleText err)
                        )
                    )
                ]

        Ok parsedModule ->
            let
                interfaceModuleName =
                    Elm.Syntax.Module.moduleName (Elm.Syntax.Node.value parsedModule.moduleDefinition)

                outputUses =
                    consumers |> Maybe.andThen (elmMakeOutputUses interfaceModuleName)
            in
            (case
                parsedModule.declarations
                    -- TODO: Also share the 'map all functions' part with `mapJsonConvertersModuleText`
                    |> List.filterMap
                        (\declNode ->
                            case declarationWithRangeAsFunctionDeclaration declNode of
                                Nothing ->
                                    Nothing

                                Just (Elm.Syntax.Node.Node declarationRange declaration) ->
                                    case
                                        prepareReplaceFunctionInElmMakeModuleText
                                            dependencies
                                            outputUses
                                            sourceDirs
                                            sourceFiles
                                            ( moduleFilePath, parsedModule )
                                            declaration
                                    of
                                        Err err ->
                                            Just (Err (List.map (Elm.Syntax.Node.Node declarationRange) err))

                                        Ok declOk ->
                                            Just (Ok ( declarationRange, declOk ))
                        )
                    |> resultCombineConcatenatingErrors
             of
                Err err ->
                    Err (List.concat err)

                Ok functionsToReplaceFunction ->
                    let
                        generatedModuleTextWithoutModuleDeclaration : String
                        generatedModuleTextWithoutModuleDeclaration =
                            functionsToReplaceFunction
                                |> List.concatMap (Tuple.second >> .valueFunctionsTexts)
                                |> Set.fromList
                                |> Set.toList
                                |> String.join "\n\n"

                        generatedModuleName : Elm.Syntax.ModuleName.ModuleName
                        generatedModuleName =
                            interfaceModuleName ++ [ "Generated_ElmMake" ]

                        generatedModulePath : List String
                        generatedModulePath =
                            filePathFromElmModuleName sourceDirs generatedModuleName

                        generatedModuleText : String
                        generatedModuleText =
                            [ "module " ++ String.join "." generatedModuleName ++ " exposing (..)"
                            , generatedModuleTextWithoutModuleDeclaration
                            ]
                                |> String.join "\n\n"

                        appFiles : AppFiles
                        appFiles =
                            sourceFiles
                                |> updateFileContentAtPath
                                    (always (fileContentFromString generatedModuleText))
                                    generatedModulePath
                    in
                    case
                        functionsToReplaceFunction
                            |> listFoldlToAggregateResult
                                (\( declarationRange, replaceFunction ) previousAggregate ->
                                    replaceFunction.updateInterfaceModuleText { generatedModuleName = generatedModuleName } previousAggregate
                                        |> Result.mapError (Elm.Syntax.Node.Node declarationRange)
                                )
                                (addImportsInElmModuleText
                                    [ encodingModuleImportBytes
                                    , ( generatedModuleName, Nothing )
                                    ]
                                    moduleText
                                    |> Result.mapError (Elm.Syntax.Node.Node (syntaxRangeCoveringCompleteString moduleText))
                                )
                    of
                        Ok newModuleText ->
                            Ok
                                ( appFiles
                                , newModuleText
                                )

                        Err (Elm.Syntax.Node.Node errRange err) ->
                            Err
                                [ Elm.Syntax.Node.Node errRange (OtherCompilationError err) ]
            )
                |> Result.mapError (List.map (locatedInSourceFilesFromRange moduleFilePath))


locatedInSourceFilesFromRange : List String -> Elm.Syntax.Node.Node a -> LocatedInSourceFiles a
locatedInSourceFilesFromRange filePath (Elm.Syntax.Node.Node range a) =
    LocatedInSourceFiles
        { filePath = filePath
        , locationInModuleText = range
        }
        a


exposeAllInElmModuleInAppFiles : SourceDirectories -> List String -> AppFiles -> AppFiles
exposeAllInElmModuleInAppFiles sourceDirs moduleName appFiles =
    let
        moduleFilePath : List String
        moduleFilePath =
            filePathFromElmModuleName sourceDirs moduleName
    in
    case Common.assocListGet moduleFilePath appFiles of
        Nothing ->
            appFiles

        Just fileContent ->
            case stringFromFileContent fileContent of
                Nothing ->
                    appFiles

                Just originalModuleText ->
                    let
                        moduleText =
                            exposeAllInElmModule originalModuleText
                    in
                    appFiles
                        |> Common.assocListInsert
                            moduleFilePath
                            (fileContentFromString moduleText)


exposeAllInElmModule : String -> String
exposeAllInElmModule moduleText =
    case parseElmModuleText moduleText of
        Err _ ->
            moduleText

        Ok parsedModule ->
            let
                (Elm.Syntax.Node.Node _ moduleDefinition) =
                    parsedModule.moduleDefinition

                exposingListNode : Elm.Syntax.Node.Node Elm.Syntax.Exposing.Exposing
                exposingListNode =
                    case moduleDefinition of
                        Elm.Syntax.Module.NormalModule normalModule ->
                            normalModule.exposingList

                        Elm.Syntax.Module.PortModule portModule ->
                            portModule.exposingList

                        Elm.Syntax.Module.EffectModule effectModule ->
                            effectModule.exposingList

                (Elm.Syntax.Node.Node exposingListRange exposingList) =
                    exposingListNode
            in
            case exposingList of
                Elm.Syntax.Exposing.All _ ->
                    moduleText

                Elm.Syntax.Exposing.Explicit _ ->
                    replaceRangeInText exposingListRange (always "exposing (..)") moduleText


appendLineAndStringInLogFile : String -> AppFiles -> AppFiles
appendLineAndStringInLogFile logLine =
    updateFileContentAtPath
        (\fileContentBefore ->
            [ Maybe.withDefault (fileContentFromString "") fileContentBefore, fileContentFromString ("\n" ++ logLine) ]
                |> List.map Bytes.Encode.bytes
                |> Bytes.Encode.sequence
                |> Bytes.Encode.encode
        )
        [ "compilation-log.txt" ]


updateFileContentAtPath : (Maybe Bytes.Bytes -> Bytes.Bytes) -> List String -> AppFiles -> AppFiles
updateFileContentAtPath updateFileContent filePath appFiles =
    let
        fileContent : Bytes.Bytes
        fileContent =
            appFiles
                |> Common.assocListGet filePath
                |> updateFileContent
    in
    appFiles
        |> Common.assocListInsert filePath fileContent


type ElmTypeAnnotation
    = ChoiceElmType ( List String, String )
    | RecordElmType { fields : List ( String, ElmTypeAnnotation ) }
    | InstanceElmType { instantiated : ElmTypeAnnotation, arguments : List ElmTypeAnnotation }
    | TupleElmType (List ElmTypeAnnotation)
    | LeafElmType LeafElmTypeStruct
    | GenericType String
    | UnitType


type alias ElmChoiceTypeStruct =
    { parameters : List String
    , tags : List ( String, List ElmTypeAnnotation )
    }


type LeafElmTypeStruct
    = StringLeaf
    | IntLeaf
    | BoolLeaf
    | FloatLeaf
    | BytesLeaf
    | ListLeaf
    | ArrayLeaf
    | SetLeaf
    | MaybeLeaf
    | ResultLeaf
    | DictLeaf
    | JsonEncodeValueLeaf


parseElmFunctionTypeAndDependenciesRecursivelyFromAnnotation :
    List ( List String, SourceParsedElmModule )
    -> ( ( List String, Elm.Syntax.File.File ), Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation )
    -> Result (LocatedInSourceFiles String) ( List (Elm.Syntax.Node.Node ElmTypeAnnotation), List ( ( List String, String ), ElmChoiceTypeStruct ) )
parseElmFunctionTypeAndDependenciesRecursivelyFromAnnotation modules ( ( currentModuleFilePath, currentModule ), (Elm.Syntax.Node.Node typeAnnotationRange typeAnnotation) as typeAnnotationNode ) =
    case typeAnnotation of
        Elm.Syntax.TypeAnnotation.FunctionTypeAnnotation inputNode returnNode ->
            case
                parseElmFunctionTypeAndDependenciesRecursivelyFromAnnotation
                    modules
                    ( ( currentModuleFilePath, currentModule ), inputNode )
            of
                Ok ( parsedInput, parsedInputDeps ) ->
                    case
                        parseElmFunctionTypeAndDependenciesRecursivelyFromAnnotation
                            modules
                            ( ( currentModuleFilePath, currentModule ), returnNode )
                    of
                        Ok ( parsedReturn, parsedReturnDeps ) ->
                            Ok
                                ( parsedInput ++ parsedReturn
                                , List.concat [ parsedInputDeps, parsedReturnDeps ]
                                )

                        Err err ->
                            Err err

                Err err ->
                    Err err

        _ ->
            case
                parseElmTypeAndDependenciesRecursivelyFromAnnotation
                    modules
                    ( ( currentModuleFilePath, currentModule ), typeAnnotationNode )
            of
                Ok ( parsedType, parsedDeps ) ->
                    Ok
                        ( [ Elm.Syntax.Node.Node typeAnnotationRange parsedType ]
                        , parsedDeps
                        )

                Err err ->
                    Err err


parseElmTypeAndDependenciesRecursivelyFromAnnotation :
    List ( List String, SourceParsedElmModule )
    -> ( ( List String, Elm.Syntax.File.File ), Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation )
    -> Result (LocatedInSourceFiles String) ( ElmTypeAnnotation, List ( ( List String, String ), ElmChoiceTypeStruct ) )
parseElmTypeAndDependenciesRecursivelyFromAnnotation modules ( ( currentModuleFilePath, currentModule ), Elm.Syntax.Node.Node typeAnnotationRange typeAnnotation ) =
    case
        parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal
            { typesToIgnore = [] }
            modules
            ( currentModule, typeAnnotation )
    of
        Ok ok ->
            Ok ok

        Err err ->
            Err
                (LocatedInSourceFiles
                    { filePath = currentModuleFilePath
                    , locationInModuleText = typeAnnotationRange
                    }
                    err
                )


parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal :
    { typesToIgnore : List ( List String, String ) }
    -> List ( List String, SourceParsedElmModule )
    -> ( Elm.Syntax.File.File, Elm.Syntax.TypeAnnotation.TypeAnnotation )
    -> Result String ( ElmTypeAnnotation, List ( ( List String, String ), ElmChoiceTypeStruct ) )
parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal stack modules ( currentModule, typeAnnotation ) =
    case typeAnnotation of
        Elm.Syntax.TypeAnnotation.Typed instantiatedNode argumentsNodes ->
            parseElmTypeAndDependenciesRecursivelyFromAnnotationInternalTyped
                stack
                modules
                ( currentModule, ( instantiatedNode, argumentsNodes ) )

        Elm.Syntax.TypeAnnotation.Record fieldsNodes ->
            fieldsNodes
                |> Common.resultListMapCombine
                    (\(Elm.Syntax.Node.Node _ ( Elm.Syntax.Node.Node _ fieldName, Elm.Syntax.Node.Node _ fieldAnnotation )) ->
                        case
                            parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal
                                stack
                                modules
                                ( currentModule, fieldAnnotation )
                        of
                            Err error ->
                                Err
                                    ("Failed to parse annotation of field '"
                                        ++ fieldName
                                        ++ "': "
                                        ++ error
                                    )

                            Ok ( fieldType, fieldTypeDeps ) ->
                                Ok
                                    ( ( fieldName, fieldType )
                                    , fieldTypeDeps
                                    )
                    )
                |> Result.map listTupleSecondDictUnion
                |> Result.map
                    (\( fields, fieldsDependencies ) -> ( RecordElmType { fields = fields }, fieldsDependencies ))

        Elm.Syntax.TypeAnnotation.Tupled tupled ->
            tupled
                |> List.map (Elm.Syntax.Node.value >> Tuple.pair currentModule)
                |> Common.resultListMapCombine
                    (parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal stack modules)
                |> Result.map listTupleSecondDictUnion
                |> Result.map
                    (\( items, itemsDependencies ) -> ( TupleElmType items, itemsDependencies ))

        Elm.Syntax.TypeAnnotation.GenericType genericName ->
            Ok ( GenericType genericName, [] )

        Elm.Syntax.TypeAnnotation.Unit ->
            Ok ( UnitType, [] )

        Elm.Syntax.TypeAnnotation.FunctionTypeAnnotation _ _ ->
            Err "FunctionTypeAnnotation not implemented"

        Elm.Syntax.TypeAnnotation.GenericRecord _ _ ->
            Err "GenericRecord not implemented"


parseElmTypeAndDependenciesRecursivelyFromAnnotationInternalTyped :
    { typesToIgnore : List ( List String, String ) }
    -> List ( List String, SourceParsedElmModule )
    -> ( Elm.Syntax.File.File, ( Elm.Syntax.Node.Node ( Elm.Syntax.ModuleName.ModuleName, String ), List (Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation) ) )
    -> Result String ( ElmTypeAnnotation, List ( ( List String, String ), ElmChoiceTypeStruct ) )
parseElmTypeAndDependenciesRecursivelyFromAnnotationInternalTyped stack modules ( currentModule, ( Elm.Syntax.Node.Node _ instantiated, argumentsNodes ) ) =
    let
        ( instantiatedModuleAlias, instantiatedLocalName ) =
            instantiated

        instantiatedResult : Result String ( ElmTypeAnnotation, List ( ( List String, String ), ElmChoiceTypeStruct ), List String )
        instantiatedResult =
            case
                Common.assocListGet
                    (instantiatedModuleAlias ++ [ instantiatedLocalName ] |> String.join ".")
                    parseElmTypeLeavesNames
            of
                Just leaf ->
                    Ok ( LeafElmType leaf, [], [] )

                Nothing ->
                    let
                        maybeInstantiatedModule : Maybe Elm.Syntax.File.File
                        maybeInstantiatedModule =
                            if instantiatedModuleAlias == [] then
                                currentModule.imports
                                    |> Common.listMapFind
                                        (\(Elm.Syntax.Node.Node _ moduleImport) ->
                                            case moduleImport.exposingList of
                                                Nothing ->
                                                    Nothing

                                                Just (Elm.Syntax.Node.Node _ importExposing) ->
                                                    let
                                                        (Elm.Syntax.Node.Node _ importModuleName) =
                                                            moduleImport.moduleName

                                                        containsMatchingExposition : Bool
                                                        containsMatchingExposition =
                                                            case importExposing of
                                                                Elm.Syntax.Exposing.All _ ->
                                                                    -- TODO: Add lookup into that module
                                                                    False

                                                                Elm.Syntax.Exposing.Explicit topLevelExpositions ->
                                                                    topLevelExpositions
                                                                        |> List.any
                                                                            (\(Elm.Syntax.Node.Node _ topLevelExpose) ->
                                                                                case topLevelExpose of
                                                                                    Elm.Syntax.Exposing.InfixExpose _ ->
                                                                                        False

                                                                                    Elm.Syntax.Exposing.FunctionExpose _ ->
                                                                                        False

                                                                                    Elm.Syntax.Exposing.TypeOrAliasExpose typeOrAliasExpose ->
                                                                                        typeOrAliasExpose == instantiatedLocalName

                                                                                    Elm.Syntax.Exposing.TypeExpose typeExpose ->
                                                                                        typeExpose.name == instantiatedLocalName
                                                                            )
                                                    in
                                                    if containsMatchingExposition then
                                                        case findModuleByName importModuleName modules of
                                                            Nothing ->
                                                                Nothing

                                                            Just ( _, instantiatedModule ) ->
                                                                Just instantiatedModule.parsedSyntax

                                                    else
                                                        Nothing
                                        )
                                    |> Maybe.withDefault currentModule
                                    |> Just

                            else
                                case
                                    Common.listFind
                                        (\(Elm.Syntax.Node.Node _ moduleImport) ->
                                            case moduleImport.moduleAlias of
                                                Just (Elm.Syntax.Node.Node _ moduleAlias) ->
                                                    moduleAlias == instantiatedModuleAlias

                                                Nothing ->
                                                    let
                                                        (Elm.Syntax.Node.Node _ instantiatedModuleName) =
                                                            moduleImport.moduleName
                                                    in
                                                    instantiatedModuleName == instantiatedModuleAlias
                                        )
                                        currentModule.imports
                                of
                                    Nothing ->
                                        Nothing

                                    Just (Elm.Syntax.Node.Node _ matchingImport) ->
                                        let
                                            (Elm.Syntax.Node.Node _ importModuleName) =
                                                matchingImport.moduleName
                                        in
                                        case findModuleByName importModuleName modules of
                                            Nothing ->
                                                Nothing

                                            Just ( _, instantiatedModule ) ->
                                                Just instantiatedModule.parsedSyntax
                    in
                    case maybeInstantiatedModule of
                        Nothing ->
                            Err
                                ("Did not find referenced module '"
                                    ++ String.join "." instantiatedModuleAlias
                                    ++ "'"
                                    ++ "("
                                    ++ String.fromInt (List.length currentModule.imports)
                                    ++ " imports: "
                                    ++ String.join ", "
                                        (List.map
                                            (\(Elm.Syntax.Node.Node _ imp) ->
                                                let
                                                    (Elm.Syntax.Node.Node _ impModuleName) =
                                                        imp.moduleName
                                                in
                                                String.join "." impModuleName
                                            )
                                            currentModule.imports
                                        )
                                    ++ ", "
                                    ++ String.fromInt (List.length modules)
                                    ++ " available modules: "
                                    ++ String.join ", "
                                        (List.map
                                            (\( availableModuleName, _ ) ->
                                                String.join "." availableModuleName
                                            )
                                            modules
                                        )
                                    ++ ")"
                                )

                        Just instantiatedModule ->
                            case
                                instantiatedModule.declarations
                                    |> Common.listMapFind
                                        (\(Elm.Syntax.Node.Node _ declaration) ->
                                            case declaration of
                                                Elm.Syntax.Declaration.AliasDeclaration aliasDeclaration ->
                                                    let
                                                        (Elm.Syntax.Node.Node _ aliasDeclarationName) =
                                                            aliasDeclaration.name
                                                    in
                                                    if aliasDeclarationName /= instantiatedLocalName then
                                                        Nothing

                                                    else
                                                        Just (AliasDeclaration aliasDeclaration)

                                                Elm.Syntax.Declaration.CustomTypeDeclaration choiceTypeDeclaration ->
                                                    let
                                                        (Elm.Syntax.Node.Node _ choiceTypeDeclarationName) =
                                                            choiceTypeDeclaration.name
                                                    in
                                                    if choiceTypeDeclarationName /= instantiatedLocalName then
                                                        Nothing

                                                    else
                                                        Just (ChoiceTypeDeclaration choiceTypeDeclaration)

                                                _ ->
                                                    Nothing
                                        )
                            of
                                Nothing ->
                                    Err
                                        ("Did not find declaration of '"
                                            ++ instantiatedLocalName
                                            ++ "' in module '"
                                            ++ String.join "." instantiatedModuleAlias
                                            ++ "'"
                                        )

                                Just declaration ->
                                    case declaration of
                                        AliasDeclaration aliasDeclaration ->
                                            let
                                                (Elm.Syntax.Node.Node _ aliasDeclarationName) =
                                                    aliasDeclaration.name

                                                (Elm.Syntax.Node.Node _ aliasDeclarationTypeAnnotation) =
                                                    aliasDeclaration.typeAnnotation
                                            in
                                            case
                                                parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal
                                                    stack
                                                    modules
                                                    ( instantiatedModule, aliasDeclarationTypeAnnotation )
                                            of
                                                Err error ->
                                                    Err
                                                        ("Failed to parse alias '"
                                                            ++ aliasDeclarationName
                                                            ++ "' type annotation: "
                                                            ++ error
                                                        )

                                                Ok ( aliasedType, aliasedTypeDeps ) ->
                                                    Ok
                                                        ( aliasedType
                                                        , aliasedTypeDeps
                                                        , aliasDeclaration.generics |> List.map Elm.Syntax.Node.value
                                                        )

                                        ChoiceTypeDeclaration choiceTypeDeclaration ->
                                            let
                                                (Elm.Syntax.Node.Node _ moduleDefinition) =
                                                    instantiatedModule.moduleDefinition

                                                choiceTypeDeclarationModuleName : List String
                                                choiceTypeDeclarationModuleName =
                                                    Elm.Syntax.Module.moduleName moduleDefinition

                                                (Elm.Syntax.Node.Node _ choiceTypeDeclarationLocalName) =
                                                    choiceTypeDeclaration.name

                                                choiceTypeDeclarationName : ( List String, String )
                                                choiceTypeDeclarationName =
                                                    ( choiceTypeDeclarationModuleName, choiceTypeDeclarationLocalName )

                                                genericsNames : List String
                                                genericsNames =
                                                    choiceTypeDeclaration.generics
                                                        |> List.map Elm.Syntax.Node.value
                                            in
                                            if List.member choiceTypeDeclarationName stack.typesToIgnore then
                                                Ok
                                                    ( ChoiceElmType choiceTypeDeclarationName
                                                    , []
                                                    , genericsNames
                                                    )

                                            else
                                                choiceTypeDeclaration.constructors
                                                    |> Common.resultListMapCombine
                                                        (\(Elm.Syntax.Node.Node _ constructor) ->
                                                            let
                                                                (Elm.Syntax.Node.Node _ constructorName) =
                                                                    constructor.name
                                                            in
                                                            case
                                                                Common.resultListMapCombine
                                                                    (\(Elm.Syntax.Node.Node _ constructorArgument) ->
                                                                        parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal
                                                                            { typesToIgnore =
                                                                                List.concat
                                                                                    [ [ choiceTypeDeclarationName ]
                                                                                    , stack.typesToIgnore
                                                                                    ]
                                                                            }
                                                                            modules
                                                                            ( instantiatedModule, constructorArgument )
                                                                    )
                                                                    constructor.arguments
                                                            of
                                                                Err err ->
                                                                    Err
                                                                        ("Failed to parse arguments of constructor '"
                                                                            ++ constructorName
                                                                            ++ "': "
                                                                            ++ err
                                                                        )

                                                                Ok beforeUnion ->
                                                                    let
                                                                        ( argumentsTypes, argumentsDeps ) =
                                                                            listTupleSecondDictUnion beforeUnion
                                                                    in
                                                                    Ok
                                                                        ( ( constructorName
                                                                          , argumentsTypes
                                                                          )
                                                                        , argumentsDeps
                                                                        )
                                                        )
                                                    |> Result.map listTupleSecondDictUnion
                                                    |> Result.map
                                                        (\( constructors, constructorsDeps ) ->
                                                            ( ChoiceElmType choiceTypeDeclarationName
                                                            , List.concat
                                                                [ constructorsDeps
                                                                , [ ( choiceTypeDeclarationName
                                                                    , { parameters = genericsNames
                                                                      , tags = constructors
                                                                      }
                                                                    )
                                                                  ]
                                                                ]
                                                            , genericsNames
                                                            )
                                                        )
    in
    case instantiatedResult of
        Err err ->
            Err err

        Ok ( instantiatedType, instantiatedDependencies, genericsNames ) ->
            case
                Common.resultListMapCombine
                    (\(Elm.Syntax.Node.Node _ argumentTypeAnnotation) ->
                        parseElmTypeAndDependenciesRecursivelyFromAnnotationInternal
                            stack
                            modules
                            ( currentModule, argumentTypeAnnotation )
                    )
                    argumentsNodes
            of
                Err err ->
                    Err
                        ("Failed to parse type arguments of '"
                            ++ instantiatedLocalName
                            ++ "': "
                            ++ err
                        )

                Ok beforeUnion ->
                    let
                        ( instanceArguments, instanceArgumentsDeps ) =
                            listTupleSecondDictUnion beforeUnion
                    in
                    if instanceArguments == [] then
                        Ok ( instantiatedType, instantiatedDependencies )

                    else
                        case instantiatedType of
                            RecordElmType recordType ->
                                if List.length genericsNames /= List.length instanceArguments then
                                    Err "Failed to concretize record instance: Mismatch between lengths of genericsNames and instanceArguments"

                                else
                                    case
                                        tryConcretizeRecordInstance
                                            (CompileElmAppListExtra.zip genericsNames instanceArguments)
                                            recordType
                                    of
                                        Err err ->
                                            Err
                                                ("Failed to concretize record instance: "
                                                    ++ err
                                                )

                                        Ok concretizedRecord ->
                                            Ok
                                                ( RecordElmType concretizedRecord
                                                , List.concat
                                                    [ instanceArgumentsDeps
                                                    , instantiatedDependencies
                                                    ]
                                                )

                            _ ->
                                Ok
                                    ( InstanceElmType
                                        { instantiated = instantiatedType
                                        , arguments = instanceArguments
                                        }
                                    , List.concat
                                        [ instanceArgumentsDeps
                                        , instantiatedDependencies
                                        ]
                                    )


tryConcretizeRecordInstance :
    List ( String, ElmTypeAnnotation )
    -> { fields : List ( String, ElmTypeAnnotation ) }
    -> Result String { fields : List ( String, ElmTypeAnnotation ) }
tryConcretizeRecordInstance typeArguments recordType =
    let
        tryConcretizeFieldType : ElmTypeAnnotation -> Result String ElmTypeAnnotation
        tryConcretizeFieldType fieldType =
            case fieldType of
                GenericType genericName ->
                    case Common.assocListGet genericName typeArguments of
                        Nothing ->
                            Err ("Did not find type for '" ++ genericName ++ "'")

                        Just typeArgument ->
                            Ok typeArgument

                InstanceElmType instanceElmType ->
                    case tryConcretizeFieldType instanceElmType.instantiated of
                        Err err ->
                            Err ("Failed to concretize instantiated: " ++ err)

                        Ok concreteInstantiated ->
                            instanceElmType.arguments
                                |> Common.resultListIndexedMapCombine
                                    (\( argIndex, argVal ) ->
                                        case tryConcretizeFieldType argVal of
                                            Ok ok ->
                                                Ok ok

                                            Err err ->
                                                Err
                                                    ("Failed to concretize instance argument "
                                                        ++ String.fromInt argIndex
                                                        ++ ": "
                                                        ++ err
                                                    )
                                    )
                                |> Result.map
                                    (\concreteArguments ->
                                        InstanceElmType
                                            { instantiated = concreteInstantiated
                                            , arguments = concreteArguments
                                            }
                                    )

                TupleElmType tupleElmType ->
                    tupleElmType
                        |> Common.resultListIndexedMapCombine
                            (\( argIndex, argVal ) ->
                                case tryConcretizeFieldType argVal of
                                    Ok ok ->
                                        Ok ok

                                    Err err ->
                                        Err
                                            ("Failed to concretize tuple element "
                                                ++ String.fromInt argIndex
                                                ++ ": "
                                                ++ err
                                            )
                            )
                        |> Result.map TupleElmType

                RecordElmType recordElmType ->
                    case
                        recordElmType.fields
                            |> Common.resultListMapCombine
                                (\( fieldName, innerFieldType ) ->
                                    case tryConcretizeFieldType innerFieldType of
                                        Err err ->
                                            Err ("Failed to concretize field " ++ fieldName ++ ": " ++ err)

                                        Ok concretizedFieldType ->
                                            Ok ( fieldName, concretizedFieldType )
                                )
                    of
                        Err err ->
                            Err err

                        Ok fields ->
                            Ok (RecordElmType { fields = fields })

                _ ->
                    Ok fieldType
    in
    case
        recordType.fields
            |> Common.resultListMapCombine
                (\( fieldName, fieldType ) ->
                    case tryConcretizeFieldType fieldType of
                        Err err ->
                            Err err

                        Ok concretizedFieldType ->
                            Ok ( fieldName, concretizedFieldType )
                )
    of
        Err err ->
            Err err

        Ok fields ->
            Ok { fields = fields }


jsonConverterExpressionFromType :
    { encodeValueExpression : String, typeArgLocalName : String }
    -> ( ElmTypeAnnotation, List ElmTypeAnnotation )
    -> { encodeExpression : String, decodeExpression : String }
jsonConverterExpressionFromType { encodeValueExpression, typeArgLocalName } ( typeAnnotation, typeArguments ) =
    let
        typeArgumentsExpressions : List { encode : String, decode : String }
        typeArgumentsExpressions =
            typeArguments
                |> List.map
                    (\typeArgument ->
                        let
                            typeArgumentExpressions : { encodeExpression : String, decodeExpression : String }
                            typeArgumentExpressions =
                                jsonConverterExpressionFromType
                                    { encodeValueExpression = typeArgLocalName
                                    , typeArgLocalName = typeArgLocalName ++ "_"
                                    }
                                    ( typeArgument, [] )

                            decode : String
                            decode =
                                if String.contains " " typeArgumentExpressions.decodeExpression then
                                    "(" ++ typeArgumentExpressions.decodeExpression ++ ")"

                                else
                                    typeArgumentExpressions.decodeExpression
                        in
                        { encode =
                            "(\\"
                                ++ typeArgLocalName
                                ++ " -> "
                                ++ typeArgumentExpressions.encodeExpression
                                ++ ")"
                        , decode = decode
                        }
                    )

        typeArgumentsEncodeExpressionsText : String
        typeArgumentsEncodeExpressionsText =
            typeArgumentsExpressions
                |> List.map .encode
                |> String.join " "

        typeArgumentsDecodeExpressionsText : String
        typeArgumentsDecodeExpressionsText =
            typeArgumentsExpressions
                |> List.map .decode
                |> String.join " "

        continueWithAtomInJsonCore : String -> { encodeExpression : String, decodeExpression : String }
        continueWithAtomInJsonCore atomName =
            { encodeExpression =
                [ "Json.Encode." ++ atomName
                , typeArgumentsEncodeExpressionsText
                , encodeValueExpression
                ]
                    |> List.filter (String.isEmpty >> not)
                    |> String.join " "
            , decodeExpression =
                String.trim ("Json.Decode." ++ atomName ++ " " ++ typeArgumentsDecodeExpressionsText)
            }

        continueWithLocalNameAndCommonPrefix : String -> { encodeExpression : String, decodeExpression : String }
        continueWithLocalNameAndCommonPrefix localName =
            { encodeExpression =
                [ jsonEncodeFunctionNamePrefix ++ localName
                , typeArgumentsEncodeExpressionsText
                , encodeValueExpression
                ]
                    |> List.filter (String.isEmpty >> not)
                    |> String.join " "
            , decodeExpression =
                String.trim (jsonDecodeFunctionNamePrefix ++ localName ++ " " ++ typeArgumentsDecodeExpressionsText)
            }
    in
    case typeAnnotation of
        ChoiceElmType choice ->
            let
                typeNameRepresentation : String
                typeNameRepresentation =
                    jsonConverterFunctionNameCommonPartFromTypeName choice
            in
            { encodeExpression =
                [ jsonEncodeFunctionNamePrefix ++ typeNameRepresentation
                , typeArgumentsEncodeExpressionsText
                , encodeValueExpression
                ]
                    |> List.filter (String.isEmpty >> not)
                    |> String.join " "
            , decodeExpression =
                String.trim
                    (jsonDecodeFunctionNamePrefix
                        ++ typeNameRepresentation
                        ++ " "
                        ++ typeArgumentsDecodeExpressionsText
                    )
            }

        RecordElmType record ->
            if record.fields == [] then
                { encodeExpression = "Json.Encode.object []"
                , decodeExpression = "Json.Decode.succeed {}"
                }

            else
                let
                    fieldsExpressions : List { fieldName : String, encode : String, decode : String }
                    fieldsExpressions =
                        record.fields
                            |> List.map
                                (\( fieldName, fieldType ) ->
                                    let
                                        fieldExpression =
                                            jsonConverterExpressionFromType
                                                { encodeValueExpression = encodeValueExpression ++ "." ++ fieldName
                                                , typeArgLocalName = typeArgLocalName
                                                }
                                                ( fieldType, [] )
                                    in
                                    { fieldName = fieldName
                                    , encode =
                                        "( \""
                                            ++ fieldName
                                            ++ "\"\n  , "
                                            ++ String.trimLeft (indentElmCodeLines 1 fieldExpression.encodeExpression)
                                            ++ "\n  )"
                                    , decode = fieldExpression.decodeExpression
                                    }
                                )

                    decodeMap : String
                    decodeMap =
                        "(\\"
                            ++ (record.fields |> List.map Tuple.first |> String.join " ")
                            ++ " -> { "
                            ++ (record.fields
                                    |> List.map (\( fieldName, _ ) -> fieldName ++ " = " ++ fieldName)
                                    |> String.join ", "
                               )
                            ++ " })"

                    decodeFieldsLines : List String
                    decodeFieldsLines =
                        fieldsExpressions
                            |> List.map
                                (\field ->
                                    let
                                        fieldDecode : String
                                        fieldDecode =
                                            if field.decode |> String.contains " " then
                                                "( " ++ field.decode ++ "\n)"

                                            else
                                                field.decode

                                        alternateFieldNames : List String
                                        alternateFieldNames =
                                            [ firstCharToUpperCase field.fieldName ]

                                        fieldMapLines =
                                            [ "( jsonDecode_field_withAlternateNames "
                                                ++ stringExpressionFromString field.fieldName
                                            , [ "["
                                              , alternateFieldNames
                                                    |> List.map stringExpressionFromString
                                                    |> String.join ", "
                                              , "]"
                                              ]
                                                |> String.join " "
                                                |> indentElmCodeLines 1
                                            , indentElmCodeLines 1 fieldDecode
                                            , ")"
                                            ]
                                    in
                                    "|> jsonDecode_andMap\n"
                                        ++ (fieldMapLines |> String.join "\n" |> indentElmCodeLines 1)
                                )

                    encodeListExpression : String
                    encodeListExpression =
                        "[ "
                            ++ (fieldsExpressions |> List.map .encode |> String.join "\n, ")
                            ++ "\n]"
                in
                { encodeExpression =
                    [ "Json.Encode.object"
                    , indentElmCodeLines 1 encodeListExpression
                    ]
                        |> String.join "\n"
                , decodeExpression =
                    "Json.Decode.succeed "
                        ++ decodeMap
                        ++ "\n"
                        ++ (decodeFieldsLines |> String.join "\n" |> indentElmCodeLines 1)
                }

        InstanceElmType instance ->
            jsonConverterExpressionFromType
                { encodeValueExpression = encodeValueExpression, typeArgLocalName = typeArgLocalName }
                ( instance.instantiated, instance.arguments )

        TupleElmType tuple ->
            let
                itemsNames : List String
                itemsNames =
                    List.range 0 (List.length tuple - 1)
                        |> List.map (String.fromInt >> (++) "item_")

                decodeMap : String
                decodeMap =
                    "(\\" ++ (itemsNames |> String.join " ") ++ " -> ( " ++ (itemsNames |> String.join ", ") ++ " ))"

                getItemFunctionFromIndex : Int -> String
                getItemFunctionFromIndex itemIndex =
                    "(\\( " ++ (itemsNames |> String.join ", ") ++ " ) -> item_" ++ String.fromInt itemIndex ++ ")"

                itemsExpressions : List { localName : String, encode : String, decode : String }
                itemsExpressions =
                    tuple
                        |> List.indexedMap
                            (\i itemType ->
                                let
                                    localName : String
                                    localName =
                                        "item_" ++ String.fromInt i

                                    getItemFunction : String
                                    getItemFunction =
                                        getItemFunctionFromIndex i

                                    itemExpression : { encodeExpression : String, decodeExpression : String }
                                    itemExpression =
                                        jsonConverterExpressionFromType
                                            { encodeValueExpression =
                                                "("
                                                    ++ getItemFunction
                                                    ++ " "
                                                    ++ encodeValueExpression
                                                    ++ ")"
                                            , typeArgLocalName = typeArgLocalName
                                            }
                                            ( itemType, [] )

                                    itemDecodeExpr : String
                                    itemDecodeExpr =
                                        if String.contains " " itemExpression.decodeExpression then
                                            "(" ++ itemExpression.decodeExpression ++ ")"

                                        else
                                            itemExpression.decodeExpression
                                in
                                { localName = localName
                                , encode = itemExpression.encodeExpression
                                , decode = "(Json.Decode.index " ++ String.fromInt i ++ " " ++ itemDecodeExpr ++ ")"
                                }
                            )

                encodeListExpression : String
                encodeListExpression =
                    "[ "
                        ++ (itemsExpressions |> List.map .encode |> String.join "\n, ")
                        ++ "\n]"
            in
            { encodeExpression =
                "Json.Encode.list identity\n"
                    ++ indentElmCodeLines 1 encodeListExpression
            , decodeExpression =
                "Json.Decode.map"
                    ++ String.fromInt (List.length tuple)
                    ++ " "
                    ++ decodeMap
                    ++ "\n"
                    ++ (itemsExpressions |> List.map .decode |> String.join "\n" |> indentElmCodeLines 1)
            }

        GenericType name ->
            let
                functionsNames : { encodeName : String, decodeName : String }
                functionsNames =
                    jsonConverterFunctionNameFromTypeParameterName name
            in
            { encodeExpression = functionsNames.encodeName ++ " " ++ encodeValueExpression
            , decodeExpression = functionsNames.decodeName
            }

        UnitType ->
            { encodeExpression = "Json.Encode.list (always (Json.Encode.object [])) []"
            , decodeExpression = "Json.Decode.succeed ()"
            }

        LeafElmType leaf ->
            case leaf of
                StringLeaf ->
                    continueWithAtomInJsonCore "string"

                IntLeaf ->
                    continueWithAtomInJsonCore "int"

                BoolLeaf ->
                    continueWithAtomInJsonCore "bool"

                FloatLeaf ->
                    continueWithAtomInJsonCore "float"

                BytesLeaf ->
                    { encodeExpression = "json_encode_Bytes " ++ encodeValueExpression
                    , decodeExpression = "json_decode_Bytes"
                    }

                ListLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertListFunctionNameCommonPart

                ArrayLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertArrayFunctionNameCommonPart

                SetLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertSetFunctionNameCommonPart

                ResultLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertResultFunctionNameCommonPart

                MaybeLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertMaybeFunctionNameCommonPart

                DictLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertDictFunctionNameCommonPart

                JsonEncodeValueLeaf ->
                    { encodeExpression = encodeValueExpression
                    , decodeExpression = "Json.Decode.value"
                    }


firstCharToUpperCase : String -> String
firstCharToUpperCase string =
    case String.uncons string of
        Nothing ->
            ""

        Just ( firstChar, rest ) ->
            String.fromChar (Char.toUpper firstChar) ++ rest


jsonConverterFunctionFromChoiceType :
    { choiceTypeName : ( List String, String ), encodeValueExpression : String, typeArgLocalName : String }
    -> ElmChoiceTypeStruct
    -> { encodeFunction : { name : String, text : String }, decodeFunction : { name : String, text : String } }
jsonConverterFunctionFromChoiceType { choiceTypeName, encodeValueExpression, typeArgLocalName } choiceType =
    let
        encodeParametersText : String
        encodeParametersText =
            choiceType.parameters
                |> List.map (jsonConverterFunctionNameFromTypeParameterName >> .encodeName)
                |> String.join " "

        decodeParametersText : String
        decodeParametersText =
            choiceType.parameters
                |> List.map (jsonConverterFunctionNameFromTypeParameterName >> .decodeName)
                |> String.join " "

        ( choiceTypeModuleName, _ ) =
            choiceTypeName

        moduleName : String
        moduleName =
            String.join "." choiceTypeModuleName

        typeNameRepresentation : String
        typeNameRepresentation =
            jsonConverterFunctionNameCommonPartFromTypeName choiceTypeName

        tagsExpressions : List { encode : String, decode : String }
        tagsExpressions =
            choiceType.tags
                |> List.sortBy Tuple.first
                |> List.map
                    (\( tagName, tagParameters ) ->
                        let
                            tagParametersExpressions =
                                tagParameters
                                    |> List.indexedMap
                                        (\i tagParamType ->
                                            let
                                                argumentLocalName : String
                                                argumentLocalName =
                                                    "tagArgument" ++ String.fromInt i

                                                tagParamExpr : { encodeExpression : String, decodeExpression : String }
                                                tagParamExpr =
                                                    jsonConverterExpressionFromType
                                                        { encodeValueExpression = argumentLocalName
                                                        , typeArgLocalName = typeArgLocalName
                                                        }
                                                        ( tagParamType, [] )
                                            in
                                            { localName = argumentLocalName
                                            , encode = tagParamExpr.encodeExpression
                                            , decode = tagParamExpr.decodeExpression
                                            }
                                        )

                            decodeInField : String
                            decodeInField =
                                if tagParametersExpressions == [] then
                                    "jsonDecodeSucceedWhenNotNull " ++ moduleName ++ "." ++ tagName

                                else
                                    "Json.Decode.lazy (\\_ -> Json.Decode.map"
                                        ++ (if List.length tagParametersExpressions == 1 then
                                                ""

                                            else
                                                String.fromInt (List.length tagParametersExpressions)
                                           )
                                        ++ " "
                                        ++ moduleName
                                        ++ "."
                                        ++ tagName
                                        ++ " "
                                        ++ (tagParametersExpressions
                                                |> List.indexedMap
                                                    (\i tagParamExpr ->
                                                        let
                                                            tagParamDecodeExpr =
                                                                if String.contains " " tagParamExpr.decode then
                                                                    "(" ++ tagParamExpr.decode ++ ")"

                                                                else
                                                                    tagParamExpr.decode
                                                        in
                                                        "(Json.Decode.index "
                                                            ++ String.fromInt i
                                                            ++ " "
                                                            ++ tagParamDecodeExpr
                                                            ++ ")"
                                                    )
                                                |> String.join " "
                                           )
                                        ++ ")"

                            encodeArguments : String
                            encodeArguments =
                                tagParametersExpressions
                                    |> List.map .localName
                                    |> String.join " "

                            encodeFirstLine : String
                            encodeFirstLine =
                                [ moduleName ++ "." ++ tagName
                                , encodeArguments
                                , "->"
                                ]
                                    |> List.filter (String.isEmpty >> not)
                                    |> String.join " "

                            encodeSecondLine : String
                            encodeSecondLine =
                                "Json.Encode.object [ ( \""
                                    ++ tagName
                                    ++ "\", Json.Encode.list identity ["
                                    ++ (if tagParametersExpressions == [] then
                                            ""

                                        else
                                            " " ++ (tagParametersExpressions |> List.map .encode |> String.join ", ") ++ " "
                                       )
                                    ++ "] ) ]"
                        in
                        { encode =
                            [ encodeFirstLine
                            , indentElmCodeLines 1 encodeSecondLine
                            ]
                                |> String.join "\n"
                        , decode = "Json.Decode.field \"" ++ tagName ++ "\" (" ++ decodeInField ++ ")"
                        }
                    )

        encodeListExpression : String
        encodeListExpression =
            tagsExpressions |> List.map .encode |> String.join "\n"

        encodeExpression : String
        encodeExpression =
            [ "case " ++ encodeValueExpression ++ " of"
            , indentElmCodeLines 1 encodeListExpression
            ]
                |> String.join "\n"

        decodeListExpression : String
        decodeListExpression =
            "[ "
                ++ (tagsExpressions |> List.map .decode |> String.join "\n, ")
                ++ "\n]"

        decodeExpression : String
        decodeExpression =
            [ "Json.Decode.oneOf"
            , indentElmCodeLines 1 decodeListExpression
            ]
                |> String.join "\n"

        encodeFunctionName : String
        encodeFunctionName =
            jsonEncodeFunctionNamePrefix ++ typeNameRepresentation

        decodeFunctionName : String
        decodeFunctionName =
            jsonDecodeFunctionNamePrefix ++ typeNameRepresentation
    in
    { encodeFunction =
        { name = encodeFunctionName
        , text =
            [ [ encodeFunctionName
              , encodeParametersText
              , encodeValueExpression
              , "="
              ]
                |> List.filter (String.isEmpty >> not)
                |> String.join " "
            , indentElmCodeLines 1 encodeExpression
            ]
                |> String.join "\n"
        }
    , decodeFunction =
        { name = decodeFunctionName
        , text =
            [ [ decodeFunctionName
              , decodeParametersText
              , "="
              ]
                |> List.filter (String.isEmpty >> not)
                |> String.join " "
            , indentElmCodeLines 1 decodeExpression
            ]
                |> String.join "\n"
        }
    }


estimateJsonEncodeLengthExpressionFromType :
    { encodeValueExpression : String, typeArgLocalName : String }
    -> ( ElmTypeAnnotation, List ElmTypeAnnotation )
    -> { estimateExpression : String }
estimateJsonEncodeLengthExpressionFromType { encodeValueExpression, typeArgLocalName } ( typeAnnotation, typeArguments ) =
    let
        typeArgumentsExpressions : List { encode : String }
        typeArgumentsExpressions =
            typeArguments
                |> List.map
                    (\typeArgument ->
                        let
                            typeArgumentExpressions =
                                estimateJsonEncodeLengthExpressionFromType
                                    { encodeValueExpression = typeArgLocalName
                                    , typeArgLocalName = typeArgLocalName ++ "_"
                                    }
                                    ( typeArgument, [] )
                        in
                        { encode =
                            "(\\"
                                ++ typeArgLocalName
                                ++ " -> "
                                ++ typeArgumentExpressions.estimateExpression
                                ++ ")"
                        }
                    )

        typeArgumentsEncodeExpressionsText : String
        typeArgumentsEncodeExpressionsText =
            typeArgumentsExpressions
                |> List.map .encode
                |> String.join " "

        continueWithLocalNameAndCommonPrefix : String -> { estimateExpression : String }
        continueWithLocalNameAndCommonPrefix localName =
            { estimateExpression =
                [ estimateJsonEncodeLengthFunctionNamePrefix ++ localName
                , typeArgumentsEncodeExpressionsText
                , encodeValueExpression
                ]
                    |> List.filter (String.isEmpty >> not)
                    |> String.join " "
            }
    in
    case typeAnnotation of
        ChoiceElmType choice ->
            let
                typeNameRepresentation : String
                typeNameRepresentation =
                    jsonConverterFunctionNameCommonPartFromTypeName choice
            in
            { estimateExpression =
                [ estimateJsonEncodeLengthFunctionNamePrefix ++ typeNameRepresentation
                , typeArgumentsEncodeExpressionsText
                , encodeValueExpression
                ]
                    |> List.filter (String.isEmpty >> not)
                    |> String.join " "
            }

        RecordElmType record ->
            let
                fieldsExpressions =
                    record.fields
                        |> List.map
                            (\( fieldName, fieldType ) ->
                                let
                                    fieldExpression =
                                        estimateJsonEncodeLengthExpressionFromType
                                            { encodeValueExpression = encodeValueExpression ++ "." ++ fieldName
                                            , typeArgLocalName = typeArgLocalName
                                            }
                                            ( fieldType, [] )
                                in
                                { fieldName = fieldName
                                , encode =
                                    "( "
                                        ++ String.fromInt (String.length fieldName + 3)
                                        ++ "\n + "
                                        ++ String.trimLeft (indentElmCodeLines 1 fieldExpression.estimateExpression)
                                        ++ "\n  )"
                                }
                            )

                estimateListExpression : String
                estimateListExpression =
                    "[ "
                        ++ (fieldsExpressions |> List.map .encode |> String.join "\n, ")
                        ++ "\n]"
            in
            { estimateExpression =
                [ "List.sum"
                , indentElmCodeLines 1 estimateListExpression
                , " + 3"
                ]
                    |> String.join "\n"
            }

        InstanceElmType instance ->
            estimateJsonEncodeLengthExpressionFromType
                { encodeValueExpression = encodeValueExpression, typeArgLocalName = typeArgLocalName }
                ( instance.instantiated, instance.arguments )

        TupleElmType tuple ->
            let
                itemsNames =
                    List.range 0 (List.length tuple - 1)
                        |> List.map (String.fromInt >> (++) "item_")

                getItemFunctionFromIndex itemIndex =
                    "(\\( " ++ (itemsNames |> String.join ", ") ++ " ) -> item_" ++ String.fromInt itemIndex ++ ")"

                itemsExpressions =
                    tuple
                        |> List.indexedMap
                            (\i itemType ->
                                let
                                    localName =
                                        "item_" ++ String.fromInt i

                                    getItemFunction =
                                        getItemFunctionFromIndex i

                                    itemExpression =
                                        estimateJsonEncodeLengthExpressionFromType
                                            { encodeValueExpression =
                                                "("
                                                    ++ getItemFunction
                                                    ++ " "
                                                    ++ encodeValueExpression
                                                    ++ ")"
                                            , typeArgLocalName = typeArgLocalName
                                            }
                                            ( itemType, [] )
                                in
                                { localName = localName
                                , encode = itemExpression.estimateExpression
                                }
                            )

                estimateListExpression =
                    "[ "
                        ++ (itemsExpressions |> List.map .encode |> String.join "\n, ")
                        ++ "\n]"
            in
            { estimateExpression =
                [ "List.sum"
                , indentElmCodeLines 1 estimateListExpression
                ]
                    |> String.join "\n"
            }

        GenericType name ->
            let
                functionsNames : { encodeName : String, decodeName : String }
                functionsNames =
                    jsonConverterFunctionNameFromTypeParameterName name
            in
            { estimateExpression = functionsNames.encodeName ++ " " ++ encodeValueExpression
            }

        UnitType ->
            { estimateExpression = "3"
            }

        LeafElmType leaf ->
            case leaf of
                StringLeaf ->
                    { estimateExpression = "String.length " ++ encodeValueExpression
                    }

                IntLeaf ->
                    { estimateExpression = "estimateJsonEncodeLength_int " ++ encodeValueExpression
                    }

                BoolLeaf ->
                    { estimateExpression = "2"
                    }

                FloatLeaf ->
                    { estimateExpression = "17"
                    }

                BytesLeaf ->
                    { estimateExpression = "Bytes.width " ++ encodeValueExpression
                    }

                ListLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertListFunctionNameCommonPart

                ArrayLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertArrayFunctionNameCommonPart

                SetLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertSetFunctionNameCommonPart

                ResultLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertResultFunctionNameCommonPart

                MaybeLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertMaybeFunctionNameCommonPart

                DictLeaf ->
                    continueWithLocalNameAndCommonPrefix jsonConvertDictFunctionNameCommonPart

                JsonEncodeValueLeaf ->
                    { estimateExpression = "String.length (Json.Encode.encode 0 " ++ encodeValueExpression ++ ")"
                    }


estimateSerializedSizeFunctionFromChoiceType :
    { choiceTypeName : ( List String, String ), encodeValueExpression : String, typeArgLocalName : String }
    -> ElmChoiceTypeStruct
    -> { name : String, text : String }
estimateSerializedSizeFunctionFromChoiceType { choiceTypeName, encodeValueExpression, typeArgLocalName } choiceType =
    let
        encodeParametersText : String
        encodeParametersText =
            choiceType.parameters
                |> List.map (jsonConverterFunctionNameFromTypeParameterName >> .encodeName)
                |> String.join " "

        ( choiceTypeModuleName, _ ) =
            choiceTypeName

        moduleName : String
        moduleName =
            String.join "." choiceTypeModuleName

        typeNameRepresentation : String
        typeNameRepresentation =
            jsonConverterFunctionNameCommonPartFromTypeName choiceTypeName

        tagsExpressions : List { encode : String }
        tagsExpressions =
            choiceType.tags
                |> List.sortBy Tuple.first
                |> List.map
                    (\( tagName, tagParameters ) ->
                        let
                            tagParametersExpressions : List { localName : String, encode : String }
                            tagParametersExpressions =
                                tagParameters
                                    |> List.indexedMap
                                        (\i tagParamType ->
                                            let
                                                argumentLocalName : String
                                                argumentLocalName =
                                                    "tagArgument" ++ String.fromInt i

                                                tagParamExpr : { estimateExpression : String }
                                                tagParamExpr =
                                                    estimateJsonEncodeLengthExpressionFromType
                                                        { encodeValueExpression = argumentLocalName
                                                        , typeArgLocalName = typeArgLocalName
                                                        }
                                                        ( tagParamType, [] )
                                            in
                                            { localName = argumentLocalName
                                            , encode = tagParamExpr.estimateExpression
                                            }
                                        )

                            encodeArguments : String
                            encodeArguments =
                                tagParametersExpressions
                                    |> List.map .localName
                                    |> String.join " "

                            encodeFirstLine : String
                            encodeFirstLine =
                                [ moduleName ++ "." ++ tagName
                                , encodeArguments
                                , "->"
                                ]
                                    |> List.filter (String.isEmpty >> not)
                                    |> String.join " "

                            encodeSecondLine : String
                            encodeSecondLine =
                                "( "
                                    ++ String.fromInt (String.length tagName + 3)
                                    ++ " + List.sum ["
                                    ++ (if tagParametersExpressions == [] then
                                            ""

                                        else
                                            " " ++ (tagParametersExpressions |> List.map .encode |> String.join ", ") ++ " "
                                       )
                                    ++ "] )"
                        in
                        { encode =
                            [ encodeFirstLine
                            , indentElmCodeLines 1 encodeSecondLine
                            ]
                                |> String.join "\n"
                        }
                    )

        estimateSizeListExpression : String
        estimateSizeListExpression =
            tagsExpressions |> List.map .encode |> String.join "\n"

        estimateSizeExpression : String
        estimateSizeExpression =
            [ "case " ++ encodeValueExpression ++ " of"
            , indentElmCodeLines 1 estimateSizeListExpression
            ]
                |> String.join "\n"

        estimateSizeFunctionName : String
        estimateSizeFunctionName =
            estimateJsonEncodeLengthFunctionNamePrefix ++ typeNameRepresentation
    in
    { name = estimateSizeFunctionName
    , text =
        [ [ estimateSizeFunctionName
          , encodeParametersText
          , encodeValueExpression
          , "="
          ]
            |> List.filter (String.isEmpty >> not)
            |> String.join " "
        , indentElmCodeLines 1 estimateSizeExpression
        ]
            |> String.join "\n"
    }


jsonConverterFunctionNameFromTypeParameterName : String -> { encodeName : String, decodeName : String }
jsonConverterFunctionNameFromTypeParameterName paramName =
    { encodeName = jsonEncodeFunctionNamePrefix ++ "type_parameter_" ++ paramName
    , decodeName = jsonDecodeFunctionNamePrefix ++ "type_parameter_" ++ paramName
    }


jsonConverterFunctionNameCommonPartFromTypeName : ( List String, String ) -> String
jsonConverterFunctionNameCommonPartFromTypeName ( typeModuleName, typeLocalName ) =
    String.join "."
        (List.concat
            [ typeModuleName
            , [ typeLocalName ]
            ]
        )
        |> String.map
            (\char ->
                if Char.isAlphaNum char then
                    char

                else
                    '_'
            )


buildTypeAnnotationText : ElmTypeAnnotation -> String
buildTypeAnnotationText typeAnnotation =
    case typeAnnotation of
        ChoiceElmType ( choiceModuleName, choiceLocalName ) ->
            String.join "."
                (List.concat
                    [ choiceModuleName
                    , [ choiceLocalName ]
                    ]
                )

        RecordElmType { fields } ->
            "{ "
                ++ (fields |> List.map (\( fieldName, fieldType ) -> fieldName ++ " : " ++ buildTypeAnnotationText fieldType) |> String.join ", ")
                ++ " }"

        InstanceElmType instance ->
            "( "
                ++ (instance.instantiated
                        :: instance.arguments
                        |> List.map buildTypeAnnotationText
                        |> String.join " "
                   )
                ++ " )"

        TupleElmType tuple ->
            "(" ++ (tuple |> List.map buildTypeAnnotationText |> String.join ", ") ++ ")"

        GenericType name ->
            name

        UnitType ->
            "()"

        LeafElmType leaf ->
            case leaf of
                StringLeaf ->
                    "String"

                IntLeaf ->
                    "Int"

                BoolLeaf ->
                    "Bool"

                FloatLeaf ->
                    "Float"

                BytesLeaf ->
                    "Bytes.Bytes"

                ListLeaf ->
                    "List"

                ArrayLeaf ->
                    "Array.Array"

                SetLeaf ->
                    "Set.Set"

                ResultLeaf ->
                    "Result"

                MaybeLeaf ->
                    "Maybe"

                DictLeaf ->
                    "Dict.Dict"

                JsonEncodeValueLeaf ->
                    "Json.Encode.Value"


parseElmTypeLeavesNames : List ( String, LeafElmTypeStruct )
parseElmTypeLeavesNames =
    [ ( "String", StringLeaf )
    , ( "Int", IntLeaf )
    , ( "Bool", BoolLeaf )
    , ( "Float", FloatLeaf )
    , ( "Bytes.Bytes", BytesLeaf )
    , ( "List", ListLeaf )
    , ( "Array.Array", ArrayLeaf )
    , ( "Set.Set", SetLeaf )
    , ( "Result", ResultLeaf )
    , ( "Maybe", MaybeLeaf )
    , ( "Dict.Dict", DictLeaf )
    , ( "Json.Encode.Value", JsonEncodeValueLeaf )
    ]


listTupleSecondDictUnion : List ( a, List ( comparable, v ) ) -> ( List a, List ( comparable, v ) )
listTupleSecondDictUnion list =
    ( list |> List.map Tuple.first
    , list |> List.concatMap Tuple.second |> Common.listUnique
    )


type Declaration
    = AliasDeclaration Elm.Syntax.TypeAlias.TypeAlias
    | ChoiceTypeDeclaration Elm.Syntax.Type.Type


jsonConverterSupportingFunctionsTexts : List GenerateFunctionFromTypeResult
jsonConverterSupportingFunctionsTexts =
    (jsonConverterSupportingFunctionsTextsWithCommonNamePattern
        |> List.concatMap
            (\supportingFunction ->
                [ { name =
                        jsonEncodeFunctionNamePrefix
                            ++ supportingFunction.functionNameCommonPart
                  , afterName = supportingFunction.encodeSyntax
                  }
                , { name =
                        jsonDecodeFunctionNamePrefix
                            ++ supportingFunction.functionNameCommonPart
                  , afterName = supportingFunction.decodeSyntax
                  }
                ]
            )
        |> List.map
            (\function ->
                { functionName = function.name
                , functionText = function.name ++ " " ++ function.afterName
                }
            )
    )
        ++ [ { functionName = "jsonDecode_andMap"
             , functionText = """
jsonDecode_andMap : Json.Decode.Decoder a -> Json.Decode.Decoder (a -> b) -> Json.Decode.Decoder b
jsonDecode_andMap =
    Json.Decode.map2 (|>)"""
             }
           , { functionName = "json_encode_Bytes"
             , functionText = """
json_encode_Bytes : Bytes.Bytes -> Json.Encode.Value
json_encode_Bytes bytes =
    [ ( "AsBase64", bytes |> Base64.fromBytes |> Maybe.withDefault "Error encoding to base64" |> Json.Encode.string ) ]
        |> Json.Encode.object"""
             }
           , { functionName = "json_decode_Bytes"
             , functionText = """
json_decode_Bytes : Json.Decode.Decoder Bytes.Bytes
json_decode_Bytes =
    Json.Decode.field "AsBase64"
        (Json.Decode.string
            |> Json.Decode.andThen
                (Base64.toBytes >> Maybe.map Json.Decode.succeed >> Maybe.withDefault (Json.Decode.fail "Failed to decode base64."))
        )
              """
             }
           , { functionName = "jsonDecodeSucceedWhenNotNull"
             , functionText = """
jsonDecodeSucceedWhenNotNull : a -> Json.Decode.Decoder a
jsonDecodeSucceedWhenNotNull valueIfNotNull =
    Json.Decode.value
        |> Json.Decode.andThen
            (\\asValue ->
                if asValue == Json.Encode.null then
                    Json.Decode.fail "Is null."

                else
                    Json.Decode.succeed valueIfNotNull
            )"""
             }
           , { functionName = "jsonDecode_field_withAlternateNames"
             , functionText = """
jsonDecode_field_withAlternateNames : String -> List String -> Json.Decode.Decoder a -> Json.Decode.Decoder a
jsonDecode_field_withAlternateNames fieldName alternateNames decoder =
    Json.Decode.oneOf
        ((fieldName :: alternateNames)
            |> List.map (\\name -> Json.Decode.field name decoder)
        )"""
             }
           ]
        |> List.map
            (\function ->
                { functionName = function.functionName
                , functionText = function.functionText
                , modulesToImport = []
                }
            )


estimateJsonEncodeLengthSupportingFunctionsTexts : List GenerateFunctionFromTypeResult
estimateJsonEncodeLengthSupportingFunctionsTexts =
    ((estimateJsonEncodeLengthSupportingFunctionsTextsWithCommonNamePattern
        |> List.concatMap
            (\supportingFunction ->
                [ { name =
                        estimateJsonEncodeLengthFunctionNamePrefix
                            ++ supportingFunction.functionNameCommonPart
                  , afterName = supportingFunction.encodeSyntax
                  }
                ]
            )
     )
        ++ [ { name = "estimateJsonEncodeLength_int"
             , afterName = """ integer =
    if 1000 * 1000 * 1000 < abs integer
    then 12
    else if 1000 * 1000 < abs integer
    then 9
    else if 1000 < abs integer
    then 6
    else 3
                """
             }
           ]
        |> List.map
            (\function ->
                { functionName = function.name
                , functionText = function.name ++ " " ++ function.afterName
                }
            )
    )
        |> List.map
            (\function ->
                { functionName = function.functionName
                , functionText = function.functionText
                , modulesToImport = []
                }
            )


jsonConverterSupportingFunctionsTextsWithCommonNamePattern :
    List
        { functionNameCommonPart : String
        , encodeSyntax : String
        , decodeSyntax : String
        }
jsonConverterSupportingFunctionsTextsWithCommonNamePattern =
    [ { functionNameCommonPart = jsonConvertMaybeFunctionNameCommonPart
      , encodeSyntax = """encodeJust valueToEncode =
    case valueToEncode of
        Nothing ->
            [ ( "Nothing", [] |> Json.Encode.list identity ) ] |> Json.Encode.object

        Just just ->
            [ ( "Just", [ just ] |> Json.Encode.list encodeJust ) ] |> Json.Encode.object
"""
      , decodeSyntax = """decoder =
    Json.Decode.oneOf
        [ Json.Decode.field "Nothing" (Json.Decode.succeed Nothing)
        , Json.Decode.field "Just" ((Json.Decode.index 0 decoder) |> Json.Decode.map Just)
        , Json.Decode.field "Just" (decoder |> Json.Decode.map Just) -- 2020-03-07 Support easy migration of apps: Support decode from older JSON format for now.
        , Json.Decode.null Nothing -- Temporary backwardscompatibility: Map 'null' to Nothing
        ]
     """
      }
    , { functionNameCommonPart = jsonConvertListFunctionNameCommonPart
      , encodeSyntax = """ = Json.Encode.list"""
      , decodeSyntax = """ = Json.Decode.list"""
      }
    , { functionNameCommonPart = jsonConvertArrayFunctionNameCommonPart
      , encodeSyntax = """ = Json.Encode.array"""
      , decodeSyntax = """ = Json.Decode.array"""
      }
    , { functionNameCommonPart = jsonConvertSetFunctionNameCommonPart
      , encodeSyntax = """encoder =
    Set.toList >> Json.Encode.list encoder"""
      , decodeSyntax = """decoder =
    Json.Decode.list decoder |> Json.Decode.map Set.fromList"""
      }
    , { functionNameCommonPart = jsonConvertDictFunctionNameCommonPart
      , encodeSyntax = """encodeKey encodeValue =
    Dict.toList >> Json.Encode.list (""" ++ jsonEncodeFunctionNamePrefix ++ jsonConvertTupleFunctionNameCommonPart ++ "2 encodeKey encodeValue)"
      , decodeSyntax = """decodeKey decodeValue =
        (Json.Decode.list (""" ++ jsonDecodeFunctionNamePrefix ++ jsonConvertTupleFunctionNameCommonPart ++ """2 decodeKey decodeValue))
            |> Json.Decode.map Dict.fromList"""
      }
    , { functionNameCommonPart = jsonConvertResultFunctionNameCommonPart
      , encodeSyntax = """encodeErr encodeOk valueToEncode =
    case valueToEncode of
        Err valueToEncodeError ->
            [ ( "Err", [ valueToEncodeError ] |> Json.Encode.list encodeErr ) ] |> Json.Encode.object

        Ok valueToEncodeOk ->
            [ ( "Ok", [ valueToEncodeOk ] |> Json.Encode.list encodeOk ) ] |> Json.Encode.object"""
      , decodeSyntax = """decodeErr decodeOk =
    Json.Decode.oneOf
        [ Json.Decode.field "Err" (Json.Decode.index 0 decodeErr) |> Json.Decode.map Err
        , Json.Decode.field "Ok" (Json.Decode.index 0 decodeOk) |> Json.Decode.map Ok
        , Json.Decode.field "Err" decodeErr |> Json.Decode.map Err -- 2020-03-07 Support easy migration of apps: Support decode from older JSON format for now.
        , Json.Decode.field "Ok" decodeOk |> Json.Decode.map Ok -- 2020-03-07 Support easy migration of apps: Support decode from older JSON format for now.
        ]"""
      }
    , { functionNameCommonPart = jsonConvertTupleFunctionNameCommonPart ++ "2"
      , encodeSyntax = """encodeA encodeB ( a, b ) =
    [ a |> encodeA, b |> encodeB ]
        |> Json.Encode.list identity"""
      , decodeSyntax = """decodeA decodeB =
    Json.Decode.map2 (\\a b -> ( a, b ))
        (Json.Decode.index 0 decodeA)
        (Json.Decode.index 1 decodeB)"""
      }
    , { functionNameCommonPart = jsonConvertTupleFunctionNameCommonPart ++ "3"
      , encodeSyntax = """encodeA encodeB encodeC ( a, b, c ) =
    [ a |> encodeA, b |> encodeB, c |> encodeC ]
        |> Json.Encode.list identity"""
      , decodeSyntax = """decodeA decodeB decodeC =
    Json.Decode.map3 (\\a b c -> ( a, b, c ))
        (Json.Decode.index 0 decodeA)
        (Json.Decode.index 1 decodeB)
        (Json.Decode.index 2 decodeC)"""
      }
    ]


estimateJsonEncodeLengthSupportingFunctionsTextsWithCommonNamePattern :
    List
        { functionNameCommonPart : String
        , encodeSyntax : String
        }
estimateJsonEncodeLengthSupportingFunctionsTextsWithCommonNamePattern =
    [ { functionNameCommonPart = jsonConvertMaybeFunctionNameCommonPart
      , encodeSyntax = """encodeJust valueToEncode =
    case valueToEncode of
        Nothing ->
            3

        Just just ->
            encodeJust just + 3
"""
      }
    , { functionNameCommonPart = jsonConvertListFunctionNameCommonPart
      , encodeSyntax = """ estimateItem =
        List.map estimateItem >> List.sum """
      }
    , { functionNameCommonPart = jsonConvertArrayFunctionNameCommonPart
      , encodeSyntax = """ estimateItem =
        Array.toList >> List.map estimateItem >> List.sum """
      }
    , { functionNameCommonPart = jsonConvertSetFunctionNameCommonPart
      , encodeSyntax = """ estimateItem =
        Set.toList >> List.map estimateItem >> List.sum """
      }
    , { functionNameCommonPart = jsonConvertDictFunctionNameCommonPart
      , encodeSyntax =
            """estimateKey estimateValue =
        Dict.toList >> List.map (\\( key, value ) -> estimateKey key + estimateValue value) >> List.sum """
      }
    , { functionNameCommonPart = jsonConvertResultFunctionNameCommonPart
      , encodeSyntax = """estimateErr estimateOk valueToEncode =
    case valueToEncode of
        Err valueToEncodeError ->
            estimateErr valueToEncodeError

        Ok valueToEncodeOk ->
            estimateOk valueToEncodeOk"""
      }
    , { functionNameCommonPart = jsonConvertTupleFunctionNameCommonPart ++ "2"
      , encodeSyntax = """estimateA estimateB ( a, b ) =
    estimateA a + estimateB b
    """
      }
    , { functionNameCommonPart = jsonConvertTupleFunctionNameCommonPart ++ "3"
      , encodeSyntax = """estimateA estimateB estimateC ( a, b, c ) =
    estimateA a + estimateB b + estimateC c
    """
      }
    ]


jsonConvertMaybeFunctionNameCommonPart : String
jsonConvertMaybeFunctionNameCommonPart =
    "_generic_Maybe"


jsonConvertListFunctionNameCommonPart : String
jsonConvertListFunctionNameCommonPart =
    "_generic_List"


jsonConvertArrayFunctionNameCommonPart : String
jsonConvertArrayFunctionNameCommonPart =
    "_generic_Array"


jsonConvertSetFunctionNameCommonPart : String
jsonConvertSetFunctionNameCommonPart =
    "_generic_Set"


jsonConvertDictFunctionNameCommonPart : String
jsonConvertDictFunctionNameCommonPart =
    "_generic_Dict"


jsonConvertResultFunctionNameCommonPart : String
jsonConvertResultFunctionNameCommonPart =
    "_generic_Result"


jsonConvertTupleFunctionNameCommonPart : String
jsonConvertTupleFunctionNameCommonPart =
    "_tuple_"


jsonEncodeParamName : String
jsonEncodeParamName =
    "valueToEncode"


estimateJsonEncodeLengthParamName : String
estimateJsonEncodeLengthParamName =
    "valueToEncode"


jsonEncodeFunctionNamePrefix : String
jsonEncodeFunctionNamePrefix =
    "jsonEncode_"


jsonDecodeFunctionNamePrefix : String
jsonDecodeFunctionNamePrefix =
    "jsonDecode_"


estimateJsonEncodeLengthFunctionNamePrefix : String
estimateJsonEncodeLengthFunctionNamePrefix =
    "estimateJsonEncodeLength_"


findModuleByName :
    List String
    -> List ( List String, SourceParsedElmModule )
    -> Maybe ( List String, SourceParsedElmModule )
findModuleByName moduleName =
    Common.listFind (\( _, parsedModule ) -> parsedModule.moduleName == moduleName)


elmModulesDictFromAppFiles : AppFiles -> List ( List String, Result String SourceParsedElmModule )
elmModulesDictFromAppFiles appFiles =
    appFiles
        |> List.concatMap
            (\( filePath, fileContent ) ->
                case filePath |> List.reverse |> List.head of
                    Nothing ->
                        []

                    Just fileName ->
                        if String.endsWith ".elm" (String.toLower fileName) then
                            let
                                fileEntry : Result String SourceParsedElmModule
                                fileEntry =
                                    case stringFromFileContent fileContent of
                                        Nothing ->
                                            Err "Failed to decode file content as string"

                                        Just fileContentAsString ->
                                            case parseElmModuleText fileContentAsString of
                                                Err err ->
                                                    Err ("Failed parsing module text: " ++ Parser.deadEndsToString err)

                                                Ok parsedSyntax ->
                                                    let
                                                        (Elm.Syntax.Node.Node _ moduleDefinition) =
                                                            parsedSyntax.moduleDefinition
                                                    in
                                                    Ok
                                                        { fileText = fileContentAsString
                                                        , parsedSyntax = parsedSyntax
                                                        , moduleName = Elm.Syntax.Module.moduleName moduleDefinition
                                                        }
                            in
                            [ ( filePath
                              , fileEntry
                              )
                            ]

                        else
                            []
            )


elmModulesDictFromModuleTexts : (List String -> List String) -> List String -> Result String (List ( List String, SourceParsedElmModule ))
elmModulesDictFromModuleTexts filePathFromModuleName modulesTexts =
    case
        Common.resultListMapCombine
            (\moduleText ->
                case parseElmModuleText moduleText of
                    Err err ->
                        Err (parserDeadEndsToString moduleText err)

                    Ok moduleSyntax ->
                        Ok ( moduleText, moduleSyntax )
            )
            modulesTexts
    of
        Err err ->
            Err err

        Ok parsedModules ->
            Ok
                (List.map
                    (\( moduleText, moduleSyntax ) ->
                        let
                            (Elm.Syntax.Node.Node _ moduleDefinition) =
                                moduleSyntax.moduleDefinition

                            moduleName : Elm.Syntax.ModuleName.ModuleName
                            moduleName =
                                Elm.Syntax.Module.moduleName moduleDefinition
                        in
                        ( filePathFromModuleName moduleName
                        , { fileText = moduleText
                          , parsedSyntax = moduleSyntax
                          , moduleName = moduleName
                          }
                        )
                    )
                    parsedModules
                )


parseJsonConverterDeclarationType :
    Elm.Syntax.Signature.Signature
    -> Result String { isDecoder : Bool, typeAnnotation : Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation }
parseJsonConverterDeclarationType signature =
    let
        (Elm.Syntax.Node.Node _ typeAnnotation) =
            signature.typeAnnotation

        errorValue detail =
            Err
                ("Unexpected type signature ("
                    ++ detail
                    ++ "): "
                    ++ (typeAnnotation
                            |> Elm.Syntax.Encode.TypeAnnotation.encode
                            |> Json.Encode.encode 0
                       )
                )
    in
    case typeAnnotation of
        Elm.Syntax.TypeAnnotation.Typed (Elm.Syntax.Node.Node _ ( _, genericTypeLocalName )) typeArguments ->
            if genericTypeLocalName /= "Decoder" then
                errorValue "Generic type is not 'Decoder'"

            else
                case typeArguments of
                    [ singleTypeArgument ] ->
                        Ok
                            { isDecoder = True
                            , typeAnnotation = singleTypeArgument
                            }

                    _ ->
                        errorValue "Unexpected number of type arguments for 'Decoder'"

        Elm.Syntax.TypeAnnotation.FunctionTypeAnnotation leftTypeNode (Elm.Syntax.Node.Node _ rightType) ->
            case rightType of
                Elm.Syntax.TypeAnnotation.Typed (Elm.Syntax.Node.Node _ ( _, rightNameLocal )) _ ->
                    if rightNameLocal /= "Value" then
                        errorValue "right side of function type is not 'Value'"

                    else
                        Ok
                            { isDecoder = False
                            , typeAnnotation = leftTypeNode
                            }

                _ ->
                    errorValue "right side of function type"

        _ ->
            errorValue ""


prepareReplaceFunctionInSourceFilesModuleText :
    SourceDirectories
    -> AppFiles
    -> ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Node.Node Elm.Syntax.Expression.Function
    -> Result String { valueFunctionText : String, updateInterfaceModuleText : { generatedModuleName : List String } -> String -> Result String String }
prepareReplaceFunctionInSourceFilesModuleText sourceDirs sourceFiles currentModule (Elm.Syntax.Node.Node _ originalFunctionDeclaration) =
    let
        (Elm.Syntax.Node.Node _ originalFunctionDeclarationDecl) =
            originalFunctionDeclaration.declaration

        (Elm.Syntax.Node.Node _ functionName) =
            originalFunctionDeclarationDecl.name
    in
    case parseSourceFileFunction currentModule originalFunctionDeclaration of
        Err error ->
            Err ("Failed to parse function: " ++ error)

        Ok ( filePathRepresentation, config ) ->
            case
                findFileTreeNodeWithPathMatchingRepresentationInFunctionName
                    sourceDirs
                    sourceFiles
                    filePathRepresentation
            of
                Err error ->
                    Err ("Failed to identify file for '" ++ filePathRepresentation ++ "': " ++ error)

                Ok ( pathMatchInfo, fileTreeContent ) ->
                    case
                        prepareRecordTreeEmitForTreeOrBlobUnderPath
                            []
                            config.encoding
                    of
                        Err err ->
                            Err err

                        Ok prepareOk ->
                            let
                                expressionFromFileContent : Bytes.Bytes -> Result String String
                                expressionFromFileContent =
                                    valueModuleRecordExpressionFromEncodings prepareOk.valueModule

                                expressionFromFileTreeNode : FileTree.FileTreeNode Bytes.Bytes -> Result String String
                                expressionFromFileTreeNode fileTreeNode =
                                    case fileTreeNode of
                                        FileTree.BlobNode blob ->
                                            case expressionFromFileContent blob of
                                                Ok expression ->
                                                    Ok ("BlobNode (" ++ expression ++ ")")

                                                Err err ->
                                                    Err err

                                        FileTree.TreeNode tree ->
                                            let
                                                buildTreeEntryExpression ( entryName, entryNode ) =
                                                    case expressionFromFileTreeNode entryNode of
                                                        Ok entryNodeExpr ->
                                                            Ok
                                                                (String.join "\n"
                                                                    [ "( \"" ++ entryName ++ "\""
                                                                    , ", " ++ entryNodeExpr
                                                                    , ")"
                                                                    ]
                                                                )

                                                        Err err ->
                                                            Err err
                                            in
                                            case Common.resultListMapCombine buildTreeEntryExpression tree of
                                                Ok entriesExpressions ->
                                                    Ok
                                                        ("TreeNode\n"
                                                            ++ indentElmCodeLines 1
                                                                (String.join "\n"
                                                                    [ "["
                                                                        ++ String.join "\n," entriesExpressions
                                                                        ++ "]"
                                                                    ]
                                                                )
                                                        )

                                                Err err ->
                                                    Err err

                                expressionResult : Result String ( List String, String )
                                expressionResult =
                                    case config.variant of
                                        SourceFile ->
                                            case fileTreeContent of
                                                FileTree.TreeNode _ ->
                                                    Err
                                                        ("This pattern matches path '"
                                                            ++ String.join "/" pathMatchInfo.absolutePath
                                                            ++ "' but the node here is a tree, not a file"
                                                        )

                                                FileTree.BlobNode fileContent ->
                                                    case expressionFromFileContent fileContent of
                                                        Ok expression ->
                                                            Ok
                                                                ( [ "file_"
                                                                  , filePathRepresentation
                                                                  ]
                                                                , expression
                                                                )

                                                        Err err ->
                                                            Err err

                                        SourceFileTree ->
                                            case expressionFromFileTreeNode fileTreeContent of
                                                Ok expression ->
                                                    Ok
                                                        ( [ "file_tree_node"
                                                          , filePathRepresentation
                                                          ]
                                                        , expression
                                                        )

                                                Err err ->
                                                    Err err

                                fileEncodingTreeExpression : String -> String
                                fileEncodingTreeExpression sourceExpression =
                                    interfaceModuleRecordExpression
                                        prepareOk.interfaceModule
                                        { sourceExpression = sourceExpression }
                            in
                            expressionResult
                                |> Result.map
                                    (\( fileNameComponents, expression ) ->
                                        let
                                            valueFunctionName : String
                                            valueFunctionName =
                                                String.join "_" fileNameComponents

                                            valueFunctionText : String
                                            valueFunctionText =
                                                valueFunctionName
                                                    ++ " =\n"
                                                    ++ indentElmCodeLines 1 expression
                                        in
                                        { valueFunctionText = valueFunctionText
                                        , updateInterfaceModuleText =
                                            \{ generatedModuleName } moduleText ->
                                                let
                                                    fileExpression : String
                                                    fileExpression =
                                                        case config.variant of
                                                            SourceFile ->
                                                                fileEncodingTreeExpression
                                                                    (String.join "." generatedModuleName ++ "." ++ valueFunctionName)

                                                            SourceFileTree ->
                                                                [ String.join "." generatedModuleName ++ "." ++ valueFunctionName
                                                                , sourceFilesInterfaceModuleAddedFunctionMapNode.functionName
                                                                , sourceFilesInterfaceModuleAddedFunctionMapBlobs.functionName
                                                                    ++ """(\\blobValue -> """
                                                                    ++ fileEncodingTreeExpression "blobValue"
                                                                    ++ ")"
                                                                ]
                                                                    |> String.join "\n|>"
                                                in
                                                replaceFunctionBodyInElmModuleText functionName fileExpression moduleText
                                        }
                                    )


sourceFilesInterfaceModuleAddedFunctions : List { functionName : String, mapFunctionLines : { generatedModuleName : List String } -> Maybe (List String) -> List String }
sourceFilesInterfaceModuleAddedFunctions =
    [ sourceFilesInterfaceModuleAddedFunctionMapNode
    , sourceFilesInterfaceModuleAddedFunctionMapBlobs
    ]


sourceFilesInterfaceModuleAddedFunctionMapNode :
    { functionName : String
    , mapFunctionLines : { generatedModuleName : List String } -> Maybe (List String) -> List String
    }
sourceFilesInterfaceModuleAddedFunctionMapNode =
    { functionName = "mapFileTreeNodeFromGenerated"
    , mapFunctionLines = \{ generatedModuleName } -> always (String.split "\n" ("""
mapFileTreeNodeFromGenerated : """ ++ String.join "." generatedModuleName ++ """.FileTreeNode a -> FileTreeNode a
mapFileTreeNodeFromGenerated node =
    case node of
        """ ++ String.join "." generatedModuleName ++ """.BlobNode blob ->
            BlobNode blob

        """ ++ String.join "." generatedModuleName ++ """.TreeNode tree ->
            tree |> List.map (Tuple.mapSecond mapFileTreeNodeFromGenerated) |> TreeNode
"""))
    }


sourceFilesInterfaceModuleAddedFunctionMapBlobs :
    { functionName : String
    , mapFunctionLines : { generatedModuleName : List String } -> Maybe (List String) -> List String
    }
sourceFilesInterfaceModuleAddedFunctionMapBlobs =
    { functionName = "mapBlobs"
    , mapFunctionLines = always (always (String.split "\n" """
mapBlobs : (a -> b) -> FileTreeNode a -> FileTreeNode b
mapBlobs mapBlob node =
    case node of
        TreeNode tree ->
            TreeNode (tree |> List.map (Tuple.mapSecond (mapBlobs mapBlob)))

        BlobNode blob ->
            BlobNode (mapBlob blob)
"""))
    }


prepareReplaceFunctionInElmMakeModuleText :
    List ( DependencyKey, Bytes.Bytes )
    -> Maybe (Dict.Dict String (List (List String)))
    -> SourceDirectories
    -> AppFiles
    -> ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Expression.Function
    ->
        Result
            (List CompilationError)
            { valueFunctionsTexts : List String
            , updateInterfaceModuleText : { generatedModuleName : List String } -> String -> Result String String
            }
prepareReplaceFunctionInElmMakeModuleText dependencies outputUses sourceDirs sourceFiles currentModule originalFunctionDeclaration =
    let
        (Elm.Syntax.Node.Node _ originalFunctionDeclarationDecl) =
            originalFunctionDeclaration.declaration

        (Elm.Syntax.Node.Node _ functionName) =
            originalFunctionDeclarationDecl.name
    in
    case parseElmMakeModuleFunction currentModule originalFunctionDeclaration of
        Err error ->
            Err [ OtherCompilationError ("Failed to parse Elm make function: " ++ error) ]

        Ok ( filePathRepresentation, elmMakeTree ) ->
            let
                continueMapResult :
                    ElmMakeRecordTreeLeafEmit
                    -> Result String { emitBlob : RecordTreeEmitElmMake, valueFunctionName : String }
                continueMapResult leafBeforeApplyBytes =
                    case recordTreeEmitElmMake leafBeforeApplyBytes.emitBlob leafBeforeApplyBytes.blob of
                        Ok emitBlob ->
                            Ok
                                { emitBlob = emitBlob
                                , valueFunctionName = leafBeforeApplyBytes.valueFunctionName
                                }

                        Err err ->
                            Err err

                mapTreeLeaf :
                    List String
                    -> InterfaceElmMakeFunctionLeafConfig
                    -> Result CompilationError { emitBlob : RecordTreeEmitElmMake, valueFunctionName : String }
                mapTreeLeaf fieldPath leafConfig =
                    let
                        needed =
                            case outputUses of
                                Nothing ->
                                    True

                                Just knownUses ->
                                    Dict.get functionName knownUses
                                        |> Maybe.withDefault []
                                        |> List.any
                                            (\usedPath ->
                                                CompileElmAppListExtra.isPrefixOf fieldPath usedPath
                                                    || CompileElmAppListExtra.isPrefixOf usedPath fieldPath
                                            )
                    in
                    case
                        prepareElmMakeFunctionForEmit
                            sourceDirs
                            sourceFiles
                            dependencies
                            { filePathRepresentation = filePathRepresentation, needed = needed }
                            leafConfig
                    of
                        Err err ->
                            Err err

                        Ok leafOk ->
                            case continueMapResult leafOk of
                                Err err ->
                                    Err (OtherCompilationError err)

                                Ok ok ->
                                    Ok ok
            in
            case
                attemptMapRecordTreeLeaves
                    []
                    mapTreeLeaf
                    elmMakeTree
            of
                Err err ->
                    Err (List.map Tuple.second err)

                Ok mappedTree ->
                    let
                        leaves : List { emitBlob : RecordTreeEmitElmMake, valueFunctionName : String }
                        leaves =
                            mappedTree
                                |> enumerateLeavesFromRecordTree []
                                |> List.map Tuple.second

                        valueFunctions : List { functionName : String, functionText : String }
                        valueFunctions =
                            leaves
                                |> List.map
                                    (\leaf ->
                                        { functionName = leaf.valueFunctionName
                                        , functionText =
                                            leaf.valueFunctionName
                                                ++ " =\n"
                                                ++ indentElmCodeLines 1 leaf.emitBlob.valueModule.expression
                                        }
                                    )

                        updateInterfaceModuleText =
                            \{ generatedModuleName } moduleText ->
                                let
                                    fileExpression : String
                                    fileExpression =
                                        emitRecordExpressionFromRecordTree
                                            (\leaf ->
                                                interfaceModuleRecordExpression
                                                    leaf.emitBlob.interfaceModule
                                                    { sourceExpression = String.join "." generatedModuleName ++ "." ++ leaf.valueFunctionName }
                                            )
                                            mappedTree
                                in
                                replaceFunctionBodyInElmModuleText functionName fileExpression moduleText
                    in
                    Ok
                        { valueFunctionsTexts = List.map .functionText valueFunctions
                        , updateInterfaceModuleText = updateInterfaceModuleText
                        }


prepareElmMakeFunctionForEmit :
    SourceDirectories
    -> AppFiles
    -> List ( DependencyKey, Bytes.Bytes )
    -> { filePathRepresentation : String, needed : Bool }
    -> InterfaceElmMakeFunctionLeafConfig
    -> Result CompilationError ElmMakeRecordTreeLeafEmit
prepareElmMakeFunctionForEmit sourceDirs sourceFiles dependencies { filePathRepresentation, needed } config =
    case findFileWithPathMatchingRepresentationInFunctionName sourceDirs sourceFiles filePathRepresentation of
        Err error ->
            Err (OtherCompilationError ("Failed to identify file for '" ++ filePathRepresentation ++ "': " ++ error))

        Ok ( entryPointFileMatch, _ ) ->
            let
                sharedLevels : Int
                sharedLevels =
                    Common.commonPrefixLength
                        entryPointFileMatch.absolutePath
                        sourceDirs.elmJsonDirectoryPath

                entryPointFilePath : List String
                entryPointFilePath =
                    List.repeat (List.length sourceDirs.elmJsonDirectoryPath - sharedLevels) ".."
                        ++ List.drop sharedLevels entryPointFileMatch.absolutePath

                sourceFilesForElmMake : List ( List String, Bytes.Bytes )
                sourceFilesForElmMake =
                    List.filter
                        (\( filePath, _ ) -> includeFilePathInElmMakeRequest filePath)
                        sourceFiles

                elmMakeRequest : ElmMakeRequestStructure
                elmMakeRequest =
                    { files = sourceFilesForElmMake
                    , entryPointFilePath = entryPointFilePath
                    , outputType = config.elmMakeConfig.outputType
                    , enableDebug = config.elmMakeConfig.enableDebug
                    , enableOptimize = config.elmMakeConfig.enableOptimize
                    }

                dependencyKey : DependencyKey
                dependencyKey =
                    ElmMakeDependency elmMakeRequest

                getNameComponentsFromLeafConfig leafConfig =
                    [ if leafConfig.enableDebug then
                        [ "debug" ]

                      else
                        []
                    , if leafConfig.enableOptimize then
                        [ "optimize" ]

                      else
                        []
                    , case leafConfig.outputType of
                        ElmMakeOutputTypeHtml ->
                            [ "html" ]

                        ElmMakeOutputTypeJs ->
                            [ "javascript" ]
                    ]
                        |> List.concat
            in
            case
                if needed then
                    dependencies
                        |> Common.listFind (\( candidateKey, _ ) -> dependencyKeysAreEqual dependencyKey candidateKey)
                        |> Maybe.map Tuple.second

                else
                    Just (Bytes.Encode.encode (Bytes.Encode.sequence []))
            of
                Nothing ->
                    Err (MissingDependencyError dependencyKey)

                Just dependencyValue ->
                    let
                        variantName : String
                        variantName =
                            getNameComponentsFromLeafConfig config.elmMakeConfig
                                |> List.sort
                                |> String.join "_"

                        valueFunctionName : String
                        valueFunctionName =
                            [ "elm_make_output"
                            , filePathRepresentation
                            , variantName
                            ]
                                |> String.join "_"
                    in
                    Ok
                        { valueFunctionName = valueFunctionName
                        , emitBlob = config.emitBlob
                        , blob = dependencyValue
                        }


interfaceModuleRecordExpression : RecordTreeEmitInterfaceModule -> { sourceExpression : String } -> String
interfaceModuleRecordExpression interfaceModuleTree context =
    emitRecordExpressionFromRecordTree
        (\leafMap -> leafMap context)
        interfaceModuleTree


valueModuleRecordExpressionFromEncodings : RecordTreeEmitValueModule -> Bytes.Bytes -> Result String String
valueModuleRecordExpressionFromEncodings encodings blob =
    case encodings blob of
        Err err ->
            Err err

        Ok fieldsDict ->
            Ok
                ("{ "
                    ++ (fieldsDict
                            |> List.map
                                (\( fieldName, field ) ->
                                    fieldName ++ " = " ++ field.expression
                                )
                            |> String.join "\n, "
                       )
                    ++ " }"
                )


recordTreeEmitElmMake : RecordTreeEmit -> Bytes.Bytes -> Result String RecordTreeEmitElmMake
recordTreeEmitElmMake recordTree bytes =
    case valueModuleRecordExpressionFromEncodings recordTree.valueModule bytes of
        Err error ->
            Err error

        Ok expression ->
            Ok
                { interfaceModule = recordTree.interfaceModule
                , valueModule = { expression = expression }
                }


buildBase64ElmExpression : Bytes.Bytes -> Result String String
buildBase64ElmExpression bytes =
    case Base64.fromBytes bytes of
        Nothing ->
            Err "Error encoding to base64"

        Just asBase64 ->
            Ok ("\"" ++ asBase64 ++ "\"")


buildUtf8ElmExpression : Bytes.Bytes -> Result String String
buildUtf8ElmExpression bytes =
    case Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes of
        Nothing ->
            Err "Failed to decode bytes as UTF8"

        Just asUtf8 ->
            Ok (stringExpressionFromString asUtf8)


buildUint32Uint8ElmExpression : Bytes.Bytes -> Result String String
buildUint32Uint8ElmExpression bytes =
    let
        uint32_count : Int
        uint32_count =
            Bytes.width bytes // 4

        uint8_offset : Int
        uint8_offset =
            uint32_count * 4

        uint8_count : Int
        uint8_count =
            Bytes.width bytes - uint8_offset

        uint32_decoder : Bytes.Decode.Decoder (List Int)
        uint32_decoder =
            if uint32_count == 0 then
                Bytes.Decode.succeed []

            else
                bytes_decode_list uint32_count (Bytes.Decode.unsignedInt32 Bytes.BE)

        uint8_decoder : Bytes.Decode.Decoder (List Int)
        uint8_decoder =
            if uint8_count == 0 then
                Bytes.Decode.succeed []

            else
                bytes_decode_withOffset
                    uint8_offset
                    (bytes_decode_list uint8_count (Bytes.Decode.unsignedInt32 Bytes.BE))

        expressionFromListInt : List Int -> String
        expressionFromListInt list =
            "[ " ++ String.join ", " (List.map String.fromInt list) ++ " ]"

        recordExpression : List ( String, String ) -> String
        recordExpression fields =
            "{ "
                ++ (fields
                        |> List.map
                            (\( fieldName, fieldValueExpression ) ->
                                fieldName ++ " = " ++ fieldValueExpression
                            )
                        |> String.join ", "
                   )
                ++ " }"

        decoder : Bytes.Decode.Decoder { uint32 : List Int, uint8 : List Int }
        decoder =
            uint32_decoder
                |> Bytes.Decode.andThen
                    (\uint32 ->
                        uint8_decoder |> Bytes.Decode.map (\uint8 -> { uint32 = uint32, uint8 = uint8 })
                    )
    in
    case Bytes.Decode.decode decoder bytes of
        Nothing ->
            Err "Failed decoding bytes to integers"

        Just { uint32, uint8 } ->
            Ok
                (recordExpression
                    [ ( "uint32", expressionFromListInt uint32 )
                    , ( "uint8", expressionFromListInt uint8 )
                    ]
                )


bytes_decode_list : Int -> Bytes.Decode.Decoder a -> Bytes.Decode.Decoder (List a)
bytes_decode_list length aDecoder =
    if length == 0 then
        Bytes.Decode.succeed []

    else
        Bytes.Decode.loop ( length, [] ) (bytes_decode_listStep aDecoder)


bytes_decode_listStep :
    Bytes.Decode.Decoder a
    -> ( Int, List a )
    -> Bytes.Decode.Decoder (Bytes.Decode.Step ( Int, List a ) (List a))
bytes_decode_listStep elementDecoder ( n, elements ) =
    if n <= 0 then
        Bytes.Decode.succeed (Bytes.Decode.Done (List.reverse elements))

    else
        Bytes.Decode.map (\element -> Bytes.Decode.Loop ( n - 1, element :: elements )) elementDecoder


bytes_decode_withOffset : Int -> Bytes.Decode.Decoder a -> Bytes.Decode.Decoder a
bytes_decode_withOffset offset decoder =
    Bytes.Decode.bytes (max 0 offset) |> Bytes.Decode.andThen (\_ -> decoder)


stringExpressionFromString : String -> String
stringExpressionFromString string =
    {- Replacing whole substrings instead of mapping each character keeps the cost linear in
       the string length, which matters for large strings such as the output of 'elm make'.
       Backslashes are escaped first so that the escapes added afterwards remain intact.
    -}
    "\""
        ++ (string
                |> String.replace "\\" "\\\\"
                |> String.replace "\n" "\\n"
                |> String.replace "\u{000D}" "\\r"
                |> String.replace "\"" "\\\""
           )
        ++ "\""


includeFilePathInElmMakeRequest : List String -> Bool
includeFilePathInElmMakeRequest path =
    case List.head (List.reverse path) of
        Nothing ->
            False

        Just fileName ->
            (fileName == "elm.json")
                || String.endsWith ".elm" fileName


declarationWithRangeAsFunctionDeclaration :
    Elm.Syntax.Node.Node Elm.Syntax.Declaration.Declaration
    -> Maybe (Elm.Syntax.Node.Node Elm.Syntax.Expression.Function)
declarationWithRangeAsFunctionDeclaration (Elm.Syntax.Node.Node declarationRange declaration) =
    case declaration of
        Elm.Syntax.Declaration.FunctionDeclaration functionDeclaration ->
            Just (Elm.Syntax.Node.Node declarationRange functionDeclaration)

        _ ->
            Nothing


getTextLinesFromRange : Elm.Syntax.Range.Range -> String -> List String
getTextLinesFromRange rangeRecord text =
    let
        lines : List String
        lines =
            String.lines text

        rangeRecordStart : Elm.Syntax.Range.Location
        rangeRecordStart =
            rangeRecord.start

        rangeRecordEnd : Elm.Syntax.Range.Location
        rangeRecordEnd =
            rangeRecord.end
    in
    sliceRangeFromTextLines
        lines
        (Range
            ( rangeRecordStart.row, rangeRecordStart.column )
            ( rangeRecordEnd.row, rangeRecordEnd.column )
        )


sliceRangeFromTextLines : List String -> Range -> List String
sliceRangeFromTextLines textLines (Range ( startRow, startColumn ) ( endRow, endColumn )) =
    let
        startRowInt : Int
        startRowInt =
            startRow - 1

        endRowInt : Int
        endRowInt =
            endRow - 1

        startColumnInt : Int
        startColumnInt =
            startColumn - 1

        endColumnInt : Int
        endColumnInt =
            endColumn - 1

        rangeRowCount : Int
        rangeRowCount =
            endRowInt - startRowInt

        linesFromStart : List String
        linesFromStart =
            List.drop startRowInt textLines
    in
    if rangeRowCount == 0 then
        case linesFromStart of
            [] ->
                []

            line :: _ ->
                [ String.slice startColumnInt endColumnInt line ]

    else
        let
            firstLine : String
            firstLine =
                case linesFromStart of
                    [] ->
                        ""

                    line :: _ ->
                        String.dropLeft startColumnInt line

            lastLine : String
            lastLine =
                case List.drop rangeRowCount linesFromStart of
                    [] ->
                        ""

                    line :: _ ->
                        String.left endColumnInt line

            middleLines : List String
            middleLines =
                List.take
                    (rangeRowCount - 1)
                    (List.drop 1 linesFromStart)
        in
        List.concat
            [ [ firstLine ]
            , middleLines
            , [ lastLine ]
            ]


indentElmCodeLines : Int -> String -> String
indentElmCodeLines level string =
    let
        indentString : String
        indentString =
            String.repeat level "    "
    in
    String.join
        "\n"
        (String.lines string
            |> List.map (\line -> String.concat [ indentString, line ])
        )


type alias DeclarationFileMatch =
    { relativePath : List String
    , absolutePath : List String
    }


findFileWithPathMatchingRepresentationInFunctionName :
    SourceDirectories
    -> AppFiles
    -> String
    -> Result String ( DeclarationFileMatch, Bytes.Bytes )
findFileWithPathMatchingRepresentationInFunctionName sourceDirs sourceFiles pathPattern =
    case findFileTreeNodeWithPathMatchingRepresentationInFunctionName sourceDirs sourceFiles pathPattern of
        Ok ( matchPath, matchNode ) ->
            case matchNode of
                FileTree.BlobNode blob ->
                    Ok ( matchPath, blob )

                FileTree.TreeNode _ ->
                    Err ("This pattern matches path '" ++ pathPattern ++ "' but the node here is a tree, not a file")

        Err error ->
            Err error


findFileTreeNodeWithPathMatchingRepresentationInFunctionName :
    SourceDirectories
    -> AppFiles
    -> String
    -> Result String ( DeclarationFileMatch, FileTree.FileTreeNode Bytes.Bytes )
findFileTreeNodeWithPathMatchingRepresentationInFunctionName sourceDirs sourceFiles pathPattern =
    let
        fileTree : FileTree.FileTreeNode Bytes.Bytes
        fileTree =
            List.foldl
                (\( filePath, fileContent ) ->
                    FileTree.setNodeAtPathInSortedFileTree
                        ( filePath, FileTree.BlobNode fileContent )
                )
                (FileTree.TreeNode [])
                sourceFiles

        sourceDirectoryPaths : List (List String)
        sourceDirectoryPaths =
            sourceDirs.elmJsonDirectoryPath
                :: (sourceDirs.mainSourceDirectoryPath :: sourceDirs.secondarySourceDirectories)

        nodesWithRepresentations : List ( String, ( DeclarationFileMatch, FileTree.FileTreeNode Bytes.Bytes ) )
        nodesWithRepresentations =
            sourceDirectoryPaths
                |> List.concatMap
                    (\sourceDirPath ->
                        case FileTree.getNodeAtPathFromFileTree sourceDirPath fileTree of
                            Nothing ->
                                []

                            Just sourceDirNode ->
                                sourceDirNode
                                    |> FileTree.listNodesWithPath
                                    |> List.map
                                        (\( nodePathRelative, node ) ->
                                            ( filePathRepresentationInFunctionName nodePathRelative
                                            , ( { relativePath = nodePathRelative
                                                , absolutePath = List.concat [ sourceDirPath, nodePathRelative ]
                                                }
                                              , node
                                              )
                                            )
                                        )
                    )

        nodesRepresentations : List String
        nodesRepresentations =
            nodesWithRepresentations
                |> List.map Tuple.first
                |> Common.listUnique

        nodesGroupedByRepresentation : Dict.Dict String (List ( DeclarationFileMatch, FileTree.FileTreeNode Bytes.Bytes ))
        nodesGroupedByRepresentation =
            nodesRepresentations
                |> List.map
                    (\representation ->
                        ( representation
                        , nodesWithRepresentations
                            |> List.filter (Tuple.first >> (==) representation)
                            |> List.map Tuple.second
                            |> CompileElmAppListExtra.uniqueBy (Tuple.first >> .absolutePath)
                        )
                    )
                |> Dict.fromList
    in
    case Maybe.withDefault [] (Dict.get pathPattern nodesGroupedByRepresentation) of
        [ matchingNode ] ->
            Ok matchingNode

        [] ->
            let
                examplesListItems : List String
                examplesListItems =
                    nodesRepresentations

                examplesListItemsForDisplay : List String
                examplesListItemsForDisplay =
                    List.take 8 examplesListItems

                examplesListItemsDisplayItems : List String
                examplesListItemsDisplayItems =
                    List.concat
                        [ examplesListItemsForDisplay
                        , if examplesListItemsForDisplay == examplesListItems then
                            []

                          else
                            [ "..." ]
                        ]
            in
            [ "Did not find any file or directory with a path matching the representation '"
                ++ pathPattern
                ++ "'."
            , "There are "
                ++ String.fromInt (List.length sourceFiles)
                ++ " files and directories available in this compilation: "
                ++ (examplesListItemsDisplayItems |> String.join ", ")
            ]
                |> String.join "\n"
                |> Err

        matchingFiles ->
            Err
                ("The file path representation '"
                    ++ pathPattern
                    ++ "' is not unique because it matches "
                    ++ String.fromInt (List.length matchingFiles)
                    ++ " of the source files nodes: "
                    ++ String.join ", " (List.map (Tuple.first >> .absolutePath >> String.join "/") matchingFiles)
                )


addOrUpdateFunctionInElmModuleText :
    { functionName : String, mapFunctionLines : Maybe (List String) -> List String }
    -> String
    -> Result String String
addOrUpdateFunctionInElmModuleText { functionName, mapFunctionLines } moduleText =
    moduleText
        |> parseAndMapElmModuleText
            (\parsedModule ->
                case findFunctionDeclaration functionName parsedModule of
                    Nothing ->
                        Ok (String.join "\n\n\n" [ moduleText, String.join "\n" (mapFunctionLines Nothing) ])

                    Just (Elm.Syntax.Node.Node declarationRange _) ->
                        let
                            originalFunctionLines : List String
                            originalFunctionLines =
                                getTextLinesFromRange declarationRange moduleText
                        in
                        Ok
                            (replaceRangeInText declarationRange
                                (always (String.join "\n" (mapFunctionLines (Just originalFunctionLines))))
                                moduleText
                            )
            )


findFunctionDeclaration : String -> Elm.Syntax.File.File -> Maybe (Elm.Syntax.Node.Node Elm.Syntax.Expression.Function)
findFunctionDeclaration functionName parsedModule =
    parsedModule.declarations
        |> List.filterMap declarationWithRangeAsFunctionDeclaration
        |> Common.listFind
            (Elm.Syntax.Node.value
                >> .declaration
                >> Elm.Syntax.Node.value
                >> .name
                >> Elm.Syntax.Node.value
                >> (==) functionName
            )


replaceFunctionBodyInElmModuleText : String -> String -> String -> Result String String
replaceFunctionBodyInElmModuleText functionName body moduleText =
    moduleText
        |> parseAndMapElmModuleText
            (\parsedModule ->
                case findFunctionDeclaration functionName parsedModule of
                    Nothing ->
                        Err ("Did not find function '" ++ functionName ++ "' to replace its body.")

                    Just (Elm.Syntax.Node.Node _ function) ->
                        let
                            expressionRange =
                                function.declaration
                                    |> Elm.Syntax.Node.value
                                    |> .expression
                                    |> Elm.Syntax.Node.range

                            formatBody linePrefix =
                                let
                                    indentation =
                                        if String.trim linePrefix == "" then
                                            linePrefix

                                        else
                                            "    "
                                in
                                String.join ("\n" ++ indentation) (String.lines body)
                        in
                        Ok (replaceRangeInText expressionRange formatBody moduleText)
            )


replaceRangeInText : Elm.Syntax.Range.Range -> (String -> String) -> String -> String
replaceRangeInText range formatReplacement originalText =
    let
        rangeStart =
            range.start

        rangeStartRow : Int
        rangeStartRow =
            rangeStart.row

        rangeStartColumn : Int
        rangeStartColumn =
            rangeStart.column

        originalTextLines : List String
        originalTextLines =
            String.lines originalText

        startLines : List String
        startLines =
            List.take
                (rangeStartRow - 1)
                originalTextLines

        lineStart : String
        lineStart =
            originalTextLines
                |> List.drop (rangeStartRow - 1)
                |> List.head
                |> Maybe.withDefault ""
                |> String.left (rangeStartColumn - 1)

        lineEnd : String
        lineEnd =
            originalTextLines
                |> List.drop (range.end.row - 1)
                |> List.head
                |> Maybe.withDefault ""
                |> String.dropLeft (range.end.column - 1)
    in
    String.join "\n"
        (startLines
            ++ [ lineStart ++ formatReplacement lineStart ++ lineEnd ]
            ++ (originalTextLines |> List.drop range.end.row)
        )


addImportsInElmModuleText : List ( List String, Maybe String ) -> String -> Result String String
addImportsInElmModuleText imports moduleText =
    moduleText
        |> parseAndMapElmModuleText
            (\parsedModule ->
                let
                    moduleTextLines : List String
                    moduleTextLines =
                        String.lines moduleText

                    insertionRow : Int
                    insertionRow =
                        parsedModule.imports
                            |> List.map (Elm.Syntax.Node.range >> .end >> .row)
                            |> List.maximum
                            |> Maybe.withDefault (moduleDocumentationEndRow parsedModule)

                    existingImports : List ( List String, Maybe String )
                    existingImports =
                        List.map
                            (Elm.Syntax.Node.value
                                >> (\moduleImport ->
                                        ( Elm.Syntax.Node.value moduleImport.moduleName
                                        , Maybe.map (Elm.Syntax.Node.value >> String.join ".") moduleImport.moduleAlias
                                        )
                                   )
                            )
                            parsedModule.imports

                    importStatementsLines : List String
                    importStatementsLines =
                        imports
                            |> Common.listUnique
                            |> List.filter (\candidate -> not (List.member candidate existingImports))
                            |> List.map importSyntaxTextFromModuleNameAndAlias
                in
                (List.take insertionRow moduleTextLines
                    ++ importStatementsLines
                    ++ List.drop insertionRow moduleTextLines
                )
                    |> String.join "\n"
                    |> Ok
            )


moduleDocumentationEndRow : Elm.Syntax.File.File -> Int
moduleDocumentationEndRow parsedModule =
    let
        moduleEndRow =
            (Elm.Syntax.Node.range parsedModule.moduleDefinition).end.row

        firstDeclarationRow =
            parsedModule.declarations
                |> List.head
                |> Maybe.map (Elm.Syntax.Node.range >> .start >> .row)
    in
    parsedModule.comments
        |> List.filterMap
            (\(Elm.Syntax.Node.Node range comment) ->
                if
                    String.startsWith "{-|" comment
                        && (range.start.row > moduleEndRow)
                        && (firstDeclarationRow |> Maybe.map ((<) range.end.row) |> Maybe.withDefault True)
                then
                    Just range.end.row

                else
                    Nothing
            )
        |> List.maximum
        |> Maybe.withDefault moduleEndRow


parseAndMapElmModuleText : (Elm.Syntax.File.File -> Result String ok) -> String -> Result String ok
parseAndMapElmModuleText mapDependingOnParsing moduleText =
    case parseElmModuleText moduleText of
        Err error ->
            Err ("Failed to parse Elm module text: " ++ parserDeadEndsToString moduleText error)

        Ok parsedModule ->
            mapDependingOnParsing parsedModule


{-| Consider restricting the interface of `mapElmModuleWithNameIfExists` to not support arbitrary changes to app code but only addition of expose syntax and new modules.
-}
mapElmModuleWithNameIfExists :
    SourceDirectories
    -> ({ filePath : List String } -> String -> err)
    -> String
    -> (( AppFiles, List String, String ) -> Result err ( AppFiles, String ))
    -> AppFiles
    -> Result err AppFiles
mapElmModuleWithNameIfExists sourceDirs errFromString elmModuleName tryMapModuleText appCode =
    let
        elmModuleFilePath : List String
        elmModuleFilePath =
            filePathFromElmModuleName sourceDirs (String.split "." elmModuleName)
    in
    case Common.assocListGet elmModuleFilePath appCode of
        Nothing ->
            Ok appCode

        Just elmModuleFile ->
            case stringFromFileContent elmModuleFile of
                Nothing ->
                    Err (errFromString { filePath = elmModuleFilePath } "Failed to decode file content as string")

                Just moduleText ->
                    tryMapModuleText ( appCode, elmModuleFilePath, moduleText )
                        |> Result.map
                            (\( newAppCode, newModuleText ) ->
                                newAppCode
                                    |> Common.assocListInsert
                                        elmModuleFilePath
                                        (Bytes.Encode.encode (Bytes.Encode.string newModuleText))
                            )


parseSourceFileFunction :
    ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Expression.Function
    -> Result String ( String, InterfaceSourceFilesFunctionConfig )
parseSourceFileFunction currentModule functionDeclaration =
    case parseSourceFileFunctionEncodingFromDeclaration currentModule functionDeclaration of
        Err error ->
            Err ("Failed to parse encoding: " ++ error)

        Ok encodingFromDeclaration ->
            let
                (Elm.Syntax.Node.Node _ declaration) =
                    functionDeclaration.declaration

                (Elm.Syntax.Node.Node _ functionName) =
                    declaration.name
            in
            parseSourceFileFunctionName functionName
                |> Result.map
                    (Tuple.mapSecond
                        (\variant ->
                            { encoding = encodingFromDeclaration.encoding
                            , variant = variant
                            }
                        )
                    )


parseSourceFileFunctionName : String -> Result String ( String, InterfaceSourceFilesFunctionVariant )
parseSourceFileFunctionName functionName =
    case
        parseFlagsAndPathPatternFromFunctionName
            [ ( sourceFileFunctionNameStart, SourceFile )
            , ( sourceFileTreeFunctionNameStart, SourceFileTree )
            ]
            functionName
    of
        Ok ( variant, flags, filePathRepresentation ) ->
            if flags /= [] then
                Err "Flags are not supported in SourceFiles declarations"

            else
                Ok ( filePathRepresentation, variant )

        Err err ->
            Err ("Failed to parse function name flags from " ++ functionName ++ ": " ++ err)


encodingFromSourceFileFieldName : List ( String, InterfaceBlobSingleEncoding )
encodingFromSourceFileFieldName =
    [ ( "base64", Base64Encoding )
    , ( "utf8", Utf8Encoding )
    , ( "bytes", BytesEncoding )
    ]


parseElmMakeModuleFunction :
    ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Expression.Function
    -> Result String ( String, InterfaceElmMakeFunctionConfig )
parseElmMakeModuleFunction currentModule functionDeclaration =
    let
        (Elm.Syntax.Node.Node _ declaration) =
            functionDeclaration.declaration

        (Elm.Syntax.Node.Node _ functionName) =
            declaration.name
    in
    case parseElmMakeModuleFunctionName functionName of
        Err error ->
            Err ("Failed to parse function name from " ++ functionName ++ ": " ++ error)

        Ok referencedName ->
            case functionDeclaration.signature of
                Nothing ->
                    Err "Missing function signature"

                Just (Elm.Syntax.Node.Node _ signature) ->
                    case
                        parseElmMakeFunctionConfigFromTypeAnnotation
                            currentModule
                            signature.typeAnnotation
                    of
                        Err err ->
                            Err
                                ("Failed to parse signature of function "
                                    ++ referencedName
                                    ++ ": "
                                    ++ err
                                )

                        Ok ok ->
                            Ok ( referencedName, ok )


parseElmMakeModuleFunctionName : String -> Result String String
parseElmMakeModuleFunctionName functionName =
    case
        parseFlagsAndPathPatternFromFunctionName
            [ ( elmMakeFunctionNameStart, () )
            ]
            functionName
    of
        Ok ( _, flags, filePathRepresentation ) ->
            if flags /= [] then
                Err "Flags are not supported in ElmMake declarations"

            else
                Ok filePathRepresentation

        Err err ->
            Err ("Failed to parse function name flags from " ++ functionName ++ ": " ++ err)


parseSourceFileFunctionEncodingFromDeclaration :
    ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Expression.Function
    -> Result String { isTree : Bool, encoding : CompilationInterfaceRecordTreeNode InterfaceBlobSingleEncoding }
parseSourceFileFunctionEncodingFromDeclaration currentModule functionDeclaration =
    case functionDeclaration.signature of
        Nothing ->
            Err "Missing signature"

        Just (Elm.Syntax.Node.Node _ signature) ->
            parseSourceFileFunctionEncodingFromElmTypeAnnotation
                currentModule
                signature.typeAnnotation


parseElmMakeFunctionConfigFromTypeAnnotation :
    ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation
    -> Result String InterfaceElmMakeFunctionConfig
parseElmMakeFunctionConfigFromTypeAnnotation currentModule typeAnnotationNode =
    case
        parseElmTypeAndDependenciesRecursivelyFromAnnotation
            []
            ( currentModule, typeAnnotationNode )
    of
        Err (LocatedInSourceFiles _ error) ->
            Err ("Failed to parse type annotation: " ++ error)

        Ok ( typeAnnotation, _ ) ->
            case
                parseInterfaceRecordTree
                    identity
                    (always Ok)
                    typeAnnotation
                    ()
            of
                Err ( path, error ) ->
                    Err ("Failed at path " ++ String.join "." path ++ ": " ++ error)

                Ok recordTree ->
                    parseElmMakeFunctionConfigFromRecordTree recordTree


parseElmMakeFunctionConfigFromRecordTree :
    CompilationInterfaceRecordTreeNode a
    -> Result String InterfaceElmMakeFunctionConfig
parseElmMakeFunctionConfigFromRecordTree =
    parseElmMakeFunctionConfigFromRecordTreeInternal
        { enableDebug = False
        , enableOptimize = False
        , outputType = ElmMakeOutputTypeHtml
        }


parseElmMakeFunctionConfigFromRecordTreeInternal :
    InterfaceElmMakeConfig
    -> CompilationInterfaceRecordTreeNode a
    -> Result String InterfaceElmMakeFunctionConfig
parseElmMakeFunctionConfigFromRecordTreeInternal elmMakeConfig recordTree =
    let
        leafFromTree pathPrefix treeNode =
            case prepareRecordTreeEmitForTreeOrBlobUnderPath pathPrefix treeNode of
                Err err ->
                    Err err

                Ok emitBlob ->
                    Ok (RecordTreeLeaf { elmMakeConfig = elmMakeConfig, emitBlob = emitBlob })
    in
    case recordTree of
        RecordTreeLeaf leaf ->
            leafFromTree [] (RecordTreeLeaf ())

        RecordTreeBranch branch ->
            case
                Common.resultListMapCombine
                    (\( branchName, branchValue ) ->
                        (case integrateElmMakeFunctionRecordFieldName branchName elmMakeConfig of
                            Err _ ->
                                leafFromTree [ branchName ] branchValue

                            Ok newElmMakeConfig ->
                                parseElmMakeFunctionConfigFromRecordTreeInternal newElmMakeConfig branchValue
                        )
                            |> Result.map (Tuple.pair branchName)
                    )
                    branch
            of
                Err err ->
                    Err err

                Ok ok ->
                    Ok (RecordTreeBranch ok)


prepareRecordTreeEmitForTreeOrBlobUnderPath :
    List String
    -> CompilationInterfaceRecordTreeNode a
    -> Result String RecordTreeEmit
prepareRecordTreeEmitForTreeOrBlobUnderPath pathPrefix tree =
    let
        mappingBase64 : { fieldName : String, encoding : InterfaceBlobSingleEncoding }
        mappingBase64 =
            { fieldName = "base64"
            , encoding = Base64Encoding
            }

        mappingUtf8 : { fieldName : String, encoding : InterfaceBlobSingleEncoding }
        mappingUtf8 =
            { fieldName = "utf8"
            , encoding = Utf8Encoding
            }

        mappingUint32Uint8 : { fieldName : String, encoding : InterfaceBlobSingleEncoding }
        mappingUint32Uint8 =
            { fieldName = "uint32_uint8"
            , encoding = Uint32Uint8Encoding
            }

        fromUint32Uint8ToBytes : String
        fromUint32Uint8ToBytes =
            [ "|> EncodeBytes.bytes_encoder_from_uint32_uint8"
            , "|> Bytes.Encode.encode"
            ]
                |> String.join " "

        mappingBytes :
            ( { fieldName : String
              , encoding : InterfaceBlobSingleEncoding
              }
            , Maybe String
            )
        mappingBytes =
            ( mappingUint32Uint8, Just fromUint32Uint8ToBytes )

        mapToValueDict :
            List
                ( List String
                , ( { fieldName : String, encoding : InterfaceBlobSingleEncoding }, Maybe String )
                )
        mapToValueDict =
            [ ( [ "base64" ], ( mappingBase64, Nothing ) )
            , ( [ "bytes" ], mappingBytes )
            , ( [], mappingBytes )
            , ( [ "utf8" ], ( mappingUtf8, Nothing ) )

            -- , ( [ "gzip", "base64" ], ( mappingGZipBase64, Nothing ) )
            ]

        attemptMapLeaf : List String -> a -> Result String RecordTreeEmitBlobIntermediateResult
        attemptMapLeaf leafPath _ =
            let
                path : List String
                path =
                    List.concat [ pathPrefix, leafPath ]
            in
            case Common.assocListGet path mapToValueDict of
                Nothing ->
                    Err ("Found no mapping for path " ++ String.join "." path)

                Just ( valueModule, maybeMappingInInterfaceModule ) ->
                    Ok
                        { interfaceModule =
                            \{ sourceExpression } ->
                                let
                                    beforeMapping : String
                                    beforeMapping =
                                        sourceExpression ++ "." ++ valueModule.fieldName
                                in
                                case maybeMappingInInterfaceModule of
                                    Nothing ->
                                        beforeMapping

                                    Just mappingInInterfaceModule ->
                                        "(" ++ beforeMapping ++ ") " ++ mappingInInterfaceModule
                        , valueModule =
                            { fieldName = valueModule.fieldName
                            , encoding = valueModule.encoding
                            }
                        }
    in
    case attemptMapRecordTreeLeaves [] attemptMapLeaf tree of
        Err errorList ->
            Err
                (String.join ", "
                    (List.map
                        (\( errorPath, error ) ->
                            "Error at path " ++ String.join "." errorPath ++ ": " ++ error
                        )
                        errorList
                    )
                )

        Ok mappedTree ->
            Ok
                { interfaceModule = mappedTree |> mapRecordTreeLeaves .interfaceModule
                , valueModule =
                    \valueBytes ->
                        mappedTree
                            |> enumerateLeavesFromRecordTree []
                            |> Common.resultListMapCombine
                                (\( _, leaf ) ->
                                    case buildBlobExpression leaf.valueModule.encoding valueBytes of
                                        Err err ->
                                            Err
                                                ("Failed to build expression for field '"
                                                    ++ leaf.valueModule.fieldName
                                                    ++ "': "
                                                    ++ err
                                                )

                                        Ok expression ->
                                            Ok ( leaf.valueModule.fieldName, { expression = expression } )
                                )
                }


buildBlobExpression : InterfaceBlobSingleEncoding -> Bytes.Bytes -> Result String String
buildBlobExpression encoding bytes =
    case encoding of
        Base64Encoding ->
            buildBase64ElmExpression bytes

        Utf8Encoding ->
            buildUtf8ElmExpression bytes

        BytesEncoding ->
            buildUint32Uint8ElmExpression bytes

        Uint32Uint8Encoding ->
            buildUint32Uint8ElmExpression bytes


integrateElmMakeFunctionRecordFieldName : String -> InterfaceElmMakeConfig -> Result String InterfaceElmMakeConfig
integrateElmMakeFunctionRecordFieldName fieldName configBefore =
    case fieldName of
        "debug" ->
            Ok { configBefore | enableDebug = True }

        "optimize" ->
            Ok { configBefore | enableOptimize = True }

        "html" ->
            Ok { configBefore | outputType = ElmMakeOutputTypeHtml }

        "javascript" ->
            Ok { configBefore | outputType = ElmMakeOutputTypeJs }

        _ ->
            Err ("Unsupported field name: " ++ fieldName)


parseSourceFileFunctionEncodingFromElmTypeAnnotation :
    ( List String, Elm.Syntax.File.File )
    -> Elm.Syntax.Node.Node Elm.Syntax.TypeAnnotation.TypeAnnotation
    -> Result String { isTree : Bool, encoding : CompilationInterfaceRecordTreeNode InterfaceBlobSingleEncoding }
parseSourceFileFunctionEncodingFromElmTypeAnnotation currentModule typeAnnotationNode =
    case
        parseElmTypeAndDependenciesRecursivelyFromAnnotation
            []
            ( currentModule, typeAnnotationNode )
    of
        Err (LocatedInSourceFiles _ error) ->
            Err ("Failed to parse type annotation: " ++ error)

        Ok ( typeAnnotation, _ ) ->
            parseSourceFileFunctionFromTypeAnnotation typeAnnotation


parseSourceFileFunctionFromTypeAnnotation :
    ElmTypeAnnotation
    -> Result String { isTree : Bool, encoding : CompilationInterfaceRecordTreeNode InterfaceBlobSingleEncoding }
parseSourceFileFunctionFromTypeAnnotation typeAnnotation =
    case typeAnnotation of
        RecordElmType _ ->
            case parseSourceFileFunctionEncodingFromTypeAnnotation typeAnnotation of
                Ok encoding ->
                    Ok { isTree = False, encoding = encoding }

                Err err ->
                    Err ("Failed to parse record type annotation: " ++ err)

        InstanceElmType instance ->
            let
                continueWithErrorUnexpectedInst : String -> Result String value
                continueWithErrorUnexpectedInst detail =
                    Err ("Unexpected shape of instantiation: " ++ detail)
            in
            case instance.instantiated of
                ChoiceElmType ( instantiatedTypeNameModule, instantiatedTypeNameLocal ) ->
                    if "FileTreeNode" /= instantiatedTypeNameLocal then
                        continueWithErrorUnexpectedInst
                            ("instatiatedTypeName: "
                                ++ String.join "."
                                    (List.concat
                                        [ instantiatedTypeNameModule
                                        , [ instantiatedTypeNameLocal ]
                                        ]
                                    )
                            )

                    else
                        case instance.arguments of
                            [ singleArgument ] ->
                                case parseSourceFileFunctionEncodingFromTypeAnnotation singleArgument of
                                    Err err ->
                                        Err ("Failed to parse argument: " ++ err)

                                    Ok encoding ->
                                        Ok { isTree = True, encoding = encoding }

                            _ ->
                                continueWithErrorUnexpectedInst
                                    ("Unexpected number of arguments: "
                                        ++ String.fromInt (List.length instance.arguments)
                                    )

                _ ->
                    continueWithErrorUnexpectedInst "Instantiated is not a choice type"

        _ ->
            Ok { isTree = False, encoding = RecordTreeLeaf BytesEncoding }


parseSourceFileFunctionEncodingFromTypeAnnotation :
    ElmTypeAnnotation
    -> Result String (CompilationInterfaceRecordTreeNode InterfaceBlobSingleEncoding)
parseSourceFileFunctionEncodingFromTypeAnnotation typeAnnotation =
    case
        parseInterfaceRecordTree
            identity
            integrateSourceFilesFunctionRecordFieldName
            typeAnnotation
            BytesEncoding
    of
        Err ( path, error ) ->
            Err ("Failed at path " ++ String.join "." path ++ ": " ++ error)

        Ok ok ->
            Ok ok


integrateSourceFilesFunctionRecordFieldName :
    String
    -> InterfaceBlobSingleEncoding
    -> Result String InterfaceBlobSingleEncoding
integrateSourceFilesFunctionRecordFieldName fieldName configBefore =
    -- TODO: Aggregate different encodings
    case Common.assocListGet fieldName encodingFromSourceFileFieldName of
        Just encoding ->
            Ok encoding

        Nothing ->
            Err ("Unsupported field name: " ++ fieldName)


parseFlagsAndPathPatternFromFunctionName : List ( String, prefix ) -> String -> Result String ( prefix, List String, String )
parseFlagsAndPathPatternFromFunctionName prefixes functionName =
    case String.split functionNameFlagsSeparator functionName of
        [] ->
            Err "String.split returned empty list"

        [ _ ] ->
            Err "Did not find separator between flags and path"

        prefixAndFlags :: rest ->
            let
                path : String
                path =
                    String.join functionNameFlagsSeparator rest

                continueWithPrefixStringAndFlags prefixString flags =
                    case Common.assocListGet prefixString prefixes of
                        Nothing ->
                            Err ("Unknown prefix: '" ++ prefixString ++ "'")

                        Just prefix ->
                            Ok
                                ( prefix
                                , flags
                                , path
                                )
            in
            case String.split "__" prefixAndFlags of
                [] ->
                    Err "String.split returned empty list"

                [ prefix ] ->
                    continueWithPrefixStringAndFlags prefix []

                prefix :: flags ->
                    continueWithPrefixStringAndFlags prefix flags


emitRecordExpressionFromRecordTree : (a -> String) -> CompilationInterfaceRecordTreeNode a -> String
emitRecordExpressionFromRecordTree expressionFromLeafValue tree =
    case tree of
        RecordTreeLeaf leaf ->
            expressionFromLeafValue leaf

        RecordTreeBranch fields ->
            let
                fieldsExpressions : List String
                fieldsExpressions =
                    fields
                        |> List.map
                            (\( fieldName, encodingExpression ) ->
                                fieldName
                                    ++ " = "
                                    ++ emitRecordExpressionFromRecordTree
                                        expressionFromLeafValue
                                        encodingExpression
                            )
            in
            "{ " ++ String.join "\n, " fieldsExpressions ++ "\n}"


attemptMapRecordTreeLeaves :
    List String
    -> (List String -> a -> Result e b)
    -> CompilationInterfaceRecordTreeNode a
    -> Result (List ( List String, e )) (CompilationInterfaceRecordTreeNode b)
attemptMapRecordTreeLeaves pathPrefix attemptMapLeaf tree =
    case tree of
        RecordTreeLeaf leaf ->
            case attemptMapLeaf pathPrefix leaf of
                Err error ->
                    Err [ ( [], error ) ]

                Ok ok ->
                    Ok (RecordTreeLeaf ok)

        RecordTreeBranch fields ->
            let
                ( errors, successes ) =
                    fields
                        |> List.map
                            (\( fieldName, fieldNode ) ->
                                case
                                    attemptMapRecordTreeLeaves
                                        (pathPrefix ++ [ fieldName ])
                                        attemptMapLeaf
                                        fieldNode
                                of
                                    Err error ->
                                        Err (List.map (Tuple.mapFirst ((::) fieldName)) error)

                                    Ok ok ->
                                        Ok ( fieldName, ok )
                            )
                        |> listResultPartition
                        |> Tuple.mapFirst List.concat
            in
            if errors == [] then
                Ok (RecordTreeBranch successes)

            else
                Err errors


listResultPartition : List (Result e a) -> ( List e, List a )
listResultPartition results =
    List.foldr
        (\r ( err, succ ) ->
            case r of
                Ok v ->
                    ( err, v :: succ )

                Err e ->
                    ( e :: err, succ )
        )
        ( [], [] )
        results


mapRecordTreeLeaves : (a -> b) -> CompilationInterfaceRecordTreeNode a -> CompilationInterfaceRecordTreeNode b
mapRecordTreeLeaves mapLeaf tree =
    case tree of
        RecordTreeLeaf leaf ->
            RecordTreeLeaf (mapLeaf leaf)

        RecordTreeBranch fields ->
            fields
                |> List.map
                    (\( fieldName, fieldNode ) ->
                        mapRecordTreeLeaves mapLeaf fieldNode
                            |> Tuple.pair fieldName
                    )
                |> RecordTreeBranch


parseInterfaceRecordTree :
    (String -> e)
    -> (String -> leaf -> Result e leaf)
    -> ElmTypeAnnotation
    -> leaf
    -> Result ( List String, e ) (CompilationInterfaceRecordTreeNode leaf)
parseInterfaceRecordTree errorFromString integrateFieldName typeAnnotation seed =
    let
        errorUnsupportedType : String -> Result ( List a, e ) value
        errorUnsupportedType typeText =
            Err ( [], errorFromString ("Unsupported type: " ++ typeText) )
    in
    case typeAnnotation of
        RecordElmType record ->
            record.fields
                |> Common.resultListMapCombine
                    (\( fieldName, fieldType ) ->
                        case integrateFieldName fieldName seed of
                            Err err ->
                                Err ( [ fieldName ], err )

                            Ok withFieldNameIntegrated ->
                                case
                                    parseInterfaceRecordTree errorFromString
                                        integrateFieldName
                                        fieldType
                                        withFieldNameIntegrated
                                of
                                    Err ( errFst, errSnd ) ->
                                        Err ( fieldName :: errFst, errSnd )

                                    Ok ok ->
                                        Ok ( fieldName, ok )
                    )
                |> Result.map RecordTreeBranch

        ChoiceElmType _ ->
            errorUnsupportedType "choice"

        InstanceElmType _ ->
            errorUnsupportedType "instance"

        TupleElmType _ ->
            errorUnsupportedType "tuple"

        LeafElmType _ ->
            Ok (RecordTreeLeaf seed)

        GenericType _ ->
            errorUnsupportedType "generic"

        UnitType ->
            Ok (RecordTreeBranch [])


enumerateLeavesFromRecordTree :
    List String
    -> CompilationInterfaceRecordTreeNode a
    -> List ( List String, a )
enumerateLeavesFromRecordTree prefix node =
    case node of
        RecordTreeLeaf leaf ->
            [ ( prefix, leaf ) ]

        RecordTreeBranch children ->
            List.concatMap
                (\( fieldName, child ) ->
                    enumerateLeavesFromRecordTree
                        (List.concat [ prefix, [ fieldName ] ])
                        child
                )
                children


filePathRepresentationInFunctionName : List String -> String
filePathRepresentationInFunctionName pathItems =
    String.map
        (\char ->
            if Char.isAlphaNum char then
                char

            else
                '_'
        )
        (String.join "_" pathItems)


addModulesFromTextToAppFiles : SourceDirectories -> List String -> AppFiles -> AppFiles
addModulesFromTextToAppFiles sourceDirs modulesToAdd sourceFiles =
    List.foldl
        (\moduleToAdd prevFiles ->
            case parseElmModuleText moduleToAdd of
                Err _ ->
                    prevFiles

                Ok moduleToAddSyntax ->
                    let
                        (Elm.Syntax.Node.Node _ moduleDefinition) =
                            moduleToAddSyntax.moduleDefinition

                        filePath =
                            filePathFromElmModuleName
                                sourceDirs
                                (Elm.Syntax.Module.moduleName moduleDefinition)
                    in
                    Common.assocListInsert
                        filePath
                        (fileContentFromString moduleToAdd)
                        prevFiles
        )
        sourceFiles
        modulesToAdd


elmModuleNameFromFilePath : SourceDirectories -> List String -> Maybe (List String)
elmModuleNameFromFilePath sourceDirs filePath =
    case List.reverse filePath of
        [] ->
            Nothing

        fileName :: directoryNameReversed ->
            if not (String.endsWith ".elm" (String.toLower fileName)) then
                Nothing

            else
                let
                    moduleNameLastItem =
                        String.dropRight 4 fileName

                    directoryName =
                        List.reverse directoryNameReversed

                    sourceDirectoryPaths =
                        sourceDirs.mainSourceDirectoryPath
                            :: sourceDirs.secondarySourceDirectories
                in
                Common.listMapFind
                    (\sourceDir ->
                        if CompileElmAppListExtra.isPrefixOf sourceDir directoryName then
                            Just (List.drop (List.length sourceDir) directoryName ++ [ moduleNameLastItem ])

                        else
                            Nothing
                    )
                    sourceDirectoryPaths


filePathFromElmModuleName : SourceDirectories -> List String -> List String
filePathFromElmModuleName sourceDirs elmModuleName =
    case elmModuleName |> List.reverse of
        [] ->
            []

        moduleLastName :: reversedDirectoryNames ->
            sourceDirs.mainSourceDirectoryPath ++ List.reverse ((moduleLastName ++ ".elm") :: reversedDirectoryNames)


parseElmModuleText : String -> Result (List Parser.DeadEnd) Elm.Syntax.File.File
parseElmModuleText =
    Elm.Parser.parseToFile


stringFromFileContent : Bytes.Bytes -> Maybe String
stringFromFileContent bytes =
    Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes


fileContentFromString : String -> Bytes.Bytes
fileContentFromString string =
    Bytes.Encode.encode
        (Bytes.Encode.string string)


parserDeadEndsToString : String -> List Parser.DeadEnd -> String
parserDeadEndsToString parsedText deadEnds =
    String.concat (List.intersperse "; " (List.map (parserDeadEndToString parsedText) deadEnds))


parserDeadEndToString : String -> Parser.DeadEnd -> String
parserDeadEndToString parsedText deadend =
    parserProblemToString deadend.problem
        ++ " at row "
        ++ String.fromInt deadend.row
        ++ ", col "
        ++ String.fromInt deadend.col
        ++ ": '"
        ++ (parsedText |> String.lines |> List.drop (deadend.row - 2) |> List.take 4 |> String.join "\n")
        ++ "'"


parserProblemToString : Parser.Problem -> String
parserProblemToString p =
    case p of
        Parser.Expecting s ->
            "expecting '" ++ s ++ "'"

        Parser.ExpectingInt ->
            "expecting int"

        Parser.ExpectingHex ->
            "expecting hex"

        Parser.ExpectingOctal ->
            "expecting octal"

        Parser.ExpectingBinary ->
            "expecting binary"

        Parser.ExpectingFloat ->
            "expecting float"

        Parser.ExpectingNumber ->
            "expecting number"

        Parser.ExpectingVariable ->
            "expecting variable"

        Parser.ExpectingSymbol s ->
            "expecting symbol '" ++ s ++ "'"

        Parser.ExpectingKeyword s ->
            "expecting keyword '" ++ s ++ "'"

        Parser.ExpectingEnd ->
            "expecting end"

        Parser.UnexpectedChar ->
            "unexpected char"

        Parser.Problem s ->
            "problem " ++ s

        Parser.BadRepeat ->
            "bad repeat"


listFoldlToAggregateResult : (a -> b -> Result e b) -> Result e b -> List a -> Result e b
listFoldlToAggregateResult getElementResult =
    List.foldl
        (\element previousAggregateResult ->
            case previousAggregateResult of
                Ok previousAggregate ->
                    getElementResult element previousAggregate

                Err e ->
                    Err e
        )


dependencyKeysAreEqual : DependencyKey -> DependencyKey -> Bool
dependencyKeysAreEqual a b =
    case ( a, b ) of
        ( ElmMakeDependency elmMakeA, ElmMakeDependency elmMakeB ) ->
            elmMakeRequestsAreEqual elmMakeA elmMakeB


elmMakeRequestsAreEqual : ElmMakeRequestStructure -> ElmMakeRequestStructure -> Bool
elmMakeRequestsAreEqual a b =
    (a == b) && areAppFilesContentsEqual a.files b.files


mapLocatedInSourceFiles : (a -> b) -> LocatedInSourceFiles a -> LocatedInSourceFiles b
mapLocatedInSourceFiles mapLocated (LocatedInSourceFiles location located) =
    LocatedInSourceFiles
        location
        (mapLocated located)


locatedInSourceFilesFromJustFilePath : { filePath : List String } -> err -> LocatedInSourceFiles err
locatedInSourceFilesFromJustFilePath { filePath } err =
    LocatedInSourceFiles { filePath = filePath, locationInModuleText = Elm.Syntax.Range.emptyRange } err


syntaxRangeCoveringCompleteString : String -> Elm.Syntax.Range.Range
syntaxRangeCoveringCompleteString string =
    let
        lines : List String
        lines =
            String.lines string
    in
    { start = { row = 1, column = 1 }
    , end =
        { row = List.length lines + 1
        , column =
            case lines |> List.reverse |> List.head of
                Nothing ->
                    1

                Just lastLine ->
                    String.length lastLine + 1
        }
    }


syntaxRangeCoveringCompleteModule : Elm.Syntax.File.File -> Elm.Syntax.Range.Range
syntaxRangeCoveringCompleteModule file =
    [ [ Elm.Syntax.Node.range file.moduleDefinition ]
    , List.map Elm.Syntax.Node.range file.comments
    , List.map Elm.Syntax.Node.range file.imports
    , List.map Elm.Syntax.Node.range file.declarations
    ]
        |> List.concat
        |> Elm.Syntax.Range.combine


areAppFilesContentsEqual : AppFiles -> AppFiles -> Bool
areAppFilesContentsEqual a b =
    {- Avoid bug in Elm core library as reported at https://github.com/elm/bytes/issues/15 :
       Convert to other representation before comparing.
       TODO: Remove conversion after switching to platorm that supports bytes comparison.
    -}
    let
        representationForComparison =
            List.map
                (\( _, fileContent ) ->
                    Base64.fromBytes fileContent
                )
    in
    representationForComparison a == representationForComparison b


resultCombineConcatenatingErrors : List (Result err ok) -> Result (List err) (List ok)
resultCombineConcatenatingErrors =
    List.foldl
        (\result previousAggregate ->
            case previousAggregate of
                Err previousErrors ->
                    Err
                        (case result of
                            Err error ->
                                error :: previousErrors

                            Ok _ ->
                                previousErrors
                        )

                Ok previousList ->
                    case result of
                        Err error ->
                            Err [ error ]

                        Ok newItem ->
                            Ok (previousList ++ [ newItem ])
        )
        (Ok [])


importSyntaxTextFromModuleNameAndAlias : ( List String, Maybe String ) -> String
importSyntaxTextFromModuleNameAndAlias ( moduleName, maybeAlias ) =
    let
        moduleNameFlat : String
        moduleNameFlat =
            String.join "." moduleName
    in
    case maybeAlias of
        Nothing ->
            "import " ++ moduleNameFlat

        Just aliasString ->
            "import " ++ moduleNameFlat ++ " as " ++ aliasString


modulesToAddForBytesCoding : List String
modulesToAddForBytesCoding =
    [ String.trimLeft """
module CompilerGenerated.EncodeBytes exposing (..)

import Bytes
import Bytes.Encode


bytes_encoder_from_uint32_uint8 : { uint32 : List Int, uint8 : List Int } -> Bytes.Encode.Encoder
bytes_encoder_from_uint32_uint8 { uint32, uint8 } =
    [ uint32 |> List.map (Bytes.Encode.unsignedInt32 Bytes.BE)
    , uint8 |> List.map Bytes.Encode.unsignedInt8
    ]
        |> List.concat
        |> Bytes.Encode.sequence

"""
    ]


modulesToAddForBase64Coding : List String
modulesToAddForBase64Coding =
    [ -- https://github.com/danfishgold/base64-bytes/blob/ee966331d3819f56244145ed485ab13b0dc4f45a/src/Base64.elm
      String.trimLeft
        """
module CompilerGenerated.Base64 exposing
    ( fromBytes, fromString, toBytes, toString
    , encoder, decoder
    )

{-| This package can convert
[bytes](https://package.elm-lang.org/packages/elm/bytes/latest/)
to Base64 strings and vice versa.


# Conversion

@docs fromBytes, fromString, toBytes, toString


# Bytes Encoder and Decoder

Slightly lower level functions.

[`fromBytes`](#fromBytes) and [`toBytes`](#toBytes) functions
are pretty much wrappers around these functions.

@docs encoder, decoder

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Bytes.Encode
import CompilerGenerated.Decode as Decode
import CompilerGenerated.Encode as Encode


{-| Convert bytes to a Base64 string.
If you want more control over the process, you should use [`decoder`](#decoder).

This function should never return `Nothing`, but it uses
[`Bytes.Decode.decode`](https://package.elm-lang.org/packages/elm/bytes/latest/Bytes-Decode#decode),
which returns a `Maybe String`.

-}
fromBytes : Bytes -> Maybe String
fromBytes =
    Decode.fromBytes


{-| Encode a string into a Base64 string.
This function is a wrapper around [`fromBytes`](#fromBytes).

Similarly, it should never return `Nothing`, but alas, [`Bytes.Decode.decode`](https://package.elm-lang.org/packages/elm/bytes/latest/Bytes-Decode#decode),
which [`fromBytes`](#fromBytes) uses, returns a `Maybe String`.

-}
fromString : String -> Maybe String
fromString string =
    string
        |> Bytes.Encode.string
        |> Bytes.Encode.encode
        |> fromBytes


{-| Convert a Base64 string to bytes.
If you want more control over the process, you should use [`encoder`](#encoder).

This function fails (returns `Nothing`) if you give it an invalid Base64 sequence.

-}
toBytes : String -> Maybe Bytes
toBytes =
    Encode.toBytes


{-| Decode a Base64 string into a string.
This function is a wrapper around [`toBytes`](#toBytes).

It will fail (return `Nothing`) if you give it an invalid Base64 sequence.

-}
toString : String -> Maybe String
toString b64String =
    case toBytes b64String of
        Nothing ->
            Nothing

        Just b64Bytes ->
            Bytes.Decode.decode
                (Bytes.Decode.string (Bytes.width b64Bytes))
                b64Bytes


{-| `decoder width` is a bytes decoder that will convert `width` bytes into a
Base64 string.

It's used in [`fromBytes`](#fromBytes):

    fromBytes : Bytes -> Maybe String
    fromBytes bytes =
        Bytes.Decode.decode (decoder (Bytes.width bytes)) bytes

-}
decoder : Int -> Bytes.Decode.Decoder String
decoder =
    Decode.decoder


{-| `encoder` returns a bytes encoder. It fails if the string that is passed
to it is not a valid Base64 sequence.

It's used in [`toBytes`](#toBytes):

    toBytes : String -> Maybe Bytes
    toBytes string =
        Maybe.map Bytes.Encode.encode (encoder string)

-}
encoder : String -> Maybe Bytes.Encode.Encoder
encoder =
    Encode.encoder
"""
    , String.trimLeft """
module CompilerGenerated.Encode exposing (encoder, toBytes)

import Bitwise
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Encode as Encode exposing (Encoder)


toBytes : String -> Maybe Bytes
toBytes string =
    Maybe.map Encode.encode (encoder string)


encoder : String -> Maybe Encode.Encoder
encoder string =
    encodeChunks string []
        |> Maybe.map (List.reverse >> Encode.sequence)


{-| Big picture:

  - read 4 base64 characters
  - convert them to 3 bytes (24 bits)
  - encode these bytes

-}
encodeChunks : String -> List Encoder -> Maybe (List Encoder)
encodeChunks input accum =
    {- Performance Note

       slice and toList is just as fast as (possibly a little faster than) repeated `String.uncons`,
       but this code is much more readable
    -}
    case String.toList (String.left 4 input) of
        [] ->
            Just accum

        [ a, b, c, d ] ->
            case encodeCharacters a b c d of
                Just enc ->
                    encodeChunks (String.dropLeft 4 input) (enc :: accum)

                Nothing ->
                    Nothing

        [ a, b, c ] ->
            case encodeCharacters a b c '=' of
                Nothing ->
                    Nothing

                Just enc ->
                    Just (enc :: accum)

        [ a, b ] ->
            case encodeCharacters a b '=' '=' of
                Nothing ->
                    Nothing

                Just enc ->
                    Just (enc :: accum)

        _ ->
            Nothing


{-| Convert 4 characters to 24 bits (as an Encoder)
-}
encodeCharacters : Char -> Char -> Char -> Char -> Maybe Encoder
encodeCharacters a b c d =
    {- Performance notes

       We use bitshifts and other bitwise operators here. They are much faster than the alternatives.
       This may not normally matter but this function is called a lot so even small increases
       in efficiency are noticable

       Secondly, we combine two `uint8` into one `uint16 BE`. This has no direct speed benefit
       (elm/bytes uses a DataView, which only natively supports adding/reading uint8)
       but having fewer list items decreases # of encoding steps and allocation,
       and is therefore faster.
    -}
    if isValidChar a && isValidChar b then
        let
            n1 =
                unsafeConvertChar a

            n2 =
                unsafeConvertChar b
        in
        -- `=` is the padding character, and must be special-cased
        -- only the `c` and `d` char are allowed to be padding
        case d of
            '=' ->
                case c of
                    '=' ->
                        let
                            n =
                                Bitwise.or
                                    (Bitwise.shiftLeftBy 18 n1)
                                    (Bitwise.shiftLeftBy 12 n2)

                            b1 =
                                -- masking higher bits is not needed, Encode.unsignedInt8 ignores higher bits
                                Bitwise.shiftRightBy 16 n
                        in
                        Just (Encode.unsignedInt8 b1)

                    _ ->
                        if isValidChar c then
                            let
                                n3 =
                                    unsafeConvertChar c

                                n =
                                    Bitwise.or
                                        (Bitwise.or (Bitwise.shiftLeftBy 18 n1) (Bitwise.shiftLeftBy 12 n2))
                                        (Bitwise.shiftLeftBy 6 n3)

                                combined =
                                    Bitwise.shiftRightBy 8 n
                            in
                            Just (Encode.unsignedInt16 BE combined)

                        else
                            Nothing

            _ ->
                if isValidChar c && isValidChar d then
                    let
                        n3 =
                            unsafeConvertChar c

                        n4 =
                            unsafeConvertChar d

                        n =
                            Bitwise.or
                                (Bitwise.or (Bitwise.shiftLeftBy 18 n1) (Bitwise.shiftLeftBy 12 n2))
                                (Bitwise.or (Bitwise.shiftLeftBy 6 n3) n4)

                        b3 =
                            -- Masking the higher bits is not needed: Encode.unsignedInt8 ignores higher bits
                            n

                        combined =
                            Bitwise.shiftRightBy 8 n
                    in
                    Just
                        (Encode.sequence
                            [ Encode.unsignedInt16 BE combined
                            , Encode.unsignedInt8 b3
                            ]
                        )

                else
                    Nothing

    else
        Nothing


{-| is the character a base64 digit?

The base16 digits are: A-Z, a-z, 0-1, '+' and '/'

-}
isValidChar : Char -> Bool
isValidChar c =
    if Char.isAlphaNum c then
        True

    else
        case c of
            '+' ->
                True

            '/' ->
                True

            _ ->
                False


{-| Convert a base64 character/digit to its index

See also [Wikipedia](https://en.wikipedia.org/wiki/Base64#Base64_table)

-}
unsafeConvertChar : Char -> Int
unsafeConvertChar char =
    {- Performance Note

       Working with the key directly is faster than using e.g. `Char.isAlpha` and `Char.isUpper`
    -}
    let
        key =
            Char.toCode char
    in
    if key >= 65 && key <= 90 then
        -- A-Z
        key - 65

    else if key >= 97 && key <= 122 then
        -- a-z
        (key - 97) + 26

    else if key >= 48 && key <= 57 then
        -- 0-9
        (key - 48) + 26 + 26

    else
        case char of
            '+' ->
                62

            '/' ->
                63

            _ ->
                -1
"""
    , String.trimLeft """
module CompilerGenerated.Decode exposing (decoder, fromBytes)

import Bitwise
import Bytes exposing (Bytes)
import Bytes.Decode as Decode


fromBytes : Bytes -> Maybe String
fromBytes bytes =
    Decode.decode (decoder (Bytes.width bytes)) bytes


decoder : Int -> Decode.Decoder String
decoder width =
    Decode.loop { remaining = width, string = "" } loopHelp



-- INTERNALS


{-| Base64 uses 6 bits per digit (because 2^6 == 64)
and can nicely store 4 digits in 24 bits, which are 3 bytes.

The decoding process is thus roughly:

  - read a 3-byte chunk
  - extract the 4 6-bit segments
  - convert those segments into characters

But the input does not need to have a multiple of 4 characters,
so at the end of the string some characters can be omitted.
This means there may be 2 or 1 bytes remaining at the end. We have to cover those cases!

-}
loopHelp : { remaining : Int, string : String } -> Decode.Decoder (Decode.Step { remaining : Int, string : String } String)
loopHelp { remaining, string } =
    if remaining >= 18 then
        -- Note: this case is heavily optimized.
        -- For the general idea of what this function does, the `remaining >= 3` case is more illustrative.
        decode18Bytes
            |> Decode.map
                (\\result ->
                    Decode.Loop
                        { remaining = remaining - 18
                        , string = string ++ result
                        }
                )

    else if remaining >= 3 then
        let
            helper a b c =
                let
                    combined =
                        Bitwise.or (Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b)) c
                in
                Decode.Loop
                    { remaining = remaining - 3
                    , string = string ++ bitsToChars combined 0
                    }
        in
        Decode.map3 helper
            Decode.unsignedInt8
            Decode.unsignedInt8
            Decode.unsignedInt8

    else if remaining == 0 then
        Decode.succeed (Decode.Done string)

    else if remaining == 2 then
        let
            helper a b =
                let
                    combined =
                        Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b)
                in
                Decode.Done (string ++ bitsToChars combined 1)
        in
        Decode.map2 helper
            Decode.unsignedInt8
            Decode.unsignedInt8

    else
        -- remaining == 1
        Decode.map (\\a -> Decode.Done (string ++ bitsToChars (Bitwise.shiftLeftBy 16 a) 2))
            Decode.unsignedInt8


{-| Mask that can be used to get the lowest 6 bits of a binary number
-}
lowest6BitsMask : Int
lowest6BitsMask =
    63


{-| Turn the decoded bits (at most 24, can be fewer because of padding) into 4 base64 characters.

(- - - - - - - -)(- - - - - - - -)(- - - - - - - -)
(- - - - - -|- - - - - -|- - - - - -|- - - - - -)

-}
bitsToChars : Int -> Int -> String
bitsToChars bits missing =
    {- Performance Notes

       `String.cons` proved to be the fastest way of combining characters into a string
       see also https://github.com/danfishgold/base64-bytes/pull/3#discussion_r342321940

       The input is 24 bits, which we have to partition into 4 6-bit segments. We achieve this by
       shifting to the right by (a multiple of) 6 to remove unwanted bits on the right, then `Bitwise.and`
       with `0b111111` (which is 2^6 - 1 or 63) (so, 6 1s) to remove unwanted bits on the left.

    -}
    let
        -- any 6-bit number is a valid base64 digit, so this is actually safe
        p =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits)

        q =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) lowest6BitsMask)

        r =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) lowest6BitsMask)

        s =
            unsafeToChar (Bitwise.and bits lowest6BitsMask)
    in
    case missing of
        -- case `0` is the most common, so put it first.
        0 ->
            String.cons p (String.cons q (String.cons r (String.fromChar s)))

        1 ->
            String.cons p (String.cons q (String.cons r "="))

        2 ->
            String.cons p (String.cons q "==")

        _ ->
            ""


{-| Base64 index to character/digit
-}
unsafeToChar : Int -> Char
unsafeToChar n =
    if n <= 25 then
        -- uppercase characters
        Char.fromCode (65 + n)

    else if n <= 51 then
        -- lowercase characters
        Char.fromCode (97 + (n - 26))

    else if n <= 61 then
        -- digit characters
        Char.fromCode (48 + (n - 52))

    else
        -- special cases
        case n of
            62 ->
                '+'

            63 ->
                '/'

            _ ->
                '\\u{0000}'



-- OPTIMIZED VERSION


u32BE : Decode.Decoder Int
u32BE =
    Decode.unsignedInt32 Bytes.BE


u16BE : Decode.Decoder Int
u16BE =
    Decode.unsignedInt16 Bytes.BE


{-| A specialized version reading 18 bytes at once
To get a better understanding of what this code does, read the `remainder >= 3` case above.

This tries to take the biggest step possible within a `Decode.loop` iteration.
The idea is similar to loop-unrolling in languages like c: avoiding jumps gives better performance

But `Decode.loop` also requires that the accumulator is wrapped in a `Step a b`, i.e. it allocates a `Decode.Loop _`
for every iteration. Allocation is expensive in tight loops like this one. So there is a double reason to limit the number
of iterations: avoiding jumps and avoiding allocation.

Given that `Decode.map5` is the highest one defined by `elm/bytes` and we need a multiple of 3 bytes,
`4 * 4 + 2 = 18` is the best we can do.

-}
decode18Bytes : Decode.Decoder String
decode18Bytes =
    Decode.map5 decode18Help
        u32BE
        u32BE
        u32BE
        u32BE
        u16BE


{-| Get 18 bytes (4 times 32-bit, one 16-bit) and split them into 3-byte chunks.

Then convert the 3-byte chunks to characters and produce a string.

-}
decode18Help : Int -> Int -> Int -> Int -> Int -> String
decode18Help a b c d e =
    let
        combined1 =
            Bitwise.shiftRightZfBy 8 a

        combined2 =
            Bitwise.or
                (Bitwise.and 0xFF a |> Bitwise.shiftLeftBy 16)
                (Bitwise.shiftRightZfBy 16 b)

        combined3 =
            Bitwise.or
                (Bitwise.and 0xFFFF b |> Bitwise.shiftLeftBy 8)
                (Bitwise.shiftRightZfBy 24 c)

        combined4 =
            Bitwise.and 0x00FFFFFF c

        combined5 =
            Bitwise.shiftRightZfBy 8 d

        combined6 =
            Bitwise.or
                (Bitwise.and 0xFF d |> Bitwise.shiftLeftBy 16)
                e
    in
    -- the order is counter-intuitive because `String.cons` is used in bitsToCharSpecialized.
    ""
        |> bitsToCharSpecialized combined6 combined5 combined4
        |> bitsToCharSpecialized combined3 combined2 combined1


{-| A specialized version of bitsToChar that handles 3 24-bit integers at once.

This was done to limit the number of function calls. When doing bitwise manipulations (which are very efficient), the
overhead of function calls -- something we normally don't really think about -- starts to matter.

-}
bitsToCharSpecialized : Int -> Int -> Int -> String -> String
bitsToCharSpecialized bits1 bits2 bits3 accum =
    let
        -- BITS 1
        p =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits1)

        q =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits1) lowest6BitsMask)

        r =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits1) lowest6BitsMask)

        s =
            unsafeToChar (Bitwise.and bits1 lowest6BitsMask)

        -- BITS 2
        a =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits2)

        b =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits2) lowest6BitsMask)

        c =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits2) lowest6BitsMask)

        d =
            unsafeToChar (Bitwise.and bits2 lowest6BitsMask)

        -- BITS 3
        x =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits3)

        y =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits3) lowest6BitsMask)

        z =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits3) lowest6BitsMask)

        w =
            unsafeToChar (Bitwise.and bits3 lowest6BitsMask)
    in
    -- Performance: This is the fastest way to create a string from characters.
    -- see also https://github.com/danfishgold/base64-bytes/pull/3#discussion_r342321940
    -- cons adds on the left, so characters are added in reverse order.
    accum
        |> String.cons s
        |> String.cons r
        |> String.cons q
        |> String.cons p
        |> String.cons d
        |> String.cons c
        |> String.cons b
        |> String.cons a
        |> String.cons w
        |> String.cons z
        |> String.cons y
        |> String.cons x
"""
    ]
