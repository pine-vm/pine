module LanguageServiceAnalysis exposing (..)

{-| Range-free semantic analysis of Elm modules for the language service.

This module only imports the abstract syntax model and the structural path
model. It therefore cannot observe source ranges, source text, comments or
literal spellings, which is the structural guarantee that the analysis cached
per module stays free of presentation data.

Every occurrence found here is addressed by an `ElmSyntax.Path.FilePath`. The
presentation layer in `LanguageService` resolves such a path against the
retained concrete syntax of the module it belongs to, and only for the
occurrences it actually returns to the client.

-}

import ElmSyntax.Abstract.Declaration
import ElmSyntax.Abstract.Exposing
import ElmSyntax.Abstract.Expression
import ElmSyntax.Abstract.File
import ElmSyntax.Abstract.Import
import ElmSyntax.Abstract.Module
import ElmSyntax.Abstract.Pattern
import ElmSyntax.Abstract.TypeAnnotation
import ElmSyntax.Path as Path exposing (FilePath)


{-| The walkers keep typed parent locations while descending. They only
materialize a root-to-leaf `FilePath` when emitting an occurrence.
-}
type FunctionLocation
    = ModuleFunction Int
    | LetFunctionAt ExpressionContext Int


type ExpressionContext
    = BodyOf FunctionLocation
    | ApplicationFunctionOf ExpressionContext
    | ExpressionItemOf ExpressionItems Int ExpressionContext
    | OperatorLeftOf ExpressionContext
    | OperatorRightOf ExpressionContext
    | IfConditionOf ExpressionContext
    | IfThenOf ExpressionContext
    | IfElseOf ExpressionContext
    | NegatedOf ExpressionContext
    | LetBodyOf ExpressionContext
    | DestructuringBodyOf ExpressionContext Int
    | CaseSubjectOf ExpressionContext
    | BranchBodyOf ExpressionContext Int
    | LambdaBodyOf ExpressionContext
    | AccessedRecordOf ExpressionContext
    | SetterValueOf SetterKind String Int ExpressionContext


type ExpressionItems
    = ApplicationArguments
    | ListElements
    | TupleElements


type PatternContext
    = ParameterOf FunctionLocation Int
    | BranchPatternOf ExpressionContext Int
    | PatternItemOf PatternItems Int PatternContext
    | ConsHeadOf PatternContext
    | ConsTailOf PatternContext


type PatternItems
    = TuplePatterns
    | ListPatterns
    | ConstructorPatterns


signaturePathAt : FunctionLocation -> Path.SignaturePath -> FilePath
signaturePathAt location child =
    case location of
        ModuleFunction index ->
            Path.AtDeclaration index (Path.InFunction (Path.InSignature child))

        LetFunctionAt parent index ->
            expressionPathAt parent (Path.LetBinding index (Path.InLetSignature child))


implementationPathAt : FunctionLocation -> Path.ImplementationPath -> FilePath
implementationPathAt location child =
    case location of
        ModuleFunction index ->
            Path.AtDeclaration index (Path.InFunction (Path.InImplementation child))

        LetFunctionAt parent index ->
            expressionPathAt parent (Path.LetBinding index (Path.InLetImplementation child))


expressionPathAt : ExpressionContext -> Path.ExprPath -> FilePath
expressionPathAt context child =
    case context of
        BodyOf location ->
            implementationPathAt location (Path.FunctionBody child)

        ApplicationFunctionOf parent ->
            expressionPathAt parent (Path.ApplicationFunction child)

        ExpressionItemOf kind index parent ->
            case kind of
                ApplicationArguments ->
                    expressionPathAt parent (Path.ApplicationArgument index child)

                ListElements ->
                    expressionPathAt parent (Path.ListElement index child)

                TupleElements ->
                    expressionPathAt parent (Path.TupleElement index child)

        OperatorLeftOf parent ->
            expressionPathAt parent (Path.OperatorLeft child)

        OperatorRightOf parent ->
            expressionPathAt parent (Path.OperatorRight child)

        IfConditionOf parent ->
            expressionPathAt parent (Path.IfCondition child)

        IfThenOf parent ->
            expressionPathAt parent (Path.IfThen child)

        IfElseOf parent ->
            expressionPathAt parent (Path.IfElse child)

        NegatedOf parent ->
            expressionPathAt parent (Path.Negated child)

        LetBodyOf parent ->
            expressionPathAt parent (Path.LetBody child)

        DestructuringBodyOf parent index ->
            expressionPathAt parent (Path.LetBinding index (Path.DestructuringBody child))

        CaseSubjectOf parent ->
            expressionPathAt parent (Path.CaseSubject child)

        BranchBodyOf parent index ->
            expressionPathAt parent (Path.CaseBranch index (Path.BranchBody child))

        LambdaBodyOf parent ->
            expressionPathAt parent (Path.LambdaBody child)

        AccessedRecordOf parent ->
            expressionPathAt parent (Path.AccessedRecord child)

        SetterValueOf kind name occurrence parent ->
            case kind of
                RecordLiteral ->
                    expressionPathAt parent (Path.RecordSetter name occurrence (Path.SetterValue child))

                RecordUpdate ->
                    expressionPathAt parent (Path.UpdatedField name occurrence (Path.SetterValue child))


patternPathAt : PatternContext -> Path.PatternPath -> FilePath
patternPathAt context child =
    case context of
        ParameterOf location index ->
            implementationPathAt location (Path.Parameter index child)

        BranchPatternOf parent index ->
            expressionPathAt parent (Path.CaseBranch index (Path.BranchPattern child))

        PatternItemOf kind index parent ->
            case kind of
                TuplePatterns ->
                    patternPathAt parent (Path.TuplePatternElement index child)

                ListPatterns ->
                    patternPathAt parent (Path.ListPatternElement index child)

                ConstructorPatterns ->
                    patternPathAt parent (Path.PatternArgument index child)

        ConsHeadOf parent ->
            patternPathAt parent (Path.ConsHead child)

        ConsTailOf parent ->
            patternPathAt parent (Path.ConsTail child)


{-| Grow an annotation address inward without composing a new closure for
each type argument or field.
-}
type TypeContext
    = SignatureType FunctionLocation
    | AliasType Int
    | ConstructorArgumentType Int Int Int
    | InsideTypeArgument Int TypeContext
    | InsideTupleType Int TypeContext
    | InsideArrowInput TypeContext
    | InsideArrowOutput TypeContext
    | InsideRecordField String Int TypeContext
    | InsideExtensibleRecordField String Int TypeContext


typePathAt : TypeContext -> Path.TypePath -> FilePath
typePathAt context child =
    case context of
        SignatureType location ->
            signaturePathAt location (Path.SignatureAnnotation child)

        AliasType index ->
            Path.AtDeclaration index (Path.InAliasAnnotation child)

        ConstructorArgumentType declarationIndex constructorIndex argumentIndex ->
            Path.AtDeclaration declarationIndex
                (Path.InChoiceConstructor constructorIndex (Path.ConstructorArgument argumentIndex child))

        InsideTypeArgument index parent ->
            typePathAt parent (Path.TypeArgument index child)

        InsideTupleType index parent ->
            typePathAt parent (Path.TupleTypeElement index child)

        InsideArrowInput parent ->
            typePathAt parent (Path.ArrowInput child)

        InsideArrowOutput parent ->
            typePathAt parent (Path.ArrowOutput child)

        InsideRecordField name occurrence parent ->
            typePathAt parent (Path.RecordField name occurrence (Path.FieldType child))

        InsideExtensibleRecordField name occurrence parent ->
            typePathAt parent (Path.ExtensibleRecordField name occurrence (Path.FieldType child))


type DeclarationKind
    = FunctionOrValueDeclarationKind
    | TypeAliasDeclarationKind
    | ChoiceTypeDeclarationKind
    | ChoiceTypeTagDeclarationKind


{-| Describes how the presentation layer renders the documentation of a
declaration. The variants only name structural locations, never text.
-}
type DocumentationSource
    = -- Path of the type annotation to render after the name, if any
      ValueDocumentation (Maybe FilePath)
    | DeclarationCodeDocumentation
    | ChoiceTypeTagDocumentation String FilePath


type alias DeclarationOccurrence =
    { name : String
    , kind : DeclarationKind
    , scopePath : FilePath
    , isExposed : Bool
    , occurrencePath : FilePath
    , declarationSource : FilePath
    , documentationComment : Maybe FilePath
    , primaryName : FilePath
    , nameSites : List NameSite
    , documentation : DocumentationSource
    }


{-| A name used (not declared) somewhere in a module.
-}
type alias NameSite =
    { nodePath : FilePath
    , namePath : FilePath
    }


type alias ReferenceOccurrence =
    { moduleName : List String
    , name : String
    , nodePath : FilePath
    , namePath : FilePath
    , qualifierSite : Maybe FilePath
    }


qualifiedReferenceAt : FilePath -> FilePath -> Maybe FilePath -> List String -> String -> ReferenceOccurrence
qualifiedReferenceAt nodePath namePath qualifierSite moduleName name =
    { moduleName = moduleName
    , name = name
    , nodePath = nodePath
    , namePath = namePath
    , qualifierSite = qualifierSite
    }


unqualifiedReferenceAt : FilePath -> FilePath -> String -> ReferenceOccurrence
unqualifiedReferenceAt nodePath namePath name =
    { moduleName = [], name = name, nodePath = nodePath, namePath = namePath, qualifierSite = Nothing }


type alias ImportOccurrence =
    { canonicalName : List String
    , importedName : List String
    , exposingList : Maybe ElmSyntax.Abstract.Exposing.Exposing
    , moduleNamePath : FilePath
    }


type alias ModuleAnalysis =
    { moduleName : List String
    , imports : List ImportOccurrence
    , declarations : List DeclarationOccurrence
    }


analyzeFile : ElmSyntax.Abstract.File.File -> ModuleAnalysis
analyzeFile file =
    let
        exposingList : ElmSyntax.Abstract.Exposing.Exposing
        exposingList =
            exposingListOfModule file.moduleDefinition
    in
    { moduleName = ElmSyntax.Abstract.Module.moduleName file.moduleDefinition
    , imports = importOccurrences 0 file.imports
    , declarations = declarationOccurrencesInFile exposingList 0 file.declarations
    }


importOccurrences : Int -> List ElmSyntax.Abstract.Import.Import -> List ImportOccurrence
importOccurrences index imports =
    case imports of
        importValue :: rest ->
            importOccurrence index importValue :: importOccurrences (index + 1) rest

        [] ->
            []


declarationOccurrencesInFile :
    ElmSyntax.Abstract.Exposing.Exposing
    -> Int
    -> List ElmSyntax.Abstract.Declaration.Declaration
    -> List DeclarationOccurrence
declarationOccurrencesInFile exposingList index declarations =
    case declarations of
        declaration :: rest ->
            declarationOccurrencesInDeclaration exposingList index declaration
                ++ declarationOccurrencesInFile exposingList (index + 1) rest

        [] ->
            []


exposingListOfModule : ElmSyntax.Abstract.Module.Module -> ElmSyntax.Abstract.Exposing.Exposing
exposingListOfModule moduleValue =
    case moduleValue of
        ElmSyntax.Abstract.Module.NormalModule normalModule ->
            normalModule.exposingList

        ElmSyntax.Abstract.Module.PortModule portModule ->
            portModule.exposingList

        ElmSyntax.Abstract.Module.EffectModule effectModule ->
            effectModule.exposingList


importOccurrence : Int -> ElmSyntax.Abstract.Import.Import -> ImportOccurrence
importOccurrence index importValue =
    { canonicalName = importValue.moduleName
    , importedName =
        case importValue.moduleAlias of
            Nothing ->
                importValue.moduleName

            Just moduleAlias ->
                moduleAlias
    , exposingList = importValue.exposingList
    , moduleNamePath = Path.AtImport index Path.ImportedModuleName
    }



-- Declarations


declarationOccurrencesInDeclaration :
    ElmSyntax.Abstract.Exposing.Exposing
    -> Int
    -> ElmSyntax.Abstract.Declaration.Declaration
    -> List DeclarationOccurrence
declarationOccurrencesInDeclaration exposingList declarationIndex declaration =
    let
        whole =
            Path.AtDeclaration declarationIndex Path.WholeDeclaration
    in
    case declaration of
        ElmSyntax.Abstract.Declaration.FunctionDeclaration functionStruct ->
            declarationOccurrencesForFunction
                exposingList
                whole
                (Path.AtDeclaration declarationIndex (Path.InFunction Path.FunctionCode))
                (Just (Path.AtDeclaration declarationIndex (Path.InFunction Path.FunctionDocumentation)))
                (ModuleFunction declarationIndex)
                functionStruct

        ElmSyntax.Abstract.Declaration.AliasDeclaration typeAlias ->
            let
                primaryName =
                    Path.AtDeclaration declarationIndex Path.AliasName
            in
            [ { name = typeAlias.name
              , kind = TypeAliasDeclarationKind
              , scopePath = Path.WholeFile
              , isExposed = exposesTypeOrAlias typeAlias.name exposingList
              , occurrencePath = whole
              , declarationSource = Path.AtDeclaration declarationIndex Path.AliasCode
              , documentationComment = Just (Path.AtDeclaration declarationIndex Path.AliasDocumentation)
              , primaryName = primaryName
              , nameSites = [ { nodePath = whole, namePath = primaryName } ]
              , documentation = DeclarationCodeDocumentation
              }
            ]

        ElmSyntax.Abstract.Declaration.ChoiceTypeDeclaration choiceType ->
            let
                primaryName =
                    Path.AtDeclaration declarationIndex Path.ChoiceTypeName

                isExposed : Bool
                isExposed =
                    exposesTypeOrAlias choiceType.name exposingList

                tags : List DeclarationOccurrence
                tags =
                    declarationOccurrencesForChoiceTags
                        declarationIndex
                        choiceType.name
                        isExposed
                        0
                        choiceType.constructors
            in
            { name = choiceType.name
            , kind = ChoiceTypeDeclarationKind
            , scopePath = Path.WholeFile
            , isExposed = isExposed
            , occurrencePath = whole
            , declarationSource = Path.AtDeclaration declarationIndex Path.ChoiceTypeCode
            , documentationComment = Just (Path.AtDeclaration declarationIndex Path.ChoiceTypeDocumentation)
            , primaryName = primaryName
            , nameSites = [ { nodePath = whole, namePath = primaryName } ]
            , documentation = DeclarationCodeDocumentation
            }
                :: tags

        ElmSyntax.Abstract.Declaration.PortDeclaration _ ->
            []

        ElmSyntax.Abstract.Declaration.InfixDeclaration _ ->
            []


declarationOccurrencesForFunction :
    ElmSyntax.Abstract.Exposing.Exposing
    -> FilePath
    -> FilePath
    -> Maybe FilePath
    -> FunctionLocation
    -> ElmSyntax.Abstract.Expression.FunctionStruct
    -> List DeclarationOccurrence
declarationOccurrencesForFunction exposingList whole declarationSource documentationComment location functionStruct =
    let
        implementation : ElmSyntax.Abstract.Expression.FunctionImplementation
        implementation =
            functionStruct.declaration

        primaryName : FilePath
        primaryName =
            implementationPathAt location Path.ImplementationName

        implementationSite =
            { nodePath = implementationPathAt location Path.WholeImplementation, namePath = primaryName }

        annotationPath : Maybe TypeContext
        annotationPath =
            case functionStruct.signature of
                Nothing ->
                    Nothing

                Just _ ->
                    Just (SignatureType location)

        nameSites : List NameSite
        nameSites =
            case functionStruct.signature of
                Nothing ->
                    [ implementationSite ]

                Just _ ->
                    [ { nodePath = signaturePathAt location Path.WholeSignature, namePath = signaturePathAt location Path.SignatureName }
                    , implementationSite
                    ]

        arguments : List DeclarationOccurrence
        arguments =
            declarationOccurrencesForArguments
                annotationPath
                (case functionStruct.signature of
                    Nothing ->
                        Nothing

                    Just signature ->
                        Just signature.typeAnnotation
                )
                location
                0
                implementation.arguments
    in
    List.concat
        [ [ { name = implementation.name
            , kind = FunctionOrValueDeclarationKind
            , scopePath = Path.WholeFile
            , isExposed = exposesFunction implementation.name exposingList
            , occurrencePath = whole
            , declarationSource = declarationSource
            , documentationComment = documentationComment
            , primaryName = primaryName
            , nameSites = nameSites
            , documentation =
                ValueDocumentation
                    (case annotationPath of
                        Just context ->
                            Just (typePathAt context Path.WholeAnnotation)

                        Nothing ->
                            Nothing
                    )
            }
          ]
        , arguments
        , declarationOccurrencesInExpression
            (BodyOf location)
            implementation.expression
        ]


declarationOccurrencesForChoiceTags :
    Int
    -> String
    -> Bool
    -> Int
    -> List ElmSyntax.Abstract.Declaration.ValueConstructor
    -> List DeclarationOccurrence
declarationOccurrencesForChoiceTags declarationIndex choiceTypeName isExposed constructorIndex constructors =
    case constructors of
        constructor :: rest ->
            let
                whole =
                    Path.AtDeclaration declarationIndex (Path.InChoiceConstructor constructorIndex Path.WholeConstructor)

                primaryName =
                    Path.AtDeclaration declarationIndex (Path.InChoiceConstructor constructorIndex Path.ConstructorName)
            in
            { name = constructor.name
            , kind = ChoiceTypeTagDeclarationKind
            , scopePath = Path.WholeFile
            , isExposed = isExposed
            , occurrencePath = whole
            , declarationSource = whole
            , documentationComment = Nothing
            , primaryName = primaryName
            , nameSites = [ { nodePath = whole, namePath = primaryName } ]
            , documentation =
                ChoiceTypeTagDocumentation choiceTypeName (Path.AtDeclaration declarationIndex Path.ChoiceTypeCode)
            }
                :: declarationOccurrencesForChoiceTags
                    declarationIndex
                    choiceTypeName
                    isExposed
                    (constructorIndex + 1)
                    rest

        [] ->
            []


declarationOccurrencesForArguments :
    Maybe TypeContext
    -> Maybe ElmSyntax.Abstract.TypeAnnotation.TypeAnnotation
    -> FunctionLocation
    -> Int
    -> List ElmSyntax.Abstract.Pattern.Pattern
    -> List DeclarationOccurrence
declarationOccurrencesForArguments annotationPath maybeTypeAnnotation location argumentIndex arguments =
    case arguments of
        argument :: rest ->
            localizeDeclarationOccurrences (implementationPathAt location Path.WholeImplementation)
                (declarationOccurrencesInPattern
                    (annotationPathForArgument argumentIndex annotationPath maybeTypeAnnotation)
                    (ParameterOf location argumentIndex)
                    argument
                )
                ++ declarationOccurrencesForArguments
                    annotationPath
                    maybeTypeAnnotation
                    location
                    (argumentIndex + 1)
                    rest

        [] ->
            []


annotationPathForArgument :
    Int
    -> Maybe TypeContext
    -> Maybe ElmSyntax.Abstract.TypeAnnotation.TypeAnnotation
    -> Maybe FilePath
annotationPathForArgument argumentIndex maybeAnnotationPath maybeAnnotation =
    case ( maybeAnnotationPath, maybeAnnotation ) of
        ( Just annotationPath, Just annotation ) ->
            case annotation of
                ElmSyntax.Abstract.TypeAnnotation.FunctionTypeAnnotation _ returnType ->
                    if argumentIndex < 1 then
                        Just (typePathAt annotationPath (Path.ArrowInput Path.WholeAnnotation))

                    else
                        annotationPathForArgument
                            (argumentIndex - 1)
                            (Just (InsideArrowOutput annotationPath))
                            (Just returnType)

                _ ->
                    if argumentIndex < 1 then
                        Just (typePathAt annotationPath Path.WholeAnnotation)

                    else
                        Nothing

        _ ->
            Nothing


declarationOccurrencesInPattern :
    Maybe FilePath
    -> PatternContext
    -> ElmSyntax.Abstract.Pattern.Pattern
    -> List DeclarationOccurrence
declarationOccurrencesInPattern annotationPath path pattern =
    case pattern of
        ElmSyntax.Abstract.Pattern.TuplePattern items ->
            declarationOccurrencesInPatternList TuplePatterns path 0 items

        ElmSyntax.Abstract.Pattern.UnConsPattern head tail ->
            declarationOccurrencesInPattern Nothing (ConsHeadOf path) head
                ++ declarationOccurrencesInPattern Nothing (ConsTailOf path) tail

        ElmSyntax.Abstract.Pattern.ListPattern items ->
            declarationOccurrencesInPatternList ListPatterns path 0 items

        ElmSyntax.Abstract.Pattern.VarPattern name ->
            let
                whole =
                    patternPathAt path Path.WholePattern

                primaryName =
                    patternPathAt path Path.VariableName
            in
            [ { name = name
              , kind = FunctionOrValueDeclarationKind
              , scopePath = Path.WholeFile
              , isExposed = False
              , occurrencePath = whole
              , declarationSource = whole
              , documentationComment = Nothing
              , primaryName = primaryName
              , nameSites = [ { nodePath = whole, namePath = primaryName } ]
              , documentation = ValueDocumentation annotationPath
              }
            ]

        ElmSyntax.Abstract.Pattern.NamedPattern _ arguments ->
            declarationOccurrencesInPatternList ConstructorPatterns path 0 arguments

        _ ->
            []


declarationOccurrencesInPatternList :
    PatternItems
    -> PatternContext
    -> Int
    -> List ElmSyntax.Abstract.Pattern.Pattern
    -> List DeclarationOccurrence
declarationOccurrencesInPatternList kind path index items =
    case items of
        item :: rest ->
            declarationOccurrencesInPattern
                Nothing
                (PatternItemOf kind index path)
                item
                ++ declarationOccurrencesInPatternList kind path (index + 1) rest

        [] ->
            []


declarationOccurrencesInExpression :
    ExpressionContext
    -> ElmSyntax.Abstract.Expression.Expression
    -> List DeclarationOccurrence
declarationOccurrencesInExpression path expression =
    case expression of
        ElmSyntax.Abstract.Expression.Application function arguments ->
            declarationOccurrencesInExpression (ApplicationFunctionOf path) function
                ++ declarationOccurrencesInExpressionList ApplicationArguments path 0 arguments

        ElmSyntax.Abstract.Expression.OperatorApplication _ _ left right ->
            declarationOccurrencesInExpression (OperatorLeftOf path) left
                ++ declarationOccurrencesInExpression (OperatorRightOf path) right

        ElmSyntax.Abstract.Expression.IfBlock condition thenBranch elseBranch ->
            declarationOccurrencesInExpression (IfConditionOf path) condition
                ++ declarationOccurrencesInExpression (IfThenOf path) thenBranch
                ++ declarationOccurrencesInExpression (IfElseOf path) elseBranch

        ElmSyntax.Abstract.Expression.Negation inner ->
            declarationOccurrencesInExpression (NegatedOf path) inner

        ElmSyntax.Abstract.Expression.TupledExpression items ->
            declarationOccurrencesInExpressionList TupleElements path 0 items

        ElmSyntax.Abstract.Expression.ListExpr items ->
            declarationOccurrencesInExpressionList ListElements path 0 items

        ElmSyntax.Abstract.Expression.LetExpression declarations letBody ->
            {- All declarations found below a let block are visible in that
               block. Nested let blocks widen visibility to the outermost
               enclosing block, matching the behavior before the migration to
               structural scopes.
            -}
            localizeDeclarationOccurrences (expressionPathAt path Path.WholeExpression)
                (declarationOccurrencesInLetDeclarations path 0 declarations
                    ++ declarationOccurrencesInExpression
                        (LetBodyOf path)
                        letBody
                )

        ElmSyntax.Abstract.Expression.CaseExpression subject cases ->
            declarationOccurrencesInExpression
                (CaseSubjectOf path)
                subject
                ++ declarationOccurrencesInCaseBranches path 0 cases

        ElmSyntax.Abstract.Expression.LambdaExpression _ lambdaBody ->
            declarationOccurrencesInExpression
                (LambdaBodyOf path)
                lambdaBody

        ElmSyntax.Abstract.Expression.RecordExpr setters ->
            declarationOccurrencesInRecordSetters RecordLiteral path [] setters

        ElmSyntax.Abstract.Expression.RecordUpdateExpression _ setters ->
            declarationOccurrencesInRecordSetters RecordUpdate path [] setters

        ElmSyntax.Abstract.Expression.RecordAccess record _ ->
            declarationOccurrencesInExpression (AccessedRecordOf path) record

        _ ->
            []


localizeDeclarationOccurrences : FilePath -> List DeclarationOccurrence -> List DeclarationOccurrence
localizeDeclarationOccurrences path occurrences =
    case occurrences of
        occurrence :: rest ->
            { occurrence | scopePath = path }
                :: localizeDeclarationOccurrences path rest

        [] ->
            []


declarationOccurrencesInLetDeclarations :
    ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.LetDeclaration
    -> List DeclarationOccurrence
declarationOccurrencesInLetDeclarations path index declarations =
    case declarations of
        declaration :: rest ->
            declarationOccurrencesInLetDeclaration
                path
                index
                declaration
                ++ declarationOccurrencesInLetDeclarations path (index + 1) rest

        [] ->
            []


declarationOccurrencesInCaseBranches :
    ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.Case
    -> List DeclarationOccurrence
declarationOccurrencesInCaseBranches path index cases =
    case cases of
        caseBranch :: rest ->
            declarationOccurrencesInExpression
                (BranchBodyOf path index)
                caseBranch.expression
                ++ declarationOccurrencesInCaseBranches path (index + 1) rest

        [] ->
            []


declarationOccurrencesInExpressionList :
    ExpressionItems
    -> ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.Expression
    -> List DeclarationOccurrence
declarationOccurrencesInExpressionList kind path index items =
    case items of
        item :: rest ->
            declarationOccurrencesInExpression
                (ExpressionItemOf kind index path)
                item
                ++ declarationOccurrencesInExpressionList kind path (index + 1) rest

        [] ->
            []


declarationOccurrencesInRecordSetters :
    SetterKind
    -> ExpressionContext
    -> List String
    -> List ElmSyntax.Abstract.Expression.RecordSetter
    -> List DeclarationOccurrence
declarationOccurrencesInRecordSetters kind path seen setters =
    case setters of
        setter :: rest ->
            let
                name =
                    setter.fieldName
            in
            declarationOccurrencesInExpression
                (SetterValueOf kind name (countMatchingNames name seen) path)
                setter.value
                ++ declarationOccurrencesInRecordSetters kind path (name :: seen) rest

        [] ->
            []


declarationOccurrencesInLetDeclaration :
    ExpressionContext
    -> Int
    -> ElmSyntax.Abstract.Expression.LetDeclaration
    -> List DeclarationOccurrence
declarationOccurrencesInLetDeclaration path index letDeclaration =
    case letDeclaration of
        ElmSyntax.Abstract.Expression.LetFunction functionStruct ->
            let
                whole =
                    expressionPathAt path (Path.LetBinding index Path.WholeLetBinding)
            in
            declarationOccurrencesForFunction
                (ElmSyntax.Abstract.Exposing.Explicit [])
                whole
                whole
                Nothing
                (LetFunctionAt path index)
                functionStruct

        ElmSyntax.Abstract.Expression.LetDestructuring _ destructured ->
            declarationOccurrencesInExpression
                (DestructuringBodyOf path index)
                destructured



-- References


listReferencesInFile : ElmSyntax.Abstract.File.File -> List ReferenceOccurrence
listReferencesInFile file =
    referencesInModuleExposing (exposingListOfModule file.moduleDefinition)
        ++ referencesInDeclarations 0 file.declarations


referencesInDeclarations :
    Int
    -> List ElmSyntax.Abstract.Declaration.Declaration
    -> List ReferenceOccurrence
referencesInDeclarations index declarations =
    case declarations of
        declaration :: rest ->
            referencesInDeclaration index declaration
                ++ referencesInDeclarations (index + 1) rest

        [] ->
            []


referencesInModuleExposing : ElmSyntax.Abstract.Exposing.Exposing -> List ReferenceOccurrence
referencesInModuleExposing exposingList =
    case exposingList of
        ElmSyntax.Abstract.Exposing.All ->
            []

        ElmSyntax.Abstract.Exposing.Explicit entries ->
            referencesInModuleExposingEntries 0 entries


referencesInModuleExposingEntries :
    Int
    -> List ElmSyntax.Abstract.Exposing.TopLevelExpose
    -> List ReferenceOccurrence
referencesInModuleExposingEntries index entries =
    case entries of
        entry :: rest ->
            case entry of
                ElmSyntax.Abstract.Exposing.InfixExpose _ ->
                    referencesInModuleExposingEntries (index + 1) rest

                _ ->
                    unqualifiedReferenceAt
                        (Path.AtModule (Path.ModuleExposingEntry index Path.WholeExposingEntry))
                        (Path.AtModule (Path.ModuleExposingEntry index Path.ExposedName))
                        (nameOfTopLevelExpose entry)
                        :: referencesInModuleExposingEntries (index + 1) rest

        [] ->
            []


referencesInDeclaration :
    Int
    -> ElmSyntax.Abstract.Declaration.Declaration
    -> List ReferenceOccurrence
referencesInDeclaration declarationIndex declaration =
    case declaration of
        ElmSyntax.Abstract.Declaration.FunctionDeclaration functionStruct ->
            referencesInFunction (ModuleFunction declarationIndex) functionStruct

        ElmSyntax.Abstract.Declaration.AliasDeclaration typeAlias ->
            referencesInTypeAnnotation
                (AliasType declarationIndex)
                typeAlias.typeAnnotation

        ElmSyntax.Abstract.Declaration.ChoiceTypeDeclaration choiceType ->
            referencesInChoiceTypeConstructors declarationIndex 0 choiceType.constructors

        ElmSyntax.Abstract.Declaration.PortDeclaration _ ->
            []

        ElmSyntax.Abstract.Declaration.InfixDeclaration _ ->
            []


referencesInFunction :
    FunctionLocation
    -> ElmSyntax.Abstract.Expression.FunctionStruct
    -> List ReferenceOccurrence
referencesInFunction location functionStruct =
    let
        signatureReferences : List ReferenceOccurrence
        signatureReferences =
            case functionStruct.signature of
                Nothing ->
                    []

                Just signature ->
                    referencesInTypeAnnotation
                        (SignatureType location)
                        signature.typeAnnotation

        argumentReferences : List ReferenceOccurrence
        argumentReferences =
            referencesInFunctionArguments
                location
                0
                functionStruct.declaration.arguments
    in
    List.concat
        [ signatureReferences
        , argumentReferences
        , referencesInExpression
            (BodyOf location)
            functionStruct.declaration.expression
        ]


referencesInChoiceTypeConstructors :
    Int
    -> Int
    -> List ElmSyntax.Abstract.Declaration.ValueConstructor
    -> List ReferenceOccurrence
referencesInChoiceTypeConstructors declarationIndex constructorIndex constructors =
    case constructors of
        constructor :: rest ->
            referencesInChoiceTypeArguments
                declarationIndex
                constructorIndex
                0
                constructor.arguments
                ++ referencesInChoiceTypeConstructors
                    declarationIndex
                    (constructorIndex + 1)
                    rest

        [] ->
            []


referencesInChoiceTypeArguments :
    Int
    -> Int
    -> Int
    -> List ElmSyntax.Abstract.TypeAnnotation.TypeAnnotation
    -> List ReferenceOccurrence
referencesInChoiceTypeArguments declarationIndex constructorIndex argumentIndex arguments =
    case arguments of
        argument :: rest ->
            referencesInTypeAnnotation
                (ConstructorArgumentType declarationIndex constructorIndex argumentIndex)
                argument
                ++ referencesInChoiceTypeArguments
                    declarationIndex
                    constructorIndex
                    (argumentIndex + 1)
                    rest

        [] ->
            []


referencesInFunctionArguments :
    FunctionLocation
    -> Int
    -> List ElmSyntax.Abstract.Pattern.Pattern
    -> List ReferenceOccurrence
referencesInFunctionArguments location argumentIndex arguments =
    case arguments of
        argument :: rest ->
            referencesInPattern
                (ParameterOf location argumentIndex)
                argument
                ++ referencesInFunctionArguments location (argumentIndex + 1) rest

        [] ->
            []


referencesInTypeAnnotation :
    TypeContext
    -> ElmSyntax.Abstract.TypeAnnotation.TypeAnnotation
    -> List ReferenceOccurrence
referencesInTypeAnnotation context typeAnnotation =
    case typeAnnotation of
        ElmSyntax.Abstract.TypeAnnotation.GenericType _ ->
            []

        ElmSyntax.Abstract.TypeAnnotation.Typed moduleName name arguments ->
            qualifiedReferenceAt
                (typePathAt context Path.WholeAnnotation)
                (typePathAt context (Path.TypeReferencePart Path.ReferenceName))
                (case moduleName of
                    [] ->
                        Nothing

                    _ :: _ ->
                        Just (typePathAt context (Path.TypeReferencePart Path.ReferenceQualifier))
                )
                moduleName
                name
                :: referencesInTypeAnnotationList TypeArguments context 0 arguments

        ElmSyntax.Abstract.TypeAnnotation.Unit ->
            []

        ElmSyntax.Abstract.TypeAnnotation.Tupled items ->
            referencesInTypeAnnotationList TupleTypes context 0 items

        ElmSyntax.Abstract.TypeAnnotation.Record fields ->
            referencesInRecordFields False context [] fields

        ElmSyntax.Abstract.TypeAnnotation.GenericRecord _ fields ->
            referencesInRecordFields True context [] fields

        ElmSyntax.Abstract.TypeAnnotation.FunctionTypeAnnotation input return ->
            referencesInTypeAnnotation (InsideArrowInput context) input
                ++ referencesInTypeAnnotation (InsideArrowOutput context) return


type TypeList
    = TypeArguments
    | TupleTypes


referencesInTypeAnnotationList :
    TypeList
    -> TypeContext
    -> Int
    -> List ElmSyntax.Abstract.TypeAnnotation.TypeAnnotation
    -> List ReferenceOccurrence
referencesInTypeAnnotationList kind context index items =
    case items of
        item :: rest ->
            referencesInTypeAnnotation
                (case kind of
                    TypeArguments ->
                        InsideTypeArgument index context

                    TupleTypes ->
                        InsideTupleType index context
                )
                item
                ++ referencesInTypeAnnotationList kind context (index + 1) rest

        [] ->
            []


referencesInRecordFields :
    Bool
    -> TypeContext
    -> List String
    -> List ElmSyntax.Abstract.TypeAnnotation.RecordField
    -> List ReferenceOccurrence
referencesInRecordFields extensible context seen fields =
    case fields of
        field :: rest ->
            let
                name =
                    field.fieldName

                occurrence =
                    countMatchingNames name seen
            in
            referencesInTypeAnnotation
                (if extensible then
                    InsideExtensibleRecordField name occurrence context

                 else
                    InsideRecordField name occurrence context
                )
                field.fieldType
                ++ referencesInRecordFields extensible context (name :: seen) rest

        [] ->
            []


referencesInPattern :
    PatternContext
    -> ElmSyntax.Abstract.Pattern.Pattern
    -> List ReferenceOccurrence
referencesInPattern path pattern =
    case pattern of
        ElmSyntax.Abstract.Pattern.TuplePattern items ->
            referencesInPatternList TuplePatterns path 0 items

        ElmSyntax.Abstract.Pattern.UnConsPattern head tail ->
            referencesInPattern (ConsHeadOf path) head
                ++ referencesInPattern (ConsTailOf path) tail

        ElmSyntax.Abstract.Pattern.ListPattern items ->
            referencesInPatternList ListPatterns path 0 items

        ElmSyntax.Abstract.Pattern.NamedPattern qualifiedNameRef arguments ->
            qualifiedReferenceAt
                (patternPathAt path Path.WholePattern)
                (patternPathAt path (Path.ConstructorPatternPart Path.ReferenceName))
                (case qualifiedNameRef.moduleName of
                    [] ->
                        Nothing

                    _ :: _ ->
                        Just (patternPathAt path (Path.ConstructorPatternPart Path.ReferenceQualifier))
                )
                qualifiedNameRef.moduleName
                qualifiedNameRef.name
                :: referencesInPatternList ConstructorPatterns path 0 arguments

        _ ->
            []


referencesInPatternList :
    PatternItems
    -> PatternContext
    -> Int
    -> List ElmSyntax.Abstract.Pattern.Pattern
    -> List ReferenceOccurrence
referencesInPatternList kind path index items =
    case items of
        item :: rest ->
            referencesInPattern
                (PatternItemOf kind index path)
                item
                ++ referencesInPatternList kind path (index + 1) rest

        [] ->
            []


referencesInExpression :
    ExpressionContext
    -> ElmSyntax.Abstract.Expression.Expression
    -> List ReferenceOccurrence
referencesInExpression path expression =
    case expression of
        ElmSyntax.Abstract.Expression.Identifier moduleName name ->
            [ qualifiedReferenceAt
                (expressionPathAt path Path.WholeExpression)
                (expressionPathAt path (Path.IdentifierPart Path.ReferenceName))
                (case moduleName of
                    [] ->
                        Nothing

                    _ :: _ ->
                        Just (expressionPathAt path (Path.IdentifierPart Path.ReferenceQualifier))
                )
                moduleName
                name
            ]

        ElmSyntax.Abstract.Expression.Application function arguments ->
            referencesInExpression (ApplicationFunctionOf path) function
                ++ referencesInExpressionList ApplicationArguments path 0 arguments

        ElmSyntax.Abstract.Expression.OperatorApplication _ _ left right ->
            referencesInExpression (OperatorLeftOf path) left
                ++ referencesInExpression (OperatorRightOf path) right

        ElmSyntax.Abstract.Expression.IfBlock condition thenBranch elseBranch ->
            referencesInExpression (IfConditionOf path) condition
                ++ referencesInExpression (IfThenOf path) thenBranch
                ++ referencesInExpression (IfElseOf path) elseBranch

        ElmSyntax.Abstract.Expression.Negation inner ->
            referencesInExpression (NegatedOf path) inner

        ElmSyntax.Abstract.Expression.TupledExpression items ->
            referencesInExpressionList TupleElements path 0 items

        ElmSyntax.Abstract.Expression.ListExpr items ->
            referencesInExpressionList ListElements path 0 items

        ElmSyntax.Abstract.Expression.LetExpression declarations letBody ->
            referencesInLetDeclarations path 0 declarations
                ++ referencesInExpression
                    (LetBodyOf path)
                    letBody

        ElmSyntax.Abstract.Expression.CaseExpression subject cases ->
            referencesInExpression
                (CaseSubjectOf path)
                subject
                ++ referencesInCaseBranches path 0 cases

        ElmSyntax.Abstract.Expression.LambdaExpression _ lambdaBody ->
            referencesInExpression
                (LambdaBodyOf path)
                lambdaBody

        ElmSyntax.Abstract.Expression.RecordExpr setters ->
            referencesInRecordSetters RecordLiteral path [] setters

        ElmSyntax.Abstract.Expression.RecordUpdateExpression recordName setters ->
            unqualifiedReferenceAt
                (expressionPathAt path Path.WholeExpression)
                (expressionPathAt path Path.UpdateBaseName)
                recordName
                :: referencesInRecordSetters RecordUpdate path [] setters

        ElmSyntax.Abstract.Expression.RecordAccess record _ ->
            referencesInExpression (AccessedRecordOf path) record

        _ ->
            []


referencesInLetDeclarations :
    ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.LetDeclaration
    -> List ReferenceOccurrence
referencesInLetDeclarations path index declarations =
    case declarations of
        declaration :: rest ->
            referencesInLetDeclaration
                path
                index
                declaration
                ++ referencesInLetDeclarations path (index + 1) rest

        [] ->
            []


referencesInCaseBranches :
    ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.Case
    -> List ReferenceOccurrence
referencesInCaseBranches path index cases =
    case cases of
        caseBranch :: rest ->
            referencesInPattern
                (BranchPatternOf path index)
                caseBranch.pattern
                ++ referencesInExpression
                    (BranchBodyOf path index)
                    caseBranch.expression
                ++ referencesInCaseBranches path (index + 1) rest

        [] ->
            []


referencesInExpressionList :
    ExpressionItems
    -> ExpressionContext
    -> Int
    -> List ElmSyntax.Abstract.Expression.Expression
    -> List ReferenceOccurrence
referencesInExpressionList kind path index items =
    case items of
        item :: rest ->
            referencesInExpression
                (ExpressionItemOf kind index path)
                item
                ++ referencesInExpressionList kind path (index + 1) rest

        [] ->
            []


referencesInRecordSetters :
    SetterKind
    -> ExpressionContext
    -> List String
    -> List ElmSyntax.Abstract.Expression.RecordSetter
    -> List ReferenceOccurrence
referencesInRecordSetters kind path seen setters =
    case setters of
        setter :: rest ->
            let
                name =
                    setter.fieldName
            in
            referencesInExpression
                (SetterValueOf kind name (countMatchingNames name seen) path)
                setter.value
                ++ referencesInRecordSetters kind path (name :: seen) rest

        [] ->
            []


referencesInLetDeclaration :
    ExpressionContext
    -> Int
    -> ElmSyntax.Abstract.Expression.LetDeclaration
    -> List ReferenceOccurrence
referencesInLetDeclaration path index letDeclaration =
    case letDeclaration of
        ElmSyntax.Abstract.Expression.LetFunction functionStruct ->
            referencesInFunction (LetFunctionAt path index) functionStruct

        ElmSyntax.Abstract.Expression.LetDestructuring _ destructured ->
            referencesInExpression
                (DestructuringBodyOf path index)
                destructured



-- Record field addressing


type SetterKind
    = RecordLiteral
    | RecordUpdate


{-| Record fields use the name and its occurrence across reordered setters.
-}
countMatchingNames : String -> List String -> Int
countMatchingNames name names =
    case names of
        earlier :: rest ->
            (if earlier == name then
                1

             else
                0
            )
                + countMatchingNames name rest

        [] ->
            0



-- Exposing helpers


exposesFunction : String -> ElmSyntax.Abstract.Exposing.Exposing -> Bool
exposesFunction name exposingList =
    case exposingList of
        ElmSyntax.Abstract.Exposing.All ->
            True

        ElmSyntax.Abstract.Exposing.Explicit entries ->
            exposesFunctionInEntries name entries


exposesFunctionInEntries : String -> List ElmSyntax.Abstract.Exposing.TopLevelExpose -> Bool
exposesFunctionInEntries name entries =
    case entries of
        entry :: rest ->
            case entry of
                ElmSyntax.Abstract.Exposing.FunctionExpose exposedName ->
                    exposedName == name || exposesFunctionInEntries name rest

                _ ->
                    exposesFunctionInEntries name rest

        [] ->
            False


exposesTypeOrAlias : String -> ElmSyntax.Abstract.Exposing.Exposing -> Bool
exposesTypeOrAlias name exposingList =
    case exposingList of
        ElmSyntax.Abstract.Exposing.All ->
            True

        ElmSyntax.Abstract.Exposing.Explicit entries ->
            exposesTypeOrAliasInEntries name entries


exposesTypeOrAliasInEntries : String -> List ElmSyntax.Abstract.Exposing.TopLevelExpose -> Bool
exposesTypeOrAliasInEntries name entries =
    case entries of
        entry :: rest ->
            (case entry of
                ElmSyntax.Abstract.Exposing.TypeOrAliasExpose exposedName ->
                    exposedName == name

                ElmSyntax.Abstract.Exposing.TypeExpose exposedType ->
                    exposedType.name == name

                ElmSyntax.Abstract.Exposing.InfixExpose _ ->
                    False

                ElmSyntax.Abstract.Exposing.FunctionExpose exposedName ->
                    exposedName == name
            )
                || exposesTypeOrAliasInEntries name rest

        [] ->
            False


nameOfTopLevelExpose : ElmSyntax.Abstract.Exposing.TopLevelExpose -> String
nameOfTopLevelExpose expose =
    case expose of
        ElmSyntax.Abstract.Exposing.InfixExpose name ->
            name

        ElmSyntax.Abstract.Exposing.FunctionExpose name ->
            name

        ElmSyntax.Abstract.Exposing.TypeOrAliasExpose name ->
            name

        ElmSyntax.Abstract.Exposing.TypeExpose exposedType ->
            exposedType.name
