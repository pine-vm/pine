module SourceLookupTests exposing (suite)

import ElmSyntax.Concrete.Parser.FromString
import ElmSyntax.Concrete.Range exposing (Location, Range)
import ElmSyntax.Concrete.SourceLookup as SourceLookup
import ElmSyntax.Path as Path exposing (BranchPath(..), ConstructorPath(..), DeclarationPath(..), ExposingPath(..), ExprPath(..), FieldPath(..), FilePath(..), FunctionPath(..), ImplementationPath(..), ImportPath(..), LetBindingPath(..), ModulePath(..), PatternPath(..), ReferencePart(..), SetterPath(..), SignaturePath(..), TypePath(..))
import Expect
import Test exposing (Test)


suite : Test
suite =
    Test.describe "structural paths and concrete source lookup"
        [ declarationSuite
        , expressionSuite
        , parenthesesSuite
        , recordSuite
        , patternSuite
        , typeAnnotationSuite
        , moduleAndImportSuite
        , nodeProjectionSuite
        , documentationSuite
        , invalidPathSuite
        , lineEndingSuite
        , cursorSuite
        ]


sampleModule : String
sampleModule =
    """module Sample exposing (alfa, Beta(..), Gamma)

import Dict exposing (Dict)
import Set as SetAlias exposing (..)


type Beta
    = BetaOne Int
    | BetaTwo String Int


type alias Gamma =
    { first : Int
    , second : String
    }


alfa : Int -> Int
alfa delta =
    delta + 1
"""


expressionModule : String
expressionModule =
    """module Expr exposing (..)


run : Int -> Int
run arg =
    let
        helper first second =
            first + second

        other =
            [ 11, 22, 33 ]
    in
    case helper arg 3 of
        0 ->
            negate arg

        _ ->
            if arg > 0 then
                Dict.size other

            else
                (\\lambdaArg -> lambdaArg) arg
"""


moduleWithBody : String -> String
moduleWithBody expression =
    "module M exposing (..)\n\n\nv =\n    " ++ expression ++ "\n"


implementation : Int -> ImplementationPath -> FilePath
implementation index =
    AtDeclaration index << InFunction << InImplementation


body : Int -> ExprPath -> FilePath
body index =
    implementation index << FunctionBody


signature : Int -> SignaturePath -> FilePath
signature index =
    AtDeclaration index << InFunction << InSignature


annotation : Int -> TypePath -> FilePath
annotation index =
    signature index << SignatureAnnotation


declarationSuite : Test
declarationSuite =
    Test.describe "declarations"
        [ slices "choice type and constructor ranges"
            sampleModule
            [ ( AtDeclaration 0 WholeDeclaration, "type Beta\n    = BetaOne Int\n    | BetaTwo String Int" )
            , ( AtDeclaration 0 ChoiceTypeName, "Beta" )
            , ( AtDeclaration 0 (InChoiceConstructor 0 WholeConstructor), "BetaOne Int" )
            , ( AtDeclaration 0 (InChoiceConstructor 1 ConstructorName), "BetaTwo" )
            , ( AtDeclaration 0 (InChoiceConstructor 1 (ConstructorArgument 1 WholeAnnotation)), "Int" )
            ]
        , slices "alias name and annotation"
            sampleModule
            [ ( AtDeclaration 1 AliasName, "Gamma" )
            , ( AtDeclaration 1 (InAliasAnnotation WholeAnnotation), "{ first : Int\n    , second : String\n    }" )
            ]
        , slices "function signature, implementation, parameter and body"
            sampleModule
            [ ( signature 2 SignatureName, "alfa" )
            , ( annotation 2 WholeAnnotation, "Int -> Int" )
            , ( implementation 2 ImplementationName, "alfa" )
            , ( implementation 2 (Parameter 0 WholePattern), "delta" )
            , ( body 2 WholeExpression, "delta + 1" )
            ]
        , slices "port declaration signature"
            "port module Ports exposing (..)\n\n\nport sendOut : String -> Cmd msg\n"
            [ ( AtDeclaration 0 (InPortSignature SignatureName), "sendOut" )
            , ( AtDeclaration 0 (InPortSignature (SignatureAnnotation WholeAnnotation)), "String -> Cmd msg" )
            ]
        , slices "infix declaration name"
            "module Ops exposing (..)\n\n\ninfix right 5 (::) = cons\n"
            [ ( AtDeclaration 0 InfixOperator, "(::)" ) ]
        ]


expressionSuite : Test
expressionSuite =
    let
        letFunction index =
            body 0 << LetBinding index << InLetImplementation

        caseRoute =
            body 0 << LetBody

        subject =
            caseRoute << CaseSubject

        firstBranch =
            caseRoute << CaseBranch 0

        conditional =
            caseRoute << CaseBranch 1 << BranchBody

        reference =
            conditional << IfThen << ApplicationFunction

        lambda =
            conditional << IfElse << ApplicationFunction

        destructuring =
            body 0 << LetBinding 0
    in
    Test.describe "expressions"
        [ slices "let function name, parameter and list in another binding"
            expressionModule
            [ ( letFunction 0 ImplementationName, "helper" )
            , ( letFunction 0 (Parameter 1 WholePattern), "second" )
            , ( letFunction 1 (FunctionBody (ListElement 2 WholeExpression)), "33" )
            ]
        , slices "case subject, application and branch"
            expressionModule
            [ ( subject WholeExpression, "helper arg 3" )
            , ( subject (ApplicationFunction WholeExpression), "helper" )
            , ( subject (ApplicationArgument 1 WholeExpression), "3" )
            , ( firstBranch (BranchPattern WholePattern), "0" )
            , ( firstBranch (BranchBody WholeExpression), "negate arg" )
            ]
        , slices "conditional and lambda"
            expressionModule
            [ ( conditional (IfCondition WholeExpression), "arg > 0" )
            , ( conditional (IfThen WholeExpression), "Dict.size other" )
            , ( conditional (IfElse WholeExpression), "(\\lambdaArg -> lambdaArg) arg" )
            , ( lambda (LambdaParameter 0 WholePattern), "lambdaArg" )
            , ( lambda (LambdaBody WholeExpression), "lambdaArg" )
            ]
        , slices "qualified reference name and qualifier"
            expressionModule
            [ ( reference WholeExpression, "Dict.size" )
            , ( reference (IdentifierPart ReferenceName), "size" )
            , ( reference (IdentifierPart ReferenceQualifier), "Dict" )
            ]
        , Test.test "unqualified reference has no qualifier" <|
            \_ ->
                Expect.equal Nothing (sliceAt expressionModule (subject (ApplicationFunction (IdentifierPart ReferenceQualifier))))
        , slices "negated operand"
            (moduleWithBody "-someValue")
            [ ( body 0 (Negated WholeExpression), "someValue" ) ]
        , slices "operator operands"
            (moduleWithBody "left ++ right")
            [ ( body 0 (OperatorLeft WholeExpression), "left" )
            , ( body 0 (OperatorRight WholeExpression), "right" )
            ]
        , slices "record access target"
            (moduleWithBody "someRecord.field")
            [ ( body 0 (AccessedRecord WholeExpression), "someRecord" ) ]
        , slices "tuple item"
            (moduleWithBody "( first, second, third )")
            [ ( body 0 (TupleElement 1 WholeExpression), "second" ) ]
        , slices "let destructuring pattern and value"
            (moduleWithBody "let\n        ( left, right ) =\n            pair\n    in\n    left")
            [ ( destructuring (DestructuringPattern WholePattern), "( left, right )" )
            , ( destructuring (DestructuringPattern (TuplePatternElement 0 WholePattern)), "left" )
            , ( destructuring (DestructuringBody WholeExpression), "pair" )
            ]
        ]


parenthesesSuite : Test
parenthesesSuite =
    Test.describe "concrete-only parentheses are transparent"
        [ slices "redundant parentheses are excluded"
            (moduleWithBody "(((inner)))")
            [ ( body 0 WholeExpression, "inner" ) ]
        , slices "parenthesized argument resolves to the inner application"
            (moduleWithBody "outer ((inner arg))")
            [ ( body 0 (ApplicationArgument 0 WholeExpression), "inner arg" ) ]
        , slices "parenthesized pattern is skipped"
            "module M exposing (..)\n\n\nv arg =\n    case arg of\n        ((Just inner)) ->\n            inner\n\n        _ ->\n            arg\n"
            [ ( body 0 (CaseBranch 0 (BranchPattern WholePattern)), "Just inner" ) ]
        ]


recordSuite : Test
recordSuite =
    let
        setter name occurrence =
            body 0 << RecordSetter name occurrence

        recordField =
            AtDeclaration 1 << InAliasAnnotation << RecordField "second" 0

        duplicateSource =
            moduleWithBody "{ same = 1, same = 2 }"
    in
    Test.describe "record fields keyed by name and occurrence"
        [ slices "fields are addressed by name regardless of source order"
            (moduleWithBody "{ zulu = 1, alfa = 2 }")
            [ ( setter "alfa" 0 WholeSetter, "alfa = 2" )
            , ( setter "alfa" 0 (SetterValue WholeExpression), "2" )
            , ( setter "zulu" 0 WholeSetter, "zulu = 1" )
            ]
        , slices "duplicate field names are disambiguated by occurrence"
            duplicateSource
            [ ( setter "same" 0 (SetterValue WholeExpression), "1" )
            , ( setter "same" 1 (SetterValue WholeExpression), "2" )
            ]
        , Test.test "missing occurrence has no source range" <|
            \_ ->
                Expect.equal Nothing (sliceAt duplicateSource (setter "same" 2 (SetterValue WholeExpression)))
        , slices "record update base name and setter value"
            (moduleWithBody "{ base | zulu = 1 }")
            [ ( body 0 UpdateBaseName, "base" )
            , ( body 0 (UpdatedField "zulu" 0 (SetterValue WholeExpression)), "1" )
            ]
        , slices "record type field name and type"
            sampleModule
            [ ( recordField FieldName, "second" )
            , ( recordField (FieldType WholeAnnotation), "String" )
            ]
        ]


patternSuite : Test
patternSuite =
    let
        branchPattern =
            body 0 << CaseBranch 0 << BranchPattern

        parameter =
            implementation 0 << Parameter 0
    in
    Test.describe "patterns"
        [ slices "named pattern name, qualifier and argument"
            "module M exposing (..)\n\n\nv arg =\n    case arg of\n        Maybe.Just inner ->\n            inner\n\n        _ ->\n            arg\n"
            [ ( branchPattern WholePattern, "Maybe.Just inner" )
            , ( branchPattern (ConstructorPatternPart ReferenceName), "Just" )
            , ( branchPattern (ConstructorPatternPart ReferenceQualifier), "Maybe" )
            , ( branchPattern (PatternArgument 0 WholePattern), "inner" )
            ]
        , slices "record pattern field names"
            "module M exposing (..)\n\n\nv { alfa, bravo } =\n    alfa\n"
            [ ( parameter (RecordPatternField 1), "bravo" ) ]
        , slices "as pattern inner and alias name"
            "module M exposing (..)\n\n\nv ((alfa) as bravo) =\n    bravo\n"
            [ ( parameter PatternAliasName, "bravo" )
            , ( parameter (AliasedPattern WholePattern), "alfa" )
            ]
        , slices "uncons head and tail"
            "module M exposing (..)\n\n\nv arg =\n    case arg of\n        head :: tail ->\n            head\n\n        _ ->\n            arg\n"
            [ ( branchPattern (ConsHead WholePattern), "head" )
            , ( branchPattern (ConsTail WholePattern), "tail" )
            ]
        , slices "list pattern item"
            "module M exposing (..)\n\n\nv arg =\n    case arg of\n        [ alfa, bravo ] ->\n            alfa\n\n        _ ->\n            arg\n"
            [ ( branchPattern (ListPatternElement 1 WholePattern), "bravo" ) ]
        ]


typeAnnotationSuite : Test
typeAnnotationSuite =
    let
        from =
            annotation 0 << ArrowInput

        extensibleRecord =
            AtDeclaration 0 << InAliasAnnotation
    in
    Test.describe "type annotations"
        [ slices "function input, output, qualified name and arguments"
            "module M exposing (..)\n\n\nv : Dict.Dict String Int -> Maybe Int\nv d =\n    Nothing\n"
            [ ( from WholeAnnotation, "Dict.Dict String Int" )
            , ( annotation 0 (ArrowOutput WholeAnnotation), "Maybe Int" )
            , ( from (TypeReferencePart ReferenceName), "Dict" )
            , ( from (TypeReferencePart ReferenceQualifier), "Dict" )
            , ( from (TypeArgument 0 WholeAnnotation), "String" )
            , ( from (TypeArgument 1 WholeAnnotation), "Int" )
            ]
        , slices "tuple item"
            "module M exposing (..)\n\n\nv : ( Int, String )\nv =\n    ( 1, \"\" )\n"
            [ ( annotation 0 (TupleTypeElement 1 WholeAnnotation), "String" ) ]
        , slices "extensible record name and field type"
            "module M exposing (..)\n\n\ntype alias WithBase base =\n    { base | alfa : Int }\n"
            [ ( extensibleRecord RecordExtensionName, "base" )
            , ( extensibleRecord (ExtensibleRecordField "alfa" 0 (FieldType WholeAnnotation)), "Int" )
            ]
        ]


moduleAndImportSuite : Test
moduleAndImportSuite =
    Test.describe "module definition and imports"
        [ slices "module name and exposing entries"
            sampleModule
            [ ( AtModule ModuleName, "Sample" )
            , ( AtModule (ModuleExposingEntry 0 WholeExposingEntry), "alfa" )
            , ( AtModule (ModuleExposingEntry 1 WholeExposingEntry), "Beta(..)" )
            , ( AtModule (ModuleExposingEntry 1 ExposedName), "Beta" )
            , ( AtModule (ModuleExposingEntry 2 WholeExposingEntry), "Gamma" )
            ]
        , slices "import names, exposing entry, and alias"
            sampleModule
            [ ( AtImport 0 ImportedModuleName, "Dict" )
            , ( AtImport 0 (ImportExposingEntry 0 WholeExposingEntry), "Dict" )
            , ( AtImport 1 ImportedModuleName, "Set" )
            , ( AtImport 1 ImportAliasName, "SetAlias" )
            ]
        , slices "infix exposing name excludes parentheses and trivia"
            "module Ops exposing ((::))\n\nimport Other exposing (( {- gap -} ++ ))\n"
            [ ( AtModule (ModuleExposingEntry 0 ExposedName), "::" )
            , ( AtImport 0 (ImportExposingEntry 0 ExposedName), "++" )
            ]
        , Test.test "absent alias and wildcard exposing have no addressed child" <|
            \_ ->
                Expect.equal [ Nothing, Nothing ]
                    [ sliceAt sampleModule (AtImport 0 ImportAliasName)
                    , sliceAt sampleModule (AtImport 1 (ImportExposingEntry 0 WholeExposingEntry))
                    ]
        ]


nodeProjectionSuite : Test
nodeProjectionSuite =
    Test.test "one node address projects its whole range, name, and optional qualifier" <|
        \_ ->
            let
                source =
                    """module M exposing (run)

run : Model.Item -> Int
run (Model.Tag value) =
    Core.Numbers.count value
"""
            in
            case ElmSyntax.Concrete.Parser.FromString.parseFile source of
                Err error ->
                    Expect.fail ("Failed to parse fixture: " ++ error)

                Ok file ->
                    let
                        project path =
                            ( Maybe.map (sliceRange source) (SourceLookup.rangeAtPath path file)
                            , Maybe.map (sliceRange source) (SourceLookup.nameRangeAtNodePath path file)
                            , Maybe.map (sliceRange source) (SourceLookup.qualifierRangeAtNodePath path file)
                            )
                    in
                    Expect.equal
                        [ ( Just "Model.Item", Just "Item", Just "Model" )
                        , ( Just "Model.Tag value", Just "Tag", Just "Model" )
                        , ( Just "Core.Numbers.count", Just "count", Just "Core.Numbers" )
                        , ( Just "value", Just "value", Nothing )
                        , ( Just "count", Nothing, Nothing )
                        ]
                        (List.map project
                            [ annotation 0 (ArrowInput WholeAnnotation)
                            , implementation 0 (Parameter 0 WholePattern)
                            , body 0 (ApplicationFunction WholeExpression)
                            , body 0 (ApplicationArgument 0 WholeExpression)
                            , body 0 (ApplicationFunction (IdentifierPart ReferenceName))
                            ]
                        )


documentationSuite : Test
documentationSuite =
    Test.describe "documentation selections"
        [ slices "declaration without documentation starts at the beginning of the line"
            sampleModule
            [ ( AtDeclaration 2 (InFunction FunctionCode), "alfa : Int -> Int\nalfa delta =\n    delta + 1" ) ]
        , slices "documented declaration has separate code and documentation ranges"
            "module M exposing (..)\n\n\n{-| Doc comment.\n-}\nalfa : Int\nalfa =\n    1\n"
            [ ( AtDeclaration 0 (InFunction FunctionCode), "alfa : Int\nalfa =\n    1" )
            , ( AtDeclaration 0 (InFunction FunctionDocumentation), "{-| Doc comment.\n-}" )
            ]
        , Test.test "declaration without documentation has no documentation range" <|
            \_ ->
                Expect.equal Nothing (sliceAt sampleModule (AtDeclaration 2 (InFunction FunctionDocumentation)))
        ]


invalidPathSuite : Test
invalidPathSuite =
    Test.describe "invalid addresses"
        [ Test.test "plain declaration indices are checked against the tree" <|
            \_ ->
                [ 99, -1 ]
                    |> List.map (\index -> sliceAt sampleModule (AtDeclaration index WholeDeclaration))
                    |> Expect.equal [ Nothing, Nothing ]
        , Test.test "a constructor path cannot resolve against a function declaration" <|
            \_ ->
                Expect.equal Nothing (sliceAt sampleModule (AtDeclaration 2 (InChoiceConstructor 0 WholeConstructor)))
        , Test.test "an application role cannot resolve against an if expression" <|
            \_ ->
                Expect.equal Nothing (sliceAt (moduleWithBody "if condition then x else y") (body 0 (ApplicationFunction WholeExpression)))
        , Test.test "a missing signature, field or name has no range" <|
            \_ ->
                Expect.equal [ Nothing, Nothing, Nothing ]
                    [ sliceAt (moduleWithBody "1") (signature 0 WholeSignature)
                    , sliceAt sampleModule (AtDeclaration 1 (InAliasAnnotation (RecordField "missing" 0 WholeField)))
                    , sliceAt (moduleWithBody "42") (body 0 (IdentifierPart ReferenceName))
                    ]
        ]


lineEndingSuite : Test
lineEndingSuite =
    Test.describe "ranges with comments and shifted lines"
        [ slices "line comments before a declaration do not shift its range"
            "module M exposing (..)\n\n\n-- a leading comment\n-- another one\nalfa =\n    1\n"
            [ ( implementation 0 ImplementationName, "alfa" ) ]
        , slices "block comment inside an expression"
            (moduleWithBody "outer {- inline -} inner")
            [ ( body 0 (ApplicationArgument 0 WholeExpression), "inner" ) ]
        , slices "multiline string literal range"
            (moduleWithBody "\"\"\"line one\nline two\"\"\"")
            [ ( body 0 WholeExpression, "\"\"\"line one\nline two\"\"\"" ) ]
        , Test.test "same declaration moved by extra lines resolves to the new range" <|
            \_ ->
                let
                    target =
                        implementation 0 ImplementationName
                in
                Expect.equal
                    ( Just { start = { row = 4, column = 1 }, end = { row = 4, column = 5 } }
                    , Just { start = { row = 7, column = 1 }, end = { row = 7, column = 5 } }
                    )
                    ( rangeAt (moduleWithBody "1" |> String.replace "v =" "alfa =") target
                    , rangeAt "module M exposing (..)\n\n\n\n\n\nalfa =\n    1\n" target
                    )
        ]


cursorSuite : Test
cursorSuite =
    Test.describe "cursor to path"
        [ Test.test "cursor path matches a typed operand path and projects the same range" <|
            \_ ->
                case pathAtLocationIn sampleModule { row = 20, column = 5 } of
                    Nothing ->
                        Expect.fail "expected a path"

                    Just path ->
                        Expect.equal
                            ( body 2 (OperatorLeft WholeExpression), Just "delta" )
                            ( path, sliceAt sampleModule path )
        , Test.test "location on a declaration name selects the implementation" <|
            \_ ->
                Expect.equal (Just (implementation 2 WholeImplementation))
                    (pathAtLocationIn sampleModule { row = 19, column = 2 })
        , Test.test "location in the module exposing list selects the entry" <|
            \_ ->
                Expect.equal (Just (AtModule (ModuleExposingEntry 0 WholeExposingEntry)))
                    (pathAtLocationIn sampleModule { row = 1, column = 25 })
        , Test.test "location outside any declaration selects the file" <|
            \_ ->
                Expect.equal (Just WholeFile)
                    (pathAtLocationIn sampleModule { row = 2, column = 1 })
        , Test.test "port annotations have one cursor address through the port signature" <|
            \_ ->
                Expect.equal (Just (AtDeclaration 0 (InPortSignature (SignatureAnnotation (ArrowInput WholeAnnotation)))))
                    (pathAtLocationIn "port module Ports exposing (..)\n\n\nport sendOut : String -> Cmd msg\n"
                        { row = 4, column = 17 }
                    )
        , Test.test "cursor lookup and projection agree on the second duplicate setter" <|
            \_ ->
                let
                    source =
                        moduleWithBody "{ same = first, same = second }"

                    path =
                        body 0 (RecordSetter "same" 1 (SetterValue WholeExpression))
                in
                Expect.equal ( Just path, Just "second" )
                    ( pathAtLocationIn source { row = 5, column = 29 }, sliceAt source path )
        , Test.test "scope ancestry distinguishes branches and terminal selections" <|
            \_ ->
                Expect.equal [ True, False, False, False ]
                    [ Path.isPrefixOf (body 0 (IfThen WholeExpression)) (body 0 (IfThen (ApplicationFunction WholeExpression)))
                    , Path.isPrefixOf (body 0 (IfThen WholeExpression)) (body 0 (IfElse WholeExpression))
                    , Path.isPrefixOf (body 0 (IdentifierPart ReferenceName)) (body 0 (IdentifierPart ReferenceQualifier))
                    , Path.isPrefixOf (AtModule WholeModule) (AtImport 0 ImportedModuleName)
                    ]
        ]


slices : String -> String -> List ( FilePath, String ) -> Test
slices label source expected =
    Test.test label <|
        \_ ->
            case ElmSyntax.Concrete.Parser.FromString.parseFile source of
                Err error ->
                    Expect.fail ("Failed to parse fixture: " ++ error)

                Ok file ->
                    Expect.equal
                        (List.map (Tuple.second >> Just) expected)
                        (List.map
                            (\( target, _ ) -> Maybe.map (sliceRange source) (SourceLookup.rangeAtPath target file))
                            expected
                        )


rangeAt : String -> FilePath -> Maybe Range
rangeAt source target =
    ElmSyntax.Concrete.Parser.FromString.parseFile source
        |> Result.toMaybe
        |> Maybe.andThen (SourceLookup.rangeAtPath target)


sliceAt : String -> FilePath -> Maybe String
sliceAt source target =
    rangeAt source target |> Maybe.map (sliceRange source)


pathAtLocationIn : String -> Location -> Maybe FilePath
pathAtLocationIn source location =
    ElmSyntax.Concrete.Parser.FromString.parseFile source
        |> Result.toMaybe
        |> Maybe.map (SourceLookup.pathAtLocation location)


sliceRange : String -> Range -> String
sliceRange source range =
    String.split "\n" source
        |> List.indexedMap (\index line -> ( index + 1, line ))
        |> List.filter (\( row, _ ) -> row >= range.start.row && row <= range.end.row)
        |> List.map
            (\( row, line ) ->
                let
                    fromColumn =
                        if row == range.start.row then
                            range.start.column - 1

                        else
                            0

                    toColumn =
                        if row == range.end.row then
                            range.end.column - 1

                        else
                            String.length line
                in
                String.slice fromColumn toColumn line
            )
        |> String.join "\n"
