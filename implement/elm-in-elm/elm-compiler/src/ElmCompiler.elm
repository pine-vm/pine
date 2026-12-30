module ElmCompiler exposing (CompileError(..), compile)

import Dict exposing (Dict)
import ElmCompiler.Emit as Emit
import ElmSyntax.Abstract.ConvertFromConcrete as Abstract
import ElmSyntax.Abstract.Declaration exposing (Declaration(..))
import ElmSyntax.Abstract.Exposing exposing (Exposing(..), TopLevelExpose(..))
import ElmSyntax.Abstract.Expression as Syntax
import ElmSyntax.Abstract.File exposing (File)
import ElmSyntax.Abstract.Module as Module exposing (Module(..))
import ElmSyntax.Abstract.Pattern exposing (Pattern(..))
import ElmSyntax.Concrete.Parser.FromString as Parser
import PineLanguage exposing (Value(..), valueFromInt, valueFromString)
import PineLanguageStrict exposing (Expression(..), encodeExpressionAsValue, falseValue, trueValue)
import Set exposing (Set)


type CompileError
    = MissingPackages (List ( String, String ))
    | CompilationError String


type alias Source =
    ( String, String )


type alias Name =
    ( String, String )


type Definition
    = Function Syntax.FunctionImplementation
    | Constructor String Int


type alias Program =
    { modules : Dict String File
    , definitions : Dict Name ( Int, Definition )
    }


type alias Context =
    { program : Program
    , moduleName : String
    , bindings : Dict String (List Int)
    , functions : List Int
    }


type alias Emitted =
    { code : Expression
    , dependencies : Set Name
    }


type alias Compiled =
    { arity : Int
    , body : Value
    , dependencies : Set Name
    }


{-| Compile requested declarations to the production interactive-environment layout.
The host selects exact package versions; this function reports all missing archives before parsing.
-}
compile : List Source -> List ( String, String ) -> List ( ( String, String ), List Source ) -> List Name -> Result CompileError Value
compile sources requirements packageSources roots =
    let
        packages =
            Dict.fromList packageSources

        required =
            Set.fromList requirements

        missing =
            Set.filter (\identity -> not (Dict.member identity packages)) required
    in
    if Set.isEmpty missing then
        let
            packageFiles =
                Dict.toList packages
                    |> List.concatMap
                        (\( (( name, version ) as identity), files ) ->
                            if Set.member identity required then
                                List.map (\( path, source ) -> ( name ++ "@" ++ version ++ "/" ++ path, source )) files

                            else
                                []
                        )
        in
        parseProgram (sources ++ packageFiles)
            |> Result.andThen (\program -> compileRoots program (Set.fromList roots |> Set.toList))
            |> Result.mapError CompilationError

    else
        Err (MissingPackages (Set.toList missing))


parseProgram : List Source -> Result String Program
parseProgram sources =
    let
        addModule ( path, source ) modules =
            Parser.parseFile source
                |> Result.map Abstract.fromFile
                |> Result.mapError (\error -> path ++ ": " ++ error)
                |> Result.andThen
                    (\file ->
                        let
                            moduleName =
                                Module.moduleName file.moduleDefinition |> String.join "."
                        in
                        if Dict.member moduleName modules then
                            Err ("Duplicate module " ++ moduleName ++ " in " ++ path)

                        else
                            Ok (Dict.insert moduleName file modules)
                    )

        members moduleName member =
            case member of
                FunctionDeclaration { declaration } ->
                    [ ( ( moduleName, declaration.name ), Function declaration ) ]

                ChoiceTypeDeclaration choice ->
                    List.map
                        (\constructor ->
                            ( ( moduleName, constructor.name ), Constructor choice.name (List.length constructor.arguments) )
                        )
                        choice.constructors

                _ ->
                    []

        index modules =
            let
                namedDefinitions =
                    Dict.toList modules
                        |> List.concatMap (\( name, file ) -> List.concatMap (members name) file.declarations)
                        |> List.sortBy Tuple.first

                definitions =
                    List.indexedMap (\position ( name, def ) -> ( name, ( position, def ) )) namedDefinitions |> Dict.fromList
            in
            if Dict.size definitions == List.length namedDefinitions then
                Ok { modules = modules, definitions = definitions }

            else
                Err "Duplicate top-level declaration or constructor."
    in
    List.foldl (\source -> Result.andThen (addModule source)) (Ok Dict.empty) sources
        |> Result.andThen index


compileRoots : Program -> List Name -> Result String Value
compileRoots program roots =
    compileReachable program roots Dict.empty
        |> Result.andThen
            (\compiled ->
                let
                    referenced =
                        Dict.foldl (\_ artifact -> Set.union artifact.dependencies) Set.empty compiled

                    bodies =
                        Dict.toList program.definitions
                            |> List.map
                                (\( name, _ ) ->
                                    if Set.member name referenced then
                                        Dict.get name compiled
                                            |> Maybe.map .body
                                            |> Maybe.withDefault (ListValue [])

                                    else
                                        ListValue []
                                )

                    -- Keep the same slot numbers in every body, but do not capture unused slots at the end.
                    functions =
                        List.reverse bodies
                            |> dropUnusedSlots
                            |> List.reverse

                    addRoot (( moduleName, name ) as qualified) modules =
                        case Dict.get qualified compiled of
                            Just artifact ->
                                let
                                    entry =
                                        named name (Emit.export artifact.arity artifact.body functions)
                                in
                                Ok (Dict.update moduleName (\entries -> Just (entry :: Maybe.withDefault [] entries)) modules)

                            Nothing ->
                                Err ("Missing compiled root " ++ moduleName ++ "." ++ name)
                in
                List.foldr (\root -> Result.andThen (addRoot root)) (Ok Dict.empty) roots
                    |> Result.map (Dict.toList >> List.map (\( name, entries ) -> named name (ListValue entries)) >> ListValue)
            )


dropUnusedSlots : List Value -> List Value
dropUnusedSlots reversed =
    case reversed of
        (ListValue []) :: rest ->
            dropUnusedSlots rest

        _ ->
            reversed


named : String -> Value -> Value
named name value =
    ListValue [ valueFromString name, value ]


compileReachable : Program -> List Name -> Dict Name Compiled -> Result String (Dict Name Compiled)
compileReachable program pending compiled =
    case pending of
        [] ->
            Ok compiled

        (( moduleName, name ) as qualified) :: remaining ->
            if Dict.member qualified compiled then
                compileReachable program remaining compiled

            else
                case Dict.get qualified program.definitions of
                    Nothing ->
                        Err ("Unknown declaration " ++ moduleName ++ "." ++ name)

                    Just ( _, def ) ->
                        let
                            context =
                                { program = program, moduleName = moduleName, bindings = Dict.empty, functions = [ 0 ] }
                        in
                        case compileDefinition context name def of
                            Err error ->
                                Err (moduleName ++ "." ++ name ++ ": " ++ error)

                            Ok ( arity, emitted ) ->
                                compileReachable program
                                    (Set.toList emitted.dependencies ++ remaining)
                                    (Dict.insert qualified
                                        { arity = arity
                                        , body = encodeExpressionAsValue emitted.code
                                        , dependencies = emitted.dependencies
                                        }
                                        compiled
                                    )


arityOf : Definition -> Int
arityOf definition =
    case definition of
        Function declaration ->
            List.length declaration.arguments

        Constructor _ arity ->
            arity


compileDefinition : Context -> String -> Definition -> Result String ( Int, Emitted )
compileDefinition context name definition =
    case definition of
        Function declaration ->
            compileBody context declaration.arguments declaration.expression
                |> Result.map (Tuple.pair (List.length declaration.arguments))

        Constructor _ arity ->
            Ok ( arity, leaf (Emit.choice name (List.map (\index -> at [ index ]) (List.range 1 arity))) )


compileBody : Context -> List Pattern -> Syntax.Expression -> Result String Emitted
compileBody context patterns body =
    let
        bind path pattern bindings =
            case pattern of
                VarPattern name ->
                    Ok (Dict.insert name path bindings)

                AllPattern ->
                    Ok bindings

                UnitPattern ->
                    Ok bindings

                TuplePattern items ->
                    List.indexedMap (\index item -> ( path ++ [ index ], item )) items
                        |> List.foldl (\( itemPath, item ) -> Result.andThen (bind itemPath item)) (Ok bindings)

                AsPattern inner name ->
                    bind path inner (Dict.insert name path bindings)

                _ ->
                    Err "Unsupported parameter pattern."
    in
    List.indexedMap Tuple.pair patterns
        |> List.foldl (\( index, pattern ) -> Result.andThen (bind [ index + 1 ] pattern)) (Ok context.bindings)
        |> Result.andThen (\bindings -> compileExpression { context | bindings = bindings } body)


compileExpression : Context -> Syntax.Expression -> Result String Emitted
compileExpression context expression =
    let
        child =
            compileExpression context

        items expressions =
            traverse child expressions |> Result.map (\children -> combine (ListExpression (List.map .code children)) children)
    in
    case expression of
        Syntax.UnitExpr ->
            literal (ListValue [])

        Syntax.IntegerLiteral integer ->
            literal (valueFromInt integer)

        Syntax.CharLiteral code ->
            literal (valueFromString (String.fromChar (Char.fromCode code)))

        Syntax.StringLiteral text ->
            Ok (leaf (Emit.choice "String" [ LitralExpression (valueFromString text) ]))

        Syntax.Negation operand ->
            child operand |> Result.map (mapCode negateInteger)

        Syntax.ListExpr elements ->
            items elements

        Syntax.TupledExpression elements ->
            items elements

        Syntax.IfBlock condition whenTrue whenFalse ->
            Result.map3 (\c f t -> combine (ConditionalExpression c.code f.code t.code) [ c, f, t ])
                (child condition)
                (child whenFalse)
                (child whenTrue)

        Syntax.Identifier namespace name ->
            compileReference context namespace name

        Syntax.Application (Syntax.Identifier [ "Pine_builtin" ] name) [ input ] ->
            if Set.member name pineBuiltins then
                child input |> Result.map (mapCode (BuiltinExpression name))

            else
                Err ("Unknown Pine builtin " ++ name)

        Syntax.Application function arguments ->
            Result.map2
                (\f args -> combine (List.foldl (\arg fn -> EvalExpression fn arg.code) f.code args) (f :: args))
                (child function)
                (traverse child arguments)

        Syntax.OperatorApplication operator _ left right ->
            compileOperator operator
                |> Result.andThen
                    (\emit ->
                        Result.map2 (\l r -> combine (emit l.code r.code) [ l, r ]) (child left) (child right)
                    )

        Syntax.LambdaExpression parameters body ->
            let
                nested =
                    { context | bindings = Dict.map (\_ path -> 0 :: path) context.bindings, functions = 0 :: context.functions }
            in
            compileBody nested parameters body
                |> Result.map
                    (mapCode
                        (\code ->
                            Emit.functionValue (List.length parameters) (LitralExpression (encodeExpressionAsValue code)) EnvironmentExpression
                        )
                    )

        Syntax.FloatLiteral _ ->
            Err "Float literals are not supported yet."

        Syntax.PrefixOperator _ ->
            Err "Prefix operators are not supported yet."

        Syntax.CaseExpression _ _ ->
            Err "Case expressions are not supported yet."

        Syntax.LetExpression _ _ ->
            Err "Let expressions are not supported yet."

        Syntax.RecordExpr _ ->
            Err "Record expressions are not supported yet."

        Syntax.RecordAccess _ _ ->
            Err "Record access is not supported yet."

        Syntax.RecordAccessFunction _ ->
            Err "Record access functions are not supported yet."

        Syntax.RecordUpdateExpression _ _ ->
            Err "Record updates are not supported yet."

        Syntax.GLSLExpression _ ->
            Err "GLSL expressions are not supported."


compileReference : Context -> List String -> String -> Result String Emitted
compileReference context namespace name =
    case
        if List.isEmpty namespace then
            Dict.get name context.bindings

        else
            Nothing
    of
        Just path ->
            Ok (leaf (at path))

        Nothing ->
            case globalCandidates context namespace name of
                [ ( qualified, ( index, definition ) ) ] ->
                    let
                        functions =
                            at context.functions

                        body =
                            Emit.item index functions

                        arity =
                            arityOf definition
                    in
                    Ok
                        { code =
                            if arity == 0 then
                                EvalExpression body (ListExpression [ functions ])

                            else
                                Emit.functionValue arity body functions
                        , dependencies = Set.singleton qualified
                        }

                [] ->
                    case ( namespace, name ) of
                        ( [], "True" ) ->
                            literal trueValue

                        ( [], "False" ) ->
                            literal falseValue

                        _ ->
                            Err ("Unknown or unexposed reference " ++ String.join "." (namespace ++ [ name ]))

                _ ->
                    Err ("Ambiguous reference " ++ String.join "." (namespace ++ [ name ]))


globalCandidates : Context -> List String -> String -> List ( Name, ( Int, Definition ) )
globalCandidates context namespace name =
    let
        fromModule moduleName =
            let
                qualified =
                    ( moduleName, name )
            in
            Dict.get qualified context.program.definitions |> Maybe.map (Tuple.pair qualified)

        imported import_ =
            let
                moduleName =
                    String.join "." import_.moduleName
            in
            fromModule moduleName
                |> Maybe.andThen
                    (\(( _, ( _, def ) ) as candidate) ->
                        let
                            visibleFromImport =
                                if List.isEmpty namespace then
                                    Maybe.map (isExposed name def) import_.exposingList == Just True

                                else
                                    namespace == Maybe.withDefault import_.moduleName import_.moduleAlias

                            exposedFromModule =
                                Dict.get moduleName context.program.modules
                                    |> Maybe.map (\file -> isExposed name def (moduleExposing file.moduleDefinition))
                        in
                        if visibleFromImport && exposedFromModule == Just True then
                            Just candidate

                        else
                            Nothing
                    )

        local =
            if List.isEmpty namespace || String.join "." namespace == context.moduleName then
                fromModule context.moduleName

            else
                Nothing
    in
    case local of
        Just candidate ->
            [ candidate ]

        Nothing ->
            Dict.get context.moduleName context.program.modules
                |> Maybe.map (\file -> List.filterMap imported file.imports)
                |> Maybe.withDefault []


moduleExposing : Module -> Exposing
moduleExposing module_ =
    case module_ of
        NormalModule data ->
            data.exposingList

        PortModule data ->
            data.exposingList

        EffectModule data ->
            data.exposingList


isExposed : String -> Definition -> Exposing -> Bool
isExposed name definition exposingList =
    case exposingList of
        All ->
            True

        Explicit entries ->
            List.any
                (\entry ->
                    case ( definition, entry ) of
                        ( Function _, FunctionExpose exposedName ) ->
                            exposedName == name

                        ( Constructor typeName _, TypeExpose exposedType ) ->
                            exposedType.name == typeName && exposedType.exposesConstructors

                        _ ->
                            False
                )
                entries


integerComparison : Bool -> Expression -> Expression -> Expression
integerComparison strict lower upper =
    let
        minusOne =
            LitralExpression (valueFromInt -1)

        product =
            BuiltinExpression "int_mul" (ListExpression [ lower, minusOne ])

        terms =
            if strict then
                [ product, upper, minusOne ]

            else
                [ product, upper ]
    in
    BuiltinExpression "head" (BuiltinExpression "int_add" (ListExpression terms))


compileOperator : String -> Result String (Expression -> Expression -> Expression)
compileOperator operator =
    let
        builtin name left right =
            BuiltinExpression name (ListExpression [ left, right ])

        not expr =
            ConditionalExpression expr (LitralExpression trueValue) (LitralExpression falseValue)
    in
    case operator of
        "+" ->
            Ok (builtin "int_add")

        "-" ->
            Ok (\left right -> builtin "int_add" left (negateInteger right))

        "*" ->
            Ok (builtin "int_mul")

        "==" ->
            Ok (builtin "equal")

        "/=" ->
            Ok (\left right -> not (builtin "equal" left right))

        "<=" ->
            Ok (integerComparison False)

        ">=" ->
            Ok (\left right -> integerComparison False right left)

        "<" ->
            Ok (integerComparison True)

        ">" ->
            Ok (\left right -> integerComparison True right left)

        "&&" ->
            Ok (\left right -> ConditionalExpression left (LitralExpression falseValue) right)

        "||" ->
            Ok (\left right -> ConditionalExpression left right (LitralExpression trueValue))

        "::" ->
            Ok (\left right -> builtin "concat" (ListExpression [ left ]) right)

        _ ->
            Err ("Unsupported operator " ++ operator)


negateInteger : Expression -> Expression
negateInteger expression =
    -- The raw Pine negate builtin flips the sign byte even for zero.
    BuiltinExpression "int_mul" (ListExpression [ LitralExpression (valueFromInt -1), expression ])


pineBuiltins : Set String
pineBuiltins =
    Set.fromList
        [ "equal", "negate", "length", "head", "skip", "take", "reverse", "concat"
        , "int_add", "int_mul"
        , "bit_and", "bit_or", "bit_xor", "bit_not", "bit_shift_left", "bit_shift_right"
        ]


at : List Int -> Expression
at path =
    List.foldl Emit.item EnvironmentExpression path


literal : Value -> Result String Emitted
literal =
    LitralExpression >> leaf >> Ok


leaf : Expression -> Emitted
leaf code =
    { code = code, dependencies = Set.empty }


mapCode : (Expression -> Expression) -> Emitted -> Emitted
mapCode map emitted =
    { emitted | code = map emitted.code }


combine : Expression -> List Emitted -> Emitted
combine code children =
    { code = code
    , dependencies = List.foldl (\child -> Set.union child.dependencies) Set.empty children
    }


traverse : (a -> Result x b) -> List a -> Result x (List b)
traverse map items =
    List.foldl (\item -> Result.andThen (\reversed -> Result.map (\mapped -> mapped :: reversed) (map item))) (Ok []) items
        |> Result.map List.reverse
