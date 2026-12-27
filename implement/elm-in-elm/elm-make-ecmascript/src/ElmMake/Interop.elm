module ElmMake.Interop exposing (Codec, Payload(..), decoder, fields, payload)

import ElmMake.EmissionMode as EmissionMode
import ElmMake.Errors as Errors
import ElmMake.JavaScriptLiterals as Literals
import ElmMake.JavaScriptNames as Names
import ElmMake.JavaScriptSyntax as JS
import ElmMake.Model exposing (..)
import ElmMake.SourceLocation as Location
import ElmMake.Types as Types
import Set


{-| Closed wire types shared by flags and ports. Resolve aliases before choosing
codecs, and keep wire keys independent of optimized JavaScript property names.
-}
type Payload
    = Empty
    | Scalar String
    | Optional Payload
    | Collection String Payload
    | Product (List Payload)
    | Object (List ( String, Payload ))


payload : Environment -> Module -> UnsupportedCapability -> Types.Type -> Result MakeError Payload
payload environment owner feature annotation =
    let
        invalid =
            Err (Errors.unsupported (Location.File owner.file) feature)

        resolve seen tipe =
            let
                child =
                    resolve seen
            in
            case tipe of
                Types.Unit ->
                    Ok Empty

                Types.Record Nothing entries ->
                    entries
                        |> List.sortBy Tuple.first
                        |> traverse (\( name, value ) -> child value |> Result.map (Tuple.pair name))
                        |> Result.map Object

                Types.Tupled items ->
                    if List.member (List.length items) [ 2, 3 ] then
                        traverse child items |> Result.map Product

                    else
                        invalid

                Types.Typed (( _, _, name ) as key) args ->
                    case ( key, args ) of
                        ( ( "elm/core", "Basics", "Int" ), [] ) ->
                            Ok (Scalar "int")

                        ( ( "elm/core", "Basics", "Float" ), [] ) ->
                            Ok (Scalar "float")

                        ( ( "elm/core", "Basics", "Bool" ), [] ) ->
                            Ok (Scalar "bool")

                        ( ( "elm/core", "String", "String" ), [] ) ->
                            Ok (Scalar "string")

                        ( ( "elm/json", "Json.Encode", "Value" ), [] ) ->
                            Ok (Scalar "value")

                        ( ( "elm/core", "Maybe", "Maybe" ), [ item ] ) ->
                            child item |> Result.map Optional

                        ( ( "elm/core", "Array", "Array" ), [ item ] ) ->
                            child item |> Result.map (Collection "array")

                        ( ( "elm/core", "List", "List" ), [ item ] ) ->
                            child item |> Result.map (Collection "list")

                        _ ->
                            if Set.member key seen then
                                Err (Errors.fileError owner (CyclicTypeAlias name))

                            else
                                Types.expandAlias environment key args
                                    |> Result.andThen
                                        (\expanded ->
                                            case expanded of
                                                Just value ->
                                                    resolve (Set.insert key seen) value

                                                Nothing ->
                                                    invalid
                                        )

                _ ->
                    invalid
    in
    resolve Set.empty annotation


fields : Payload -> List String
fields wire =
    case wire of
        Object entries ->
            List.concatMap (\( name, value ) -> name :: fields value) entries

        Product items ->
            List.concatMap fields items

        Collection _ item ->
            fields item

        Optional item ->
            fields item

        _ ->
            []


type alias Codec =
    { expression : JS.Expr, dependencies : List Global }


ref : Global -> JS.Expr
ref =
    globalName >> JS.Ref


list : List JS.Expr -> JS.Expr
list values =
    if List.isEmpty values then
        JS.Ref "_List_Nil"

    else
        JS.Call (JS.Ref "_List_fromArray") [ JS.Array values ]


decoder : Mode -> Payload -> Codec
decoder mode wire =
    let
        decode name =
            ( "elm/json", "Json.Decode", name )

        call name =
            JS.call (ref (decode name))

        success expr =
            { expression = call "succeed" [ expr ], dependencies = [ decode "succeed" ] }

        bind accessor ( local, key, item ) inner =
            let
                nested =
                    decoder mode item
            in
            { expression =
                call "andThen"
                    [ JS.Function [ local ] [ JS.Return inner.expression ]
                    , call accessor [ key, nested.expression ]
                    ]
            , dependencies = decode "andThen" :: decode accessor :: nested.dependencies ++ inner.dependencies
            }
    in
    case wire of
        Empty ->
            { expression = call "null" [ if mode.flavor == Optimize then JS.Literal "0" else JS.Ref "_Utils_Tuple0" ]
            , dependencies = [ decode "null" ]
            }

        Scalar name ->
            { expression = ref (decode name), dependencies = [ decode name ] }

        Collection name item ->
            let
                nested =
                    decoder mode item
            in
            { expression = call name [ nested.expression ], dependencies = decode name :: nested.dependencies }

        Optional item ->
            let
                nothing =
                    ( "elm/core", "Maybe", "Nothing" )

                just =
                    ( "elm/core", "Maybe", "Just" )

                nested =
                    decoder mode item
            in
            { expression =
                call "oneOf"
                    [ list [ call "null" [ ref nothing ], call "map" [ ref just, nested.expression ] ] ]
            , dependencies = nothing :: just :: decode "oneOf" :: decode "null" :: decode "map" :: nested.dependencies
            }

        Object entries ->
            let
                record =
                    JS.Object (List.map (\( key, _ ) -> ( EmissionMode.field mode key, JS.Ref (Names.local key) )) entries)
            in
            entries
                |> List.map (\( key, item ) -> ( Names.local key, JS.Literal (Literals.string key), item ))
                |> List.foldl (bind "field") (success record)

        Product items ->
            let
                locals =
                    List.indexedMap (\i item -> ( "_v" ++ String.fromInt i, JS.Literal (String.fromInt i), item )) items

                tuple =
                    JS.Call (JS.Ref ("_Utils_Tuple" ++ String.fromInt (List.length items))) (List.map (\( name, _, _ ) -> JS.Ref name) locals)
            in
            List.foldr (bind "index") (success tuple) locals
