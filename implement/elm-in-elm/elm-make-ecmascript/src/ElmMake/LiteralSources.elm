module ElmMake.LiteralSources exposing (fromFile)

import Char
import Dict exposing (Dict)
import ElmMake.JavaScriptLiterals exposing (unicode)
import ElmMake.Model exposing (SourceOrigin(..), setterValuePaths)
import ElmSyntax.Concrete.Declaration as Declaration
import ElmSyntax.Concrete.Expression as Expr exposing (Expression(..))
import ElmSyntax.Concrete.File exposing (File)
import ElmSyntax.Concrete.Node as Node
import ElmSyntax.Concrete.SeparatedSyntaxList as Separated
import ElmSyntax.Path as Path


{-| An origin tree preserves spelling and source ranges without changing the shared
abstract syntax model. Edges use the same roles as the language-service paths.
-}
fromFile : File -> Dict String SourceOrigin
fromFile file =
    file.declarations
        |> List.filterMap
            (\declarationNode ->
                case Node.value declarationNode of
                    Declaration.FunctionDeclaration function ->
                        let
                            implementation =
                                Node.value function.declaration
                        in
                        Just ( Node.value implementation.name, expression implementation.expression )

                    _ ->
                        Nothing
            )
        |> Dict.fromList


expression : Node.Node Expression -> SourceOrigin
expression node =
    let
        children values =
            SourceOrigin Nothing (List.map (Tuple.mapSecond expression) values) (Just (Node.range node))

        indexed role values =
            List.indexedMap (\index value -> ( role index Path.WholeExpression, value )) values

        fields role setters =
            setters
                |> separated
                |> setterValuePaths role (.fieldName >> Node.value)
                |> List.map (Tuple.mapSecond .valueExpr)
                |> children
    in
    case Node.value node of
        StringLiteral _ (Just source) ->
            SourceOrigin (Just ("'" ++ stringContent source ++ "'")) [] (Just (Node.range node))

        MultilineStringLiteral _ (Just lines) ->
            SourceOrigin (Just ("'" ++ stringContent (String.join "\n" lines) ++ "'")) [] (Just (Node.range node))

        FloatLiteral text ->
            SourceOrigin (Just (String.replace "E" "e" text)) [] (Just (Node.range node))

        Parenthesized value ->
            expression value

        Negation value ->
            children [ ( Path.Negated Path.WholeExpression, value ) ]

        Application function arguments ->
            children (( Path.ApplicationFunction Path.WholeExpression, function ) :: indexed Path.ApplicationArgument arguments)

        OperatorApplication _ _ left right ->
            children [ ( Path.OperatorLeft Path.WholeExpression, left ), ( Path.OperatorRight Path.WholeExpression, right ) ]

        IfBlock _ condition _ yes _ no ->
            children
                [ ( Path.IfCondition Path.WholeExpression, condition )
                , ( Path.IfThen Path.WholeExpression, yes )
                , ( Path.IfElse Path.WholeExpression, no )
                ]

        ListExpr entries ->
            children (indexed Path.ListElement (separated entries))

        TupledExpression entries ->
            children (indexed Path.TupleElement (separated entries))

        RecordExpr entries ->
            fields Path.RecordSetter entries

        RecordUpdateExpression _ _ entries ->
            fields Path.UpdatedField entries

        RecordAccess target _ ->
            children [ ( Path.AccessedRecord Path.WholeExpression, target ) ]

        LambdaExpression lambda ->
            children [ ( Path.LambdaBody Path.WholeExpression, lambda.expression ) ]

        CaseExpression case_ ->
            children
                (( Path.CaseSubject Path.WholeExpression, case_.expression )
                    :: List.indexedMap
                        (\index branch -> ( Path.CaseBranch index (Path.BranchBody Path.WholeExpression), branch.expression ))
                        case_.cases
                )

        LetExpression let_ ->
            children
                (( Path.LetBody Path.WholeExpression, let_.expression )
                    :: List.indexedMap
                        (\index declarationNode ->
                            case Node.value declarationNode of
                                Expr.LetFunction function ->
                                    ( Path.LetBinding index (Path.InLetImplementation (Path.FunctionBody Path.WholeExpression))
                                    , (Node.value function.declaration).expression
                                    )

                                Expr.LetDestructuring _ _ value ->
                                    ( Path.LetBinding index (Path.DestructuringBody Path.WholeExpression), value )
                        )
                        let_.declarations
                )

        _ ->
            SourceOrigin Nothing [] (Just (Node.range node))


separated : Separated.SeparatedSyntaxList a -> List a
separated values =
    case values of
        Separated.Empty ->
            []

        Separated.NonEmpty first rest ->
            first :: List.map Tuple.second rest


stringContent : String -> String
stringContent source =
    let
        chars =
            String.toList source

        needsEscape char =
            char == '\\' || char == '\'' || char == '\n' || char == '\u{000D}'
    in
    if List.any needsEscape chars then
        escapeChars chars [] |> List.reverse |> String.concat

    else
        source


escapeChars : List Char -> List String -> List String
escapeChars chars chunks =
    case chars of
        [] ->
            chunks

        '\\' :: 'u' :: '{' :: rest ->
            case unicodeDigits rest 0 of
                Just ( code, remaining ) ->
                    let
                        escaped =
                            if code < 0x10000 then
                                unicode code

                            else
                                unicode (0xD800 + ((code - 0x10000) // 0x0400)) ++ unicode (0xDC00 + modBy 0x0400 (code - 0x10000))
                    in
                    escapeChars remaining (escaped :: chunks)

                Nothing ->
                    escapeChars ('{' :: rest) ("\\u" :: chunks)

        '\\' :: escaped :: rest ->
            escapeChars rest (("\\" ++ String.fromChar escaped) :: chunks)

        [ '\\' ] ->
            "\\\\" :: chunks

        '\'' :: rest ->
            escapeChars rest ("\\'" :: chunks)

        '\n' :: rest ->
            escapeChars rest ("\\n" :: chunks)

        '\u{000D}' :: rest ->
            escapeChars rest ("\\r" :: chunks)

        char :: rest ->
            escapeChars rest (String.fromChar char :: chunks)


unicodeDigits : List Char -> Int -> Maybe ( Int, List Char )
unicodeDigits chars code =
    case chars of
        [] ->
            Nothing

        '}' :: rest ->
            Just ( code, rest )

        digit :: rest ->
            unicodeDigits rest (code * 16 + hexValue digit)


hexValue : Char -> Int
hexValue char =
    if Char.isDigit char then
        Char.toCode char - Char.toCode '0'

    else
        Char.toCode (Char.toUpper char) - Char.toCode 'A' + 10
