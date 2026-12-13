module ElmCompiler.Emit exposing (choice, export, functionValue, item)

import PineLanguage exposing (Value(..), valueFromInt, valueFromString)
import PineLanguageStrict exposing (Expression(..), encodeExpressionAsValue)


item : Int -> Expression -> Expression
item index source =
    BuiltinExpression "head"
        (if index == 0 then
            source

         else
            BuiltinExpression "skip" (ListExpression [ LitralExpression (valueFromInt index), source ])
        )


choice : String -> List Expression -> Expression
choice name args =
    ListExpression (LitralExpression (valueFromString "<Choice>") :: LitralExpression (valueFromString name) :: args)


export : Int -> Value -> List Value -> Value
export arity body functions =
    if arity == 0 then
        EvalExpression (LitralExpression body) (ListExpression [ ListExpression (List.map LitralExpression functions) ])
            |> encodeExpressionAsValue

    else
        wrapper arity body (ListValue functions) |> encodeExpressionAsValue


functionValue : Int -> Expression -> Expression -> Expression
functionValue arity body functions =
    let
        bodySlot =
            valueFromString "__elm_in_elm_body__"

        functionsSlot =
            valueFromString "__elm_in_elm_functions__"

        replace value =
            if value == bodySlot then
                Just body

            else if value == functionsSlot then
                Just functions

            else
                Nothing
    in
    quote replace (wrapper arity bodySlot functionsSlot)


wrapper : Int -> Value -> Value -> Expression
wrapper arity body functions =
    let
        placeholder index =
            ListValue [ valueFromString "__elm_in_elm_argument__", valueFromInt index ]

        earlierArgs =
            List.range 1 (arity - 1)

        invocation =
            EvalExpression (LitralExpression body)
                (ListExpression
                    (LitralExpression functions
                        :: (List.map (placeholder >> LitralExpression) earlierArgs ++ [ EnvironmentExpression ])
                    )
                )

        capture index =
            quote
                (\value ->
                    if value == placeholder index then
                        Just EnvironmentExpression

                    else
                        Nothing
                )
    in
    -- Each outer level produces the next encoded expression with one more argument made literal.
    List.foldr capture invocation earlierArgs


quote : (Value -> Maybe Expression) -> Expression -> Expression
quote replace expression =
    let
        node name fields =
            ListExpression (LitralExpression (valueFromString name) :: fields)

        recurse =
            quote replace
    in
    case expression of
        LitralExpression value ->
            node "Litral" [ Maybe.withDefault (LitralExpression value) (replace value) ]

        ListExpression children ->
            node "List" (List.map recurse children)

        EvalExpression encoded environment ->
            node "Eval" [ recurse encoded, recurse environment ]

        EnvironmentExpression ->
            node "Environment" []

        BuiltinExpression name input ->
            node "Builtin" [ LitralExpression (valueFromString name), recurse input ]

        ConditionalExpression condition whenFalse whenTrue ->
            node "Conditional" (List.map recurse [ condition, whenFalse, whenTrue ])

        LabelExpression label child ->
            node "Label" [ LitralExpression label, recurse child ]

        MalformedExpression encoded ->
            LitralExpression encoded
