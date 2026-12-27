using Xunit;

using static Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry.EmissionSymmetry;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.Symmetry;

public class InliningTests
{
    [Fact]
    public void Inlining_Higher_Order_Function_Lambda_Invoked_Once() =>
        AssertSymmetry(
            null,
            flatResult: false,
            """
            type MyResult good bad = Good good | Bad bad

            test otherResult =
                andThen
                    (\value -> if value < 11 || value > 13 then Good (value + 7) else Bad "test")
                    otherResult

            andThen callback result =
                case result of
                    Good value ->
                        callback value

                    Bad msg ->
                        Bad msg
            """,
            """
            type MyResult good bad = Good good | Bad bad

            test otherResult =
                case otherResult of
                    Good value ->
                        if value < 11 || value > 13 then Good (value + 7) else Bad "test"

                    Bad msg ->
                        Bad msg
            """);

    [Fact]
    public void Inlining_Fuse_Pipeline_of_Two() =>
        AssertSymmetry(
            null,
            flatResult: false,
            """
            type MyResult good bad = Good good | Bad bad

            test otherResult mapGood mapBad =
                otherResult
                    |> map mapGood
                    |> mapError mapBad

            map func ra =
                case ra of
                    Good a ->
                        Good (func a)

                    Bad e ->
                        Bad e

            mapError f result =
                case result of
                    Good v ->
                        Good v

                    Bad e ->
                        Bad (f e)
            """,
            """
            type MyResult good bad = Good good | Bad bad

            test otherResult mapGood mapBad =
                case otherResult of
                    Good value ->
                        Good (mapGood value)

                    Bad msg ->
                        Bad (mapBad msg)
            """);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void Computed_result_inputs_still_inline_to_cases(bool mapError)
    {
        var suffix = mapError ? @"|> Result.mapError (\error -> error + 1)" : "";
        var failure = mapError ? "Err (error + 1)" : "Err error";

        AssertSymmetry(
            null,
            flatResult: false,
            $"""
            test walk n =
                walk n
                    |> Result.map (\state -> ( state.first, state.second ))
                    {suffix}
            """,
            $"""
            test walk n =
                case walk n of
                    Ok state ->
                        Ok ( state.first, state.second )

                    Err error ->
                        {failure}
            """);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void Maybe_andThen_map_withDefault_fuses_into_nested_cases(bool captureLookup, bool computedInput)
    {
        // The real ElmMake.visit references a top-level declaration. Also check
        // a local lookup passed with name in the lifted callback's capture tuple.
        // The initial lookup can itself be an application, as in Dict.get key modules.
        var input = computedInput ? "get key modules" : "maybeModule";

        var lookup =
            captureLookup
            ?
            $"test lookup name {input} ="
            :
            $"""
              lookup module_ name =
                  if name == "main" then
                      Just module_
                  else
                      Nothing


              test name {input} =
              """;

        AssertSymmetry(
            null,
            flatResult: false,
            $"""
            type Definition
                = Function (List String) String
                | Constructor Int
                | EffectLeaf
                | PortBinding String


            {lookup}
                {input}
                    |> Maybe.andThen (\module_ -> lookup module_ name)
                    |> Maybe.map
                        (\definition ->
                            case definition of
                                Function arguments _ ->
                                    List.isEmpty arguments

                                Constructor arity ->
                                    arity == 0

                                EffectLeaf ->
                                    False

                                PortBinding _ ->
                                    True
                        )
                    |> Maybe.withDefault False
            """,
            $"""
            type Definition
                = Function (List String) String
                | Constructor Int
                | EffectLeaf
                | PortBinding String


            {lookup}
                case {input} of
                    Just module_ ->
                        case lookup module_ name of
                            Just definition ->
                                case definition of
                                    Function arguments _ ->
                                        List.isEmpty arguments

                                    Constructor arity ->
                                        arity == 0

                                    EffectLeaf ->
                                        False

                                    PortBinding _ ->
                                        True

                            Nothing ->
                                False

                    Nothing ->
                        False
            """);
    }
}
