module Fuzz.Internal exposing (Fuzzer(..), generate)

{-| This module is here just to hide the `generate` function from the end users
of the library.
-}

import GenResult exposing (GenResult(..))
import PRNG exposing (PRNG)


type Fuzzer a
    = Fuzzer (PRNG -> GenResult a)


generate : PRNG -> Fuzzer a -> GenResult a
generate prng (Fuzzer fuzzer) =
    let
        result =
            fuzzer prng
    in
    case result of
        Generated output ->
            -- Demand the entire sample even when the property ignores it.
            if Pine_kernel.equal [ output.value, output.value ] then
                result

            else
                Rejected { reason = "Generated value did not equal itself", prng = output.prng }

        Rejected _ ->
            result
