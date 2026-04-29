module VariantsTest exposing (suite)

{-| Correctness checks that our implementation produces identical output
to the danfishgold reference for various input sizes.
-}

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Danfishgold.Base64
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Cross-check against danfishgold"
        [ fromBytesEquivalence
        , toBytesEquivalence
        ]


fromBytesEquivalence : Test
fromBytesEquivalence =
    describe "fromBytes matches danfishgold"
        (List.map
            (\n ->
                test (String.fromInt n ++ " bytes") <|
                    \_ ->
                        let
                            bytes : Bytes
                            bytes =
                                makeBytes n

                            ours : String
                            ours =
                                Base64.fromBytes bytes

                            theirs : String
                            theirs =
                                Danfishgold.Base64.fromBytes bytes
                                    |> Maybe.withDefault ""
                        in
                        Expect.equal theirs ours
            )
            sizes
        )


toBytesEquivalence : Test
toBytesEquivalence =
    describe "toBytes matches danfishgold"
        (List.map
            (\n ->
                test (String.fromInt n ++ " bytes round-trip") <|
                    \_ ->
                        let
                            b64 : String
                            b64 =
                                Danfishgold.Base64.fromBytes (makeBytes n)
                                    |> Maybe.withDefault ""

                            ours : Maybe String
                            ours =
                                Base64.toBytes b64
                                    |> Maybe.map Base64.fromBytes

                            theirs : Maybe String
                            theirs =
                                Danfishgold.Base64.toBytes b64
                                    |> Maybe.map (\b -> Danfishgold.Base64.fromBytes b |> Maybe.withDefault "")
                        in
                        Expect.equal theirs ours
            )
            sizes
        )


sizes : List Int
sizes =
    [ 0, 1, 2, 3, 4, 5, 7, 8, 12, 15, 16, 31, 32, 59, 60, 61, 64, 128, 256, 512, 1024 ]


makeBytes : Int -> Bytes
makeBytes n =
    Encode.encode
        (Encode.sequence
            (List.map (\i -> Encode.unsignedInt8 (modBy 256 i)) (List.range 0 (n - 1)))
        )
