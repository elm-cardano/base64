module Base64Test exposing (suite)

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Base64"
        [ fromBytesTests
        , toBytesTests
        , toBytesUnsafeTests
        , roundTripTests
        ]



-- fromBytes


fromBytesTests : Test
fromBytesTests =
    describe "fromBytes"
        [ test "empty bytes" <|
            \_ ->
                Base64.fromBytes emptyBytes
                    |> Expect.equal ""
        , test "RFC 4648: f" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "f")
                    |> Expect.equal "Zg=="
        , test "RFC 4648: fo" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "fo")
                    |> Expect.equal "Zm8="
        , test "RFC 4648: foo" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "foo")
                    |> Expect.equal "Zm9v"
        , test "RFC 4648: foob" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "foob")
                    |> Expect.equal "Zm9vYg=="
        , test "RFC 4648: fooba" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "fooba")
                    |> Expect.equal "Zm9vYmE="
        , test "RFC 4648: foobar" <|
            \_ ->
                Base64.fromBytes (bytesFromAscii "foobar")
                    |> Expect.equal "Zm9vYmFy"
        , test "single zero byte" <|
            \_ ->
                Base64.fromBytes (makeBytes [ 0 ])
                    |> Expect.equal "AA=="
        , test "single 0xFF byte" <|
            \_ ->
                Base64.fromBytes (makeBytes [ 255 ])
                    |> Expect.equal "/w=="
        , test "three zero bytes" <|
            \_ ->
                Base64.fromBytes (makeBytes [ 0, 0, 0 ])
                    |> Expect.equal "AAAA"
        , test "output uses standard alphabet (+/)" <|
            \_ ->
                Base64.fromBytes (makeBytes [ 0xFB, 0xEF, 0xBF ])
                    |> Expect.equal "+++/"
        , test "output length is multiple of 4" <|
            \_ ->
                let
                    sizes : List Int
                    sizes =
                        List.range 0 20

                    allMultipleOf4 : Bool
                    allMultipleOf4 =
                        List.all
                            (\n ->
                                let
                                    len : Int
                                    len =
                                        String.length (Base64.fromBytes (makeBytesN n))
                                in
                                remainderBy 4 len == 0
                            )
                            sizes
                in
                Expect.equal True allMultipleOf4
        , test "12 bytes (single decode12Bytes)" <|
            \_ ->
                Base64.fromBytes (makeBytesN 12)
                    |> String.length
                    |> Expect.equal 16
        , test "60 bytes (single decode60Bytes)" <|
            \_ ->
                Base64.fromBytes (makeBytesN 60)
                    |> String.length
                    |> Expect.equal 80
        , test "61 bytes (decode60Bytes + tail)" <|
            \_ ->
                Base64.fromBytes (makeBytesN 61)
                    |> String.length
                    |> Expect.equal 84
        , test "large input (1024 bytes)" <|
            \_ ->
                let
                    expectedLen : Int
                    expectedLen =
                        4 * ceiling (toFloat 1024 / 3)
                in
                Base64.fromBytes (makeBytesN 1024)
                    |> String.length
                    |> Expect.equal expectedLen
        ]



-- toBytes


toBytesTests : Test
toBytesTests =
    describe "toBytes"
        [ test "empty string" <|
            \_ ->
                Base64.toBytes ""
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 0)
        , test "RFC 4648: Zg==" <|
            \_ ->
                Base64.toBytes "Zg=="
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zg==")
        , test "RFC 4648: Zm8=" <|
            \_ ->
                Base64.toBytes "Zm8="
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zm8=")
        , test "RFC 4648: Zm9v" <|
            \_ ->
                Base64.toBytes "Zm9v"
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 3)
        , test "RFC 4648: Zm9vYg==" <|
            \_ ->
                Base64.toBytes "Zm9vYg=="
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zm9vYg==")
        , test "RFC 4648: Zm9vYmE=" <|
            \_ ->
                Base64.toBytes "Zm9vYmE="
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zm9vYmE=")
        , test "RFC 4648: Zm9vYmFy" <|
            \_ ->
                Base64.toBytes "Zm9vYmFy"
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zm9vYmFy")
        , test "no padding is accepted" <|
            \_ ->
                Base64.toBytes "Zg"
                    |> Maybe.map Base64.fromBytes
                    |> Expect.equal (Just "Zg==")
        , test "single char is invalid (len mod 4 == 1)" <|
            \_ ->
                Base64.toBytes "Z"
                    |> Expect.equal Nothing
        , test "invalid character returns Nothing" <|
            \_ ->
                Base64.toBytes "Zm9@"
                    |> Expect.equal Nothing
        , test "space returns Nothing" <|
            \_ ->
                Base64.toBytes "Zm 9"
                    |> Expect.equal Nothing
        , test "newline returns Nothing" <|
            \_ ->
                Base64.toBytes "Zm\n9v"
                    |> Expect.equal Nothing
        , test "all uppercase letters" <|
            \_ ->
                Base64.toBytes "ABCDEFGHIJKLMNOPQRSTUVWX"
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 18)
        , test "all lowercase letters" <|
            \_ ->
                Base64.toBytes "abcdefghijklmnopqrstuvwx"
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 18)
        , test "digits and +/" <|
            \_ ->
                Base64.toBytes "0123456789+/"
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 9)
        , test "AA== decodes to single zero byte" <|
            \_ ->
                Base64.toBytes "AA=="
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 1)
        , test "AAAA decodes to three zero bytes" <|
            \_ ->
                Base64.toBytes "AAAA"
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 3)
        , test "large valid input" <|
            \_ ->
                let
                    b64 : String
                    b64 =
                        Base64.fromBytes (makeBytesN 1024)
                in
                Base64.toBytes b64
                    |> Maybe.map Bytes.width
                    |> Expect.equal (Just 1024)
        ]



-- toBytesUnsafe


toBytesUnsafeTests : Test
toBytesUnsafeTests =
    describe "toBytesUnsafe"
        [ test "empty string" <|
            \_ ->
                Base64.toBytesUnsafe ""
                    |> Bytes.width
                    |> Expect.equal 0
        , test "RFC 4648: Zm9v" <|
            \_ ->
                Base64.toBytesUnsafe "Zm9v"
                    |> Bytes.width
                    |> Expect.equal 3
        , test "with == padding" <|
            \_ ->
                Base64.toBytesUnsafe "Zg=="
                    |> Base64.fromBytes
                    |> Expect.equal "Zg=="
        , test "with = padding" <|
            \_ ->
                Base64.toBytesUnsafe "Zm8="
                    |> Base64.fromBytes
                    |> Expect.equal "Zm8="
        , test "no padding" <|
            \_ ->
                Base64.toBytesUnsafe "Zm9vYmFy"
                    |> Base64.fromBytes
                    |> Expect.equal "Zm9vYmFy"
        , test "matches toBytes on valid input" <|
            \_ ->
                let
                    input : String
                    input =
                        Base64.fromBytes (makeBytesN 256)

                    safe : Maybe String
                    safe =
                        Base64.toBytes input |> Maybe.map Base64.fromBytes

                    unsafe : String
                    unsafe =
                        Base64.toBytesUnsafe input |> Base64.fromBytes
                in
                Expect.equal safe (Just unsafe)
        ]



-- Round-trip tests


roundTripTests : Test
roundTripTests =
    describe "round-trip"
        [ test "fromBytes >> toBytes for various sizes" <|
            \_ ->
                let
                    sizes : List Int
                    sizes =
                        [ 0, 1, 2, 3, 4, 5, 7, 8, 11, 12, 13, 15, 16, 31, 32, 59, 60, 61, 63, 64, 128, 256, 512, 1024 ]

                    results : List String
                    results =
                        List.filterMap
                            (\n ->
                                let
                                    b64 : String
                                    b64 =
                                        Base64.fromBytes (makeBytesN n)

                                    roundTripped : Maybe String
                                    roundTripped =
                                        Base64.toBytes b64
                                            |> Maybe.map Base64.fromBytes
                                in
                                if roundTripped == Just b64 then
                                    Nothing

                                else
                                    Just (String.fromInt n)
                            )
                            sizes
                in
                Expect.equal [] results
        , test "toBytes >> fromBytes >> toBytes is stable" <|
            \_ ->
                let
                    b64 : String
                    b64 =
                        "SGVsbG8gV29ybGQh"

                    result : Maybe String
                    result =
                        Base64.toBytes b64
                            |> Maybe.map Base64.fromBytes
                            |> Maybe.andThen Base64.toBytes
                            |> Maybe.map Base64.fromBytes
                in
                Expect.equal (Just b64) result
        , test "toBytesUnsafe round-trip for various sizes" <|
            \_ ->
                let
                    sizes : List Int
                    sizes =
                        [ 0, 1, 2, 3, 4, 5, 12, 60, 61, 128, 1024 ]

                    results : List String
                    results =
                        List.filterMap
                            (\n ->
                                let
                                    b64 : String
                                    b64 =
                                        Base64.fromBytes (makeBytesN n)

                                    roundTripped : String
                                    roundTripped =
                                        Base64.toBytesUnsafe b64
                                            |> Base64.fromBytes
                                in
                                if roundTripped == b64 then
                                    Nothing

                                else
                                    Just (String.fromInt n)
                            )
                            sizes
                in
                Expect.equal [] results
        ]



-- Helpers


emptyBytes : Bytes
emptyBytes =
    Encode.encode (Encode.sequence [])


makeBytes : List Int -> Bytes
makeBytes values =
    Encode.encode (Encode.sequence (List.map Encode.unsignedInt8 values))


makeBytesN : Int -> Bytes
makeBytesN n =
    Encode.encode
        (Encode.sequence
            (List.map (\i -> Encode.unsignedInt8 (modBy 256 i)) (List.range 0 (n - 1)))
        )


bytesFromAscii : String -> Bytes
bytesFromAscii str =
    Encode.encode
        (Encode.sequence
            (List.map (\c -> Encode.unsignedInt8 (Char.toCode c)) (String.toList str))
        )


ceiling : Float -> Int
ceiling f =
    let
        i : Int
        i =
            truncate f
    in
    if toFloat i < f then
        i + 1

    else
        i
