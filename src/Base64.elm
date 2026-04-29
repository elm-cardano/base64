module Base64 exposing
    ( fromBytes
    , toBytes, toBytesUnsafe
    )

{-| Fast Base64 encoding and decoding for `Bytes`.

  - [`fromBytes`](#fromBytes) encodes `Bytes` into a Base64 `String`.
  - [`toBytes`](#toBytes) decodes a Base64 `String` into `Bytes`, with validation.
  - [`toBytesUnsafe`](#toBytesUnsafe) decodes a Base64 `String` into `Bytes`, without validation.


## Encoding

@docs fromBytes


## Decoding

@docs toBytes, toBytesUnsafe

-}

import Bitwise
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Decode as Decode
import Bytes.Encode as Encode



-- ENCODING (Bytes -> String)


{-| Encode `Bytes` to a Base64 string.

    import Base64
    import Bytes.Encode as Encode

    Encode.encode (Encode.sequence [ Encode.unsignedInt8 102, Encode.unsignedInt8 111, Encode.unsignedInt8 111 ])
        |> Base64.fromBytes
    --> "Zm9v"

    Encode.encode (Encode.sequence [])
        |> Base64.fromBytes
    --> ""

-}
fromBytes : Bytes -> String
fromBytes bytes =
    Decode.decode (encodeDecoder (Bytes.width bytes)) bytes
        |> Maybe.withDefault ""


encodeDecoder : Int -> Decode.Decoder String
encodeDecoder width =
    Decode.loop { remaining = width, string = "" } encodeLoop


encodeLoop : { remaining : Int, string : String } -> Decode.Decoder (Decode.Step { remaining : Int, string : String } String)
encodeLoop { remaining, string } =
    if remaining >= 60 then
        decode60Bytes
            |> Decode.map (\chunk -> Decode.Loop { remaining = remaining - 60, string = string ++ chunk })

    else if remaining >= 12 then
        decode12Bytes
            |> Decode.map (\chunk -> Decode.Loop { remaining = remaining - 12, string = string ++ chunk })

    else if remaining >= 3 then
        decode3Bytes
            |> Decode.map (\chunk -> Decode.Loop { remaining = remaining - 3, string = string ++ chunk })

    else if remaining == 2 then
        Decode.map2
            (\a b -> Decode.Done (string ++ bitsToChars (Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b)) 1))
            Decode.unsignedInt8
            Decode.unsignedInt8

    else if remaining == 1 then
        Decode.map
            (\a -> Decode.Done (string ++ bitsToChars (Bitwise.shiftLeftBy 16 a) 2))
            Decode.unsignedInt8

    else
        Decode.succeed (Decode.Done string)


u32 : Decode.Decoder Int
u32 =
    Decode.unsignedInt32 BE


decode60Bytes : Decode.Decoder String
decode60Bytes =
    Decode.map5
        (\s1 s2 s3 s4 s5 -> s1 ++ s2 ++ s3 ++ s4 ++ s5 ++ "")
        decode12Bytes
        decode12Bytes
        decode12Bytes
        decode12Bytes
        decode12Bytes


decode12Bytes : Decode.Decoder String
decode12Bytes =
    Decode.map3 decode12Help u32 u32 u32


decode12Help : Int -> Int -> Int -> String
decode12Help a b c =
    let
        c1 : Int
        c1 =
            Bitwise.shiftRightZfBy 8 a

        c2 : Int
        c2 =
            Bitwise.or
                (Bitwise.shiftLeftBy 16 (Bitwise.and 0xFF a))
                (Bitwise.shiftRightZfBy 16 b)

        c3 : Int
        c3 =
            Bitwise.or
                (Bitwise.shiftLeftBy 8 (Bitwise.and 0xFFFF b))
                (Bitwise.shiftRightZfBy 24 c)

        c4 : Int
        c4 =
            Bitwise.and 0x00FFFFFF c
    in
    ""
        ++ bitsToChars0 c1
        ++ bitsToChars0 c2
        ++ bitsToChars0 c3
        ++ bitsToChars0 c4


decode3Bytes : Decode.Decoder String
decode3Bytes =
    Decode.map3
        (\a b c ->
            bitsToChars
                (Bitwise.or
                    (Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b))
                    c
                )
                0
        )
        Decode.unsignedInt8
        Decode.unsignedInt8
        Decode.unsignedInt8


bitsToChars : Int -> Int -> String
bitsToChars bits missing =
    let
        p : Char
        p =
            Char.fromCode <| bitsToCode (Bitwise.shiftRightZfBy 18 bits)

        q : Char
        q =
            Char.fromCode <| bitsToCode (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63)

        r : Char
        r =
            Char.fromCode <| bitsToCode (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63)
    in
    case missing of
        0 ->
            let
                s : Char
                s =
                    Char.fromCode <| bitsToCode (Bitwise.and bits 63)
            in
            String.cons p (String.cons q (String.cons r (String.fromChar s)))

        1 ->
            String.cons p (String.cons q (String.cons r "="))

        _ ->
            String.cons p (String.cons q "==")


bitsToChars0 : Int -> String
bitsToChars0 bits =
    ""
        |> String.cons (Char.fromCode <| bitsToCode (Bitwise.and bits 63))
        |> String.cons (Char.fromCode <| bitsToCode (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63))
        |> String.cons (Char.fromCode <| bitsToCode (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63))
        |> String.cons (Char.fromCode <| bitsToCode (Bitwise.shiftRightZfBy 18 bits))


bitsToCode : Int -> Int
bitsToCode n =
    if n <= 25 then
        65 + n

    else if n <= 51 then
        71 + n

    else if n <= 61 then
        n - 4

    else if n == 62 then
        43

    else
        47



-- DECODING (String -> Bytes)


{-| Decode a Base64 string to `Bytes`, returning `Nothing` if the input
contains invalid characters or has an impossible length (e.g. 1 mod 4).

    import Base64
    import Bytes

    Base64.toBytes "Zm9v"
        |> Maybe.map Bytes.width
    --> Just 3

    Base64.toBytes "not valid!!"
    --> Nothing

-}
toBytes : String -> Maybe Bytes
toBytes input =
    let
        len : Int
        len =
            String.length input
    in
    if len == 0 then
        Just emptyBytes

    else
        let
            paddingCount : Int
            paddingCount =
                if String.endsWith "==" input then
                    2

                else if String.endsWith "=" input then
                    1

                else
                    0

            strippedLen : Int
            strippedLen =
                len - paddingCount
        in
        if remainderBy 4 strippedLen == 1 then
            Nothing

        else
            let
                stripped : String
                stripped =
                    if paddingCount > 0 then
                        String.dropRight paddingCount input

                    else
                        input

                state : { pos : Int, acc : Int, bad : Int, encoders : List Encode.Encoder }
                state =
                    String.foldl decodeFoldStepSafe
                        { pos = 0, acc = 0, bad = 0, encoders = [] }
                        stripped
            in
            if state.bad < 0 then
                Nothing

            else
                Just (finalizeDecode { pos = state.pos, acc = state.acc, encoders = state.encoders })


{-| Decode a Base64 string to `Bytes` without validating the input.

This is faster than [`toBytes`](#toBytes) but will produce garbage output
if the input is not a valid Base64 string. Use this when you trust the
input (e.g. it was produced by [`fromBytes`](#fromBytes)).

    import Base64
    import Bytes

    Base64.toBytesUnsafe "Zm9v"
        |> Bytes.width
    --> 3

-}
toBytesUnsafe : String -> Bytes
toBytesUnsafe input =
    if String.endsWith "==" input then
        toBytesHelper (String.dropRight 2 input)

    else if String.endsWith "=" input then
        toBytesHelper (String.dropRight 1 input)

    else
        toBytesHelper input


toBytesHelper : String -> Bytes
toBytesHelper stripped =
    String.foldl decodeFoldStep { pos = 0, acc = 0, encoders = [] } stripped
        |> finalizeDecode


decodeFoldStepSafe :
    Char
    -> { pos : Int, acc : Int, bad : Int, encoders : List Encode.Encoder }
    -> { pos : Int, acc : Int, bad : Int, encoders : List Encode.Encoder }
decodeFoldStepSafe char { pos, acc, bad, encoders } =
    let
        val : Int
        val =
            convertChar char

        newBad : Int
        newBad =
            Bitwise.or bad val
    in
    case pos of
        0 ->
            { pos = 1
            , acc = Bitwise.shiftLeftBy 18 val
            , bad = newBad
            , encoders = encoders
            }

        1 ->
            { pos = 2
            , acc = Bitwise.or acc (Bitwise.shiftLeftBy 12 val)
            , bad = newBad
            , encoders = encoders
            }

        2 ->
            { pos = 3
            , acc = Bitwise.or acc (Bitwise.shiftLeftBy 6 val)
            , bad = newBad
            , encoders = encoders
            }

        _ ->
            let
                combined : Int
                combined =
                    Bitwise.or acc val
            in
            { pos = 0
            , acc = 0
            , bad = newBad
            , encoders =
                Encode.unsignedInt8 combined
                    :: Encode.unsignedInt16 BE (Bitwise.shiftRightZfBy 8 combined)
                    :: encoders
            }


decodeFoldStep :
    Char
    -> { pos : Int, acc : Int, encoders : List Encode.Encoder }
    -> { pos : Int, acc : Int, encoders : List Encode.Encoder }
decodeFoldStep char { pos, acc, encoders } =
    let
        val : Int
        val =
            unsafeConvertChar char
    in
    case pos of
        0 ->
            { pos = 1, acc = Bitwise.shiftLeftBy 18 val, encoders = encoders }

        1 ->
            { pos = 2, acc = Bitwise.or acc (Bitwise.shiftLeftBy 12 val), encoders = encoders }

        2 ->
            { pos = 3, acc = Bitwise.or acc (Bitwise.shiftLeftBy 6 val), encoders = encoders }

        _ ->
            let
                combined : Int
                combined =
                    Bitwise.or acc val
            in
            { pos = 0
            , acc = 0
            , encoders =
                Encode.unsignedInt8 combined
                    :: Encode.unsignedInt16 BE (Bitwise.shiftRightZfBy 8 combined)
                    :: encoders
            }


finalizeDecode : { pos : Int, acc : Int, encoders : List Encode.Encoder } -> Bytes
finalizeDecode { pos, acc, encoders } =
    (case pos of
        2 ->
            Encode.unsignedInt8 (Bitwise.shiftRightZfBy 16 acc) :: encoders

        3 ->
            Encode.unsignedInt16 BE (Bitwise.shiftRightZfBy 8 acc) :: encoders

        _ ->
            encoders
    )
        |> List.reverse
        |> Encode.sequence
        |> Encode.encode


emptyBytes : Bytes
emptyBytes =
    Encode.encode (Encode.sequence [])


convertChar : Char -> Int
convertChar char =
    let
        key : Int
        key =
            Char.toCode char
    in
    if key >= 65 && key <= 90 then
        key - 65

    else if key >= 97 && key <= 122 then
        key - 71

    else if key >= 48 && key <= 57 then
        key + 4

    else if key == 43 then
        62

    else if key == 47 then
        63

    else
        -1


unsafeConvertChar : Char -> Int
unsafeConvertChar char =
    let
        key : Int
        key =
            Char.toCode char
    in
    if key >= 65 && key <= 90 then
        key - 65

    else if key >= 97 && key <= 122 then
        key - 71

    else if key >= 48 && key <= 57 then
        key + 4

    else if key == 43 then
        62

    else
        63
