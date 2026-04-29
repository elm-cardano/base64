module Base64ArrStr exposing (fromBytes, toBytes, toBytesUnsafe)

{-| Variant of `Base64` where each base64 character is fetched as a 1-char
`String` from a precomputed `Array String`. This skips the per-char
`Char.fromCode` and `String.cons` (which builds `String.fromChar c ++ s`),
and the 4-way branch in `unsafeToChar`.
-}

import Array exposing (Array)
import Bitwise
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Decode as Decode
import Bytes.Encode as Encode



-- ENCODING (Bytes -> String)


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
        c1 =
            Bitwise.shiftRightZfBy 8 a

        c2 =
            Bitwise.or
                (Bitwise.shiftLeftBy 16 (Bitwise.and 0xFF a))
                (Bitwise.shiftRightZfBy 16 b)

        c3 =
            Bitwise.or
                (Bitwise.shiftLeftBy 8 (Bitwise.and 0xFFFF b))
                (Bitwise.shiftRightZfBy 24 c)

        c4 =
            Bitwise.and 0x00FFFFFF c
    in
    ""
        |> bitsToChars0 c1
        |> bitsToChars0 c2
        |> bitsToChars0 c3
        |> bitsToChars0 c4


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
        p =
            charAt (Bitwise.shiftRightZfBy 18 bits)

        q =
            charAt (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63)

        r =
            charAt (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63)

        s =
            charAt (Bitwise.and bits 63)
    in
    case missing of
        0 ->
            p ++ q ++ r ++ s

        1 ->
            p ++ q ++ r ++ "="

        _ ->
            p ++ q ++ "=="


bitsToChars0 : Int -> String -> String
bitsToChars0 bits accum =
    accum
        ++ charAt (Bitwise.shiftRightZfBy 18 bits)
        ++ charAt (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63)
        ++ charAt (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63)
        ++ charAt (Bitwise.and bits 63)


charAt : Int -> String
charAt n =
    case n of
        0 ->
            "A"

        1 ->
            "B"

        2 ->
            "C"

        3 ->
            "D"

        4 ->
            "E"

        5 ->
            "F"

        6 ->
            "G"

        7 ->
            "H"

        8 ->
            "I"

        9 ->
            "J"

        10 ->
            "K"

        11 ->
            "L"

        12 ->
            "M"

        13 ->
            "N"

        14 ->
            "O"

        15 ->
            "P"

        16 ->
            "Q"

        17 ->
            "R"

        18 ->
            "S"

        19 ->
            "T"

        20 ->
            "U"

        21 ->
            "V"

        22 ->
            "W"

        23 ->
            "X"

        24 ->
            "Y"

        25 ->
            "Z"

        26 ->
            "a"

        27 ->
            "b"

        28 ->
            "c"

        29 ->
            "d"

        30 ->
            "e"

        31 ->
            "f"

        32 ->
            "g"

        33 ->
            "h"

        34 ->
            "i"

        35 ->
            "j"

        36 ->
            "k"

        37 ->
            "l"

        38 ->
            "m"

        39 ->
            "n"

        40 ->
            "o"

        41 ->
            "p"

        42 ->
            "q"

        43 ->
            "r"

        44 ->
            "s"

        45 ->
            "t"

        46 ->
            "u"

        47 ->
            "v"

        48 ->
            "w"

        49 ->
            "x"

        50 ->
            "y"

        51 ->
            "z"

        52 ->
            "0"

        53 ->
            "1"

        54 ->
            "2"

        55 ->
            "3"

        56 ->
            "4"

        57 ->
            "5"

        58 ->
            "6"

        59 ->
            "7"

        60 ->
            "8"

        61 ->
            "9"

        62 ->
            "+"

        _ ->
            "/"



-- DECODING (String -> Bytes)


toBytes : String -> Maybe Bytes
toBytes input =
    let
        len =
            String.length input
    in
    if len == 0 then
        Just emptyBytes

    else
        let
            paddingCount =
                if String.endsWith "==" input then
                    2

                else if String.endsWith "=" input then
                    1

                else
                    0

            stripped =
                if paddingCount > 0 then
                    String.dropRight paddingCount input

                else
                    input

            strippedLen =
                len - paddingCount
        in
        if remainderBy 4 strippedLen == 1 then
            Nothing

        else if not (String.all isValidBase64Char stripped) then
            Nothing

        else
            Just (toBytesHelper stripped)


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
    String.foldl decodeFoldStep ( 0, 0, [] ) stripped
        |> finalizeDecode


decodeFoldStep : Char -> ( Int, Int, List Encode.Encoder ) -> ( Int, Int, List Encode.Encoder )
decodeFoldStep char ( pos, acc, encoders ) =
    let
        val =
            unsafeConvertChar char
    in
    case pos of
        0 ->
            ( 1, Bitwise.shiftLeftBy 18 val, encoders )

        1 ->
            ( 2, Bitwise.or acc (Bitwise.shiftLeftBy 12 val), encoders )

        2 ->
            ( 3, Bitwise.or acc (Bitwise.shiftLeftBy 6 val), encoders )

        _ ->
            let
                combined =
                    Bitwise.or acc val
            in
            ( 0
            , 0
            , Encode.unsignedInt8 combined
                :: Encode.unsignedInt16 BE (Bitwise.shiftRightZfBy 8 combined)
                :: encoders
            )


finalizeDecode : ( Int, Int, List Encode.Encoder ) -> Bytes
finalizeDecode ( pos, acc, encoders ) =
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


isValidBase64Char : Char -> Bool
isValidBase64Char char =
    let
        key =
            Char.toCode char
    in
    (key >= 65 && key <= 90)
        || (key >= 97 && key <= 122)
        || (key >= 48 && key <= 57)
        || (key == 43)
        || (key == 47)


unsafeConvertChar : Char -> Int
unsafeConvertChar char =
    let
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
