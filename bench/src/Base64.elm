module Base64 exposing (fromBytes, toBytes, toBytesUnsafe)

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
    if remaining >= 30 then
        decode30Bytes
            |> Decode.map
                (\chunk ->
                    Decode.Loop
                        { remaining = remaining - 30
                        , string = string ++ chunk
                        }
                )

    else if remaining >= 15 then
        decode15Bytes
            |> Decode.map
                (\chunk ->
                    Decode.Loop
                        { remaining = remaining - 15
                        , string = string ++ chunk
                        }
                )

    else if remaining >= 3 then
        Decode.map3
            (\a b c ->
                let
                    combined =
                        Bitwise.or (Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b)) c
                in
                Decode.Loop
                    { remaining = remaining - 3
                    , string = string ++ bitsToChars combined 0
                    }
            )
            Decode.unsignedInt8
            Decode.unsignedInt8
            Decode.unsignedInt8

    else if remaining == 0 then
        Decode.succeed (Decode.Done string)

    else if remaining == 2 then
        Decode.map2
            (\a b ->
                Decode.Done (string ++ bitsToChars (Bitwise.or (Bitwise.shiftLeftBy 16 a) (Bitwise.shiftLeftBy 8 b)) 1)
            )
            Decode.unsignedInt8
            Decode.unsignedInt8

    else
        Decode.map
            (\a -> Decode.Done (string ++ bitsToChars (Bitwise.shiftLeftBy 16 a) 2))
            Decode.unsignedInt8


u32 : Decode.Decoder Int
u32 =
    Decode.unsignedInt32 BE


u16 : Decode.Decoder Int
u16 =
    Decode.unsignedInt16 BE


decode30Bytes : Decode.Decoder String
decode30Bytes =
    Decode.map4 (\f a b c -> f a b c)
        (Decode.map5 decode30Help u32 u32 u32 u32 u32)
        u32
        u32
        u16


decode30Help : Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> String
decode30Help a b c d e f g h =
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

        c5 =
            Bitwise.shiftRightZfBy 8 d

        c6 =
            Bitwise.or
                (Bitwise.shiftLeftBy 16 (Bitwise.and 0xFF d))
                (Bitwise.shiftRightZfBy 16 e)

        c7 =
            Bitwise.or
                (Bitwise.shiftLeftBy 8 (Bitwise.and 0xFFFF e))
                (Bitwise.shiftRightZfBy 24 f)

        c8 =
            Bitwise.and 0x00FFFFFF f

        c9 =
            Bitwise.shiftRightZfBy 8 g

        c10 =
            Bitwise.or
                (Bitwise.shiftLeftBy 16 (Bitwise.and 0xFF g))
                h
    in
    ""
        |> bitsToChars0 c10
        |> encodeThreeGroups c9 c8 c7
        |> encodeThreeGroups c6 c5 c4
        |> encodeThreeGroups c3 c2 c1


decode15Bytes : Decode.Decoder String
decode15Bytes =
    Decode.map5 decode15Help u32 u32 u32 u16 Decode.unsignedInt8


decode15Help : Int -> Int -> Int -> Int -> Int -> String
decode15Help a b c d e =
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

        c5 =
            Bitwise.or (Bitwise.shiftLeftBy 8 d) e
    in
    ""
        |> bitsToChars0 c5
        |> bitsToChars0 c4
        |> bitsToChars0 c3
        |> bitsToChars0 c2
        |> bitsToChars0 c1


bitsToChars : Int -> Int -> String
bitsToChars bits missing =
    let
        p =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits)

        q =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63)

        r =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63)

        s =
            unsafeToChar (Bitwise.and bits 63)
    in
    case missing of
        0 ->
            String.cons p (String.cons q (String.cons r (String.fromChar s)))

        1 ->
            String.cons p (String.cons q (String.cons r "="))

        _ ->
            String.cons p (String.cons q "==")


bitsToChars0 : Int -> String -> String
bitsToChars0 bits accum =
    accum
        |> String.cons (unsafeToChar (Bitwise.and bits 63))
        |> String.cons (unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits) 63))
        |> String.cons (unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits) 63))
        |> String.cons (unsafeToChar (Bitwise.shiftRightZfBy 18 bits))


encodeThreeGroups : Int -> Int -> Int -> String -> String
encodeThreeGroups bits1 bits2 bits3 accum =
    let
        p =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits1)

        q =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits1) 63)

        r =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits1) 63)

        s =
            unsafeToChar (Bitwise.and bits1 63)

        a =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits2)

        b_ =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits2) 63)

        c_ =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits2) 63)

        d_ =
            unsafeToChar (Bitwise.and bits2 63)

        x =
            unsafeToChar (Bitwise.shiftRightZfBy 18 bits3)

        y =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 12 bits3) 63)

        z =
            unsafeToChar (Bitwise.and (Bitwise.shiftRightZfBy 6 bits3) 63)

        w =
            unsafeToChar (Bitwise.and bits3 63)
    in
    accum
        |> String.cons s
        |> String.cons r
        |> String.cons q
        |> String.cons p
        |> String.cons d_
        |> String.cons c_
        |> String.cons b_
        |> String.cons a
        |> String.cons w
        |> String.cons z
        |> String.cons y
        |> String.cons x


unsafeToChar : Int -> Char
unsafeToChar n =
    if n <= 25 then
        Char.fromCode (65 + n)

    else if n <= 51 then
        Char.fromCode (97 + n - 26)

    else if n <= 61 then
        Char.fromCode (48 + n - 52)

    else if n == 62 then
        '+'

    else
        '/'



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
