module Newlandsvalley.BinaryBase64 exposing (encode, decode)

import Array exposing (..)
import Bitwise exposing (..)
import Char exposing (fromCode, toCode)
import List.Extra
import Maybe exposing (withDefault)
import String exposing (fromList, toList)


type alias Octet =
    Int


type alias ByteString =
    List Octet


encodeArray : Array Char
encodeArray =
    Array.fromList
        [ 'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M'
        , 'N', 'O', 'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z'
        , 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm'
        , 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x', 'y', 'z'
        , '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '+', '/'
        ]


int4_char3 : List Int -> List Char
int4_char3 is =
    let
        groupsOfFour values =
            let
                grouper elem acc =
                    case acc of
                        [] ->
                            [ [ elem ] ]

                        x :: xs ->
                            if List.length x == 4 then
                                [ elem ] :: acc

                            else
                                (x ++ [ elem ]) :: xs
            in
            List.reverse <| List.foldl grouper [] values
    in
    is
        |> groupsOfFour
        |> List.map
            (\subgroup ->
                case subgroup of
                    a :: b :: c :: d :: _ ->
                        let
                            n =
                                Bitwise.or
                                    (Bitwise.or (Bitwise.shiftLeftBy 18 a) (Bitwise.shiftLeftBy 12 b))
                                    (Bitwise.or (Bitwise.shiftLeftBy 6 c) d)
                        in
                        fromCode (Bitwise.and (Bitwise.shiftRightBy 16 n) 0xFF)
                            :: fromCode (Bitwise.and (Bitwise.shiftRightBy 8 n) 0xFF)
                            :: fromCode (Bitwise.and n 0xFF)
                            :: []

                    [ a, b, c ] ->
                        let
                            n =
                                Bitwise.or
                                    (Bitwise.or (Bitwise.shiftLeftBy 18 a) (Bitwise.shiftLeftBy 12 b))
                                    (Bitwise.shiftLeftBy 6 c)
                        in
                        [ fromCode (Bitwise.and (Bitwise.shiftRightBy 16 n) 0xFF)
                        , fromCode (Bitwise.and (Bitwise.shiftRightBy 8 n) 0xFF)
                        ]

                    [ a, b ] ->
                        let
                            n =
                                Bitwise.or (Bitwise.shiftLeftBy 18 a) (Bitwise.shiftLeftBy 12 b)
                        in
                        [ fromCode (Bitwise.and (Bitwise.shiftRightBy 16 n) 0xFF) ]

                    [ _ ] ->
                        []

                    [] ->
                        []
            )
        |> List.concat


char3_int4 : List Char -> List Int
char3_int4 cs =
    char3_int4_fold cs []


char3_int4_fold : List Char -> List Int -> List Int
char3_int4_fold cs acc =
    case cs of
        a :: b :: c :: t ->
            let
                n =
                    Bitwise.or (toCode c) <|
                        Bitwise.or
                            (Bitwise.shiftLeftBy 16 <| toCode a)
                            (Bitwise.shiftLeftBy 8 <| toCode b)
            in
            char3_int4_fold t
                (acc
                    ++ [ Bitwise.and (Bitwise.shiftRightBy 18 n) 0x3F
                       , Bitwise.and (Bitwise.shiftRightBy 12 n) 0x3F
                       , Bitwise.and (Bitwise.shiftRightBy 6 n) 0x3F
                       , Bitwise.and n 0x3F
                       ]
                )

        [ a, b ] ->
            let
                n =
                    Bitwise.or
                        (Bitwise.shiftLeftBy 16 <| toCode a)
                        (Bitwise.shiftLeftBy 8 <| toCode b)
            in
            acc
                ++ [ Bitwise.and (shiftRightBy 18 n) 0x3F
                   , Bitwise.and (shiftRightBy 12 n) 0x3F
                   , Bitwise.and (shiftRightBy 6 n) 0x3F
                   ]

        [ a ] ->
            let
                n =
                    shiftLeftBy 16 (toCode a)
            in
            acc
                ++ [ Bitwise.and (shiftRightBy 18 n) 0x3F
                   , Bitwise.and (shiftRightBy 12 n) 0x3F
                   ]

        [] ->
            acc


enc1 : Int -> Char
enc1 i =
    Array.get i encodeArray
        |> withDefault '?'


quadruplets : List Char -> List Char
quadruplets cs =
    quadruplets_fold cs []


quadruplets_fold : List Char -> List Char -> List Char
quadruplets_fold cs acc =
    case cs of
        a :: b :: c :: d :: t ->
            quadruplets_fold t (acc ++ [ a, b, c, d ])

        [ a, b, c ] ->
            acc ++ [ a, b, c, '=' ]

        [ a, b ] ->
            acc ++ [ a, b, '=', '=' ]

        [ _ ] ->
            []

        [] ->
            acc


enc : List Int -> List Char
enc =
    List.map enc1 >> quadruplets


dcd : List Char -> List Int
dcd cs =
    cs
        |> List.Extra.takeWhile (\a -> a /= '=')
        |> List.map
            (\h ->
                if h <= 'Z' && h >= 'A' then
                    toCode h - toCode 'A'

                else if h >= '0' && h <= '9' then
                    toCode h - toCode '0' + 52

                else if h >= 'a' && h <= 'z' then
                    toCode h - toCode 'a' + 26

                else if h == '+' then
                    62

                else if h == '/' then
                    63

                else
                    0
            )


isBase64Char : Char -> Bool
isBase64Char c =
    (List.member c <| Array.toList encodeArray) || (c == '=')


isBase64 : String -> Bool
isBase64 =
    String.all isBase64Char


decodeString : String -> ByteString
decodeString =
    String.toList >> dcd >> int4_char3 >> List.map toCode


encode : ByteString -> String
encode =
    List.map fromCode >> char3_int4 >> enc >> String.fromList


decode : String -> Result String ByteString
decode s =
    if isBase64 s then
        Ok (decodeString s)

    else
        Err "invalid Base64 string"
