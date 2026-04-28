module Chelovek0v.Base64.Encode exposing (encode, bytes)

import Chelovek0v.Base64.Shift as Shift exposing (Shift(..))
import Chelovek0v.Base64.Table as Table
import Bitwise
import Bytes exposing (Bytes)
import Bytes.Decode exposing (Step(..), loop)
import Bytes.Encode


bytes : Bytes -> String
bytes input =
    tryEncode input
        |> Maybe.withDefault ""


encode : Bytes -> String
encode =
    bytes


tryEncode : Bytes -> Maybe String
tryEncode input =
    let
        decoderInitialState =
            ( Bytes.width input, initialEncodeState )

        base64Decoder =
            loop decoderInitialState (decodeStep Bytes.Decode.unsignedInt8)
    in
    input
        |> Bytes.Decode.decode base64Decoder
        |> Maybe.map finalize


decodeStep : Bytes.Decode.Decoder Int -> DecodeState -> Bytes.Decode.Decoder (Step DecodeState EncodeState)
decodeStep octetDecoder ( n, encodeState ) =
    if n <= 0 then
        Bytes.Decode.succeed (Done encodeState)

    else
        Bytes.Decode.map (\octet -> Loop ( n - 1, encodeStep_ octet encodeState )) octetDecoder


type alias DecodeState =
    ( Int, EncodeState )


type alias EncodeState =
    ( Shift, Int, String )


initialEncodeState : EncodeState
initialEncodeState =
    ( Shift0, 0, "" )


encodeStep_ : Int -> EncodeState -> EncodeState
encodeStep_ octet (( shift, _, strAcc ) as encodeState) =
    let
        currentSixtet =
            sixtet octet encodeState

        base64Char =
            case shift of
                Shift6 ->
                    Table.encode currentSixtet
                        ++ Table.encode (Shift.shiftRightZfBy Shift2 octet)

                _ ->
                    Table.encode currentSixtet

        nextSixtet =
            case shift of
                Shift0 -> Shift.and Shift2 octet
                Shift2 -> Shift.and Shift4 octet
                Shift4 -> Shift.and Shift6 octet
                Shift6 -> Shift.and Shift2 octet
    in
    ( Shift.next shift, nextSixtet, strAcc ++ base64Char )


sixtet : Int -> EncodeState -> Int
sixtet octet ( shift, sixtet_, _ ) =
    case shift of
        Shift0 ->
            Shift.shiftRightZfBy Shift2 octet

        Shift2 ->
            Bitwise.or (Shift.shiftLeftBy Shift4 sixtet_) <|
                Shift.shiftRightZfBy Shift4 octet

        Shift4 ->
            Bitwise.or (Shift.shiftLeftBy Shift2 sixtet_) <|
                Shift.shiftRightZfBy Shift6 octet

        Shift6 ->
            sixtet_


finalize : EncodeState -> String
finalize ( shift, sixtet_, strAcc ) =
    case shift of
        Shift6 ->
            strAcc ++ Table.encode sixtet_

        Shift4 ->
            strAcc
                ++ Table.encode (Shift.shiftLeftBy Shift2 sixtet_)
                ++ "="

        Shift2 ->
            strAcc
                ++ Table.encode (Shift.shiftLeftBy Shift4 sixtet_)
                ++ "=="

        _ ->
            strAcc
