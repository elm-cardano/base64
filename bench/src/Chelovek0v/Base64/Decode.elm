module Chelovek0v.Base64.Decode exposing (decode, bytes)

import Chelovek0v.Base64.Shift as Shift exposing (Shift(..))
import Chelovek0v.Base64.Table as Table
import Bitwise
import Bytes exposing (Bytes)
import Bytes.Encode
import Regex exposing (Regex)


bytes : String -> Maybe Bytes
bytes input =
    case tryDecode input of
        Ok ( _, _, deferredEncoders ) ->
            Just (encodeBytes deferredEncoders)

        Err _ ->
            Nothing


decode : String -> Maybe Bytes
decode =
    bytes


tryDecode : String -> Result () DecodeState
tryDecode input =
    strip input
        |> Result.andThen validate
        |> Result.map
            (String.foldl
                (\char state ->
                    Table.decode char
                        |> Maybe.map (\sextet_ -> decodeStep sextet_ state)
                        |> Maybe.withDefault state
                )
                initialState
            )


type alias DecodeState =
    ( Shift, Int, List Bytes.Encode.Encoder )


initialState : DecodeState
initialState =
    ( Shift0, 0, [] )


encodeBytes : List Bytes.Encode.Encoder -> Bytes
encodeBytes encoders =
    List.reverse encoders
        |> Bytes.Encode.sequence
        |> Bytes.Encode.encode


decodeStep : Int -> DecodeState -> DecodeState
decodeStep sextet_ ( shift, partialByte, deferredEncoders ) =
    let
        finishedByte =
            case shift of
                Shift0 -> Nothing
                Shift2 -> Just (finishPartialByte Shift4 sextet_ partialByte)
                Shift4 -> Just (finishPartialByte Shift2 sextet_ partialByte)
                Shift6 -> Just (Bitwise.or partialByte sextet_)

        nextDeferredDecoders =
            case finishedByte of
                Just byte_ ->
                    Bytes.Encode.unsignedInt8 byte_ :: deferredEncoders

                Nothing ->
                    deferredEncoders

        nextBlankByte =
            case shift of
                Shift0 -> Shift.shiftLeftBy Shift2 sextet_
                Shift2 -> Shift.shiftLeftBy Shift4 sextet_
                Shift4 -> Shift.shiftLeftBy Shift6 sextet_
                Shift6 -> 0
    in
    ( Shift.decodeNext shift, nextBlankByte, nextDeferredDecoders )


finishPartialByte : Shift -> Int -> Int -> Int
finishPartialByte shift sextet_ partialByte =
    Bitwise.or partialByte (Shift.shiftRightZfBy shift sextet_)


strip : String -> Result a String
strip input =
    if String.endsWith "==" input then
        Ok (String.dropRight 2 input)

    else if String.endsWith "=" input then
        Ok (String.dropRight 1 input)

    else
        Ok input


validate : String -> Result () String
validate input =
    let
        regex =
            Regex.fromString "^[A-Za-z0-9\\/+]*$"
                |> Maybe.withDefault Regex.never
    in
    if Regex.contains regex input then
        Ok input

    else
        Err ()
