module BenchStr exposing (str_loop1, str_loop25, str_loop5, str_loop5_acc_fn, str_loop5_listacc)

{-| Benchmark two strategies for running a fixed-width black-box decoder over a
large `Bytes` input.

The black-box `elementDecoder` reads 4 bytes and produces a `String`. We compare:

1.  `str_loop1`: a single `Decode.loop` that calls `elementDecoder` until the
    bytes are consumed.

2.  `str_loop5`: same loop, but when at least 20 bytes remain it runs
    `elementDecoder5` (a `map5` of five `elementDecoder`s) per iteration, falling
    back to the single-element path for the tail.

3.  `str_loop25`: same idea but with `elementDecoder25` (a `map5` of five
    `elementDecoder5`s, i.e. 100 bytes per iteration), falling back to the 20-
    and 4-byte paths for the tail.

Run with:

```sh
elm-bench -f BenchStr.str_loop1 -f BenchStr.str_loop5 -f BenchStr.str_loop25 "()"
```

-}

import Bytes exposing (Bytes)
import Bytes.Decode as Decode exposing (Decoder, Step(..))
import Bytes.Encode as Encode



-- INPUT: 10k bytes built from a rotating ASCII alphabet


input10k : Bytes
input10k =
    let
        s =
            String.fromList
                (List.map (\i -> Char.fromCode (97 + modBy 26 i)) (List.range 0 9998))
    in
    Encode.encode (Encode.string s)


totalBytes : Int
totalBytes =
    Bytes.width input10k



-- BLACK-BOX ELEMENT DECODER (reads 4 bytes -> String)


elementDecoder : Decoder String
elementDecoder =
    Decode.string 4 |> Decode.map String.toUpper



-- STRATEGY 1: plain loop, 4 bytes per iteration


decoder1 : Decoder String
decoder1 =
    Decode.loop { remaining = totalBytes, acc = "" } step1


step1 : { remaining : Int, acc : String } -> Decoder (Step { remaining : Int, acc : String } String)
step1 { remaining, acc } =
    if remaining >= 4 then
        elementDecoder
            |> Decode.map (\s -> Loop { remaining = remaining - 4, acc = acc ++ s })

    else
        Decode.succeed (Done acc)



-- STRATEGY 2: batched loop (20 bytes per iteration), then tail


elementDecoder5 : Decoder String
elementDecoder5 =
    Decode.map5
        (\s1 s2 s3 s4 s5 -> s1 ++ s2 ++ s3 ++ s4 ++ s5 ++ "")
        elementDecoder
        elementDecoder
        elementDecoder
        elementDecoder
        elementDecoder


decoder5 : Decoder String
decoder5 =
    Decode.loop { remaining = totalBytes, acc = "" } step5


step5 : { remaining : Int, acc : String } -> Decoder (Step { remaining : Int, acc : String } String)
step5 { remaining, acc } =
    if remaining >= 20 then
        elementDecoder5
            |> Decode.map (\s -> Loop { remaining = remaining - 20, acc = acc ++ s })

    else if remaining >= 4 then
        elementDecoder
            |> Decode.map (\s -> Loop { remaining = remaining - 4, acc = acc ++ s })

    else
        Decode.succeed (Done acc)



-- STRATEGY 3: bigger batched loop (100 bytes per iteration), then tails


elementDecoder25 : Decoder String
elementDecoder25 =
    Decode.map5
        (\s1 s2 s3 s4 s5 -> s1 ++ s2 ++ s3 ++ s4 ++ s5 ++ "")
        elementDecoder5
        elementDecoder5
        elementDecoder5
        elementDecoder5
        elementDecoder5


decoder25 : Decoder String
decoder25 =
    Decode.loop { remaining = totalBytes, acc = "" } step25


step25 : { remaining : Int, acc : String } -> Decoder (Step { remaining : Int, acc : String } String)
step25 { remaining, acc } =
    if remaining >= 100 then
        elementDecoder25
            |> Decode.map (\s -> Loop { remaining = remaining - 100, acc = acc ++ s })

    else if remaining >= 20 then
        elementDecoder5
            |> Decode.map (\s -> Loop { remaining = remaining - 20, acc = acc ++ s })

    else if remaining >= 4 then
        elementDecoder
            |> Decode.map (\s -> Loop { remaining = remaining - 4, acc = acc ++ s })

    else
        Decode.succeed (Done acc)



-- STRATEGY 2b: same as STRATEGY 2, but accumulate chunks in a List String
-- and String.concat once at the end (avoids growing a deep ConsString tree
-- via repeated `acc ++ s`).


decoder5_listacc : Decoder String
decoder5_listacc =
    Decode.loop { remaining = totalBytes, chunks = [] } step5_listacc
        |> Decode.map (\chunks -> String.concat (List.reverse chunks))


step5_listacc : { remaining : Int, chunks : List String } -> Decoder (Step { remaining : Int, chunks : List String } (List String))
step5_listacc { remaining, chunks } =
    if remaining >= 20 then
        elementDecoder5
            |> Decode.map (\s -> Loop { remaining = remaining - 20, chunks = s :: chunks })

    else if remaining >= 4 then
        elementDecoder
            |> Decode.map (\s -> Loop { remaining = remaining - 4, chunks = s :: chunks })

    else
        Decode.succeed (Done chunks)



-- STRATEGY 2c: same as STRATEGY 2, but the chunk decoder produces
-- a `String -> String` builder so `acc` is folded into a single ++ chain
-- per chunk instead of building a temp 20-char string then concatenating it.


elementDecoder5_fn : Decoder (String -> String)
elementDecoder5_fn =
    Decode.map5
        (\s1 s2 s3 s4 s5 acc -> acc ++ s1 ++ s2 ++ s3 ++ s4 ++ s5 ++ "")
        elementDecoder
        elementDecoder
        elementDecoder
        elementDecoder
        elementDecoder


decoder5_acc_fn : Decoder String
decoder5_acc_fn =
    Decode.loop { remaining = totalBytes, acc = "" } step5_acc_fn


step5_acc_fn : { remaining : Int, acc : String } -> Decoder (Step { remaining : Int, acc : String } String)
step5_acc_fn { remaining, acc } =
    if remaining >= 20 then
        elementDecoder5_fn
            |> Decode.map (\f -> Loop { remaining = remaining - 20, acc = f acc })

    else if remaining >= 4 then
        elementDecoder
            |> Decode.map (\s -> Loop { remaining = remaining - 4, acc = acc ++ s })

    else
        Decode.succeed (Done acc)



-- BENCHMARK ENTRY POINTS


str_loop1 : () -> Int
str_loop1 () =
    Decode.decode decoder1 input10k
        |> Maybe.map String.length
        |> Maybe.withDefault 0


str_loop5 : () -> Int
str_loop5 () =
    Decode.decode decoder5 input10k
        |> Maybe.map String.length
        |> Maybe.withDefault 0


str_loop25 : () -> Int
str_loop25 () =
    Decode.decode decoder25 input10k
        |> Maybe.map String.length
        |> Maybe.withDefault 0


str_loop5_listacc : () -> Int
str_loop5_listacc () =
    Decode.decode decoder5_listacc input10k
        |> Maybe.map String.length
        |> Maybe.withDefault 0


str_loop5_acc_fn : () -> Int
str_loop5_acc_fn () =
    Decode.decode decoder5_acc_fn input10k
        |> Maybe.map String.length
        |> Maybe.withDefault 0
