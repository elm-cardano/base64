module Bench exposing
    ( danfishgold_dec_1024
    , danfishgold_dec_16
    , danfishgold_enc_0to32
    , danfishgold_enc_1024
    , danfishgold_enc_10k
    , danfishgold_enc_16
    , ours_dec_1024
    , ours_dec_16
    , ours_enc_0to32
    , ours_enc_1024
    , ours_enc_10k
    , ours_enc_16
    , ours_safe_dec_1024
    , ours_safe_dec_16
    )

{-| Benchmark functions for Base64 encoding and decoding.

All encoding functions return `String`, all decoding functions return `Int`
(byte width) so they can be compared in a single elm-bench run.

Both `ours` and `danfishgold` operate on `Bytes` inputs of identical content,
so the numbers are directly comparable.


## Encoding (-> String)

Mixed (sweep over sizes 0..32):

```sh
elm-bench -f Bench.ours_enc_0to32 -f Bench.danfishgold_enc_0to32 "()"
```

Small (16 bytes):

```sh
elm-bench -f Bench.ours_enc_16 -f Bench.danfishgold_enc_16 "()"
```

Big (1024 bytes):

```sh
elm-bench -f Bench.ours_enc_1024 -f Bench.danfishgold_enc_1024 "()"
```

Bigger (10k bytes):

```sh
elm-bench -f Bench.ours_enc_10k -f Bench.danfishgold_enc_10k "()"
```


## Decoding (-> Bytes)

Small (16 bytes):

```sh
elm-bench -f Bench.ours_dec_16 -f Bench.ours_safe_dec_16 -f Bench.danfishgold_dec_16 "()"
```

Big (1024 bytes):

```sh
elm-bench -f Bench.ours_dec_1024 -f Bench.ours_safe_dec_1024 -f Bench.danfishgold_dec_1024 "()"
```

-}

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Danfishgold.Base64



-- INPUT DATA


makeBytes : Int -> Bytes
makeBytes n =
    Encode.encode
        (Encode.sequence
            (List.map (\i -> Encode.unsignedInt8 (modBy 256 i)) (List.range 0 (n - 1)))
        )


bytes16 : Bytes
bytes16 =
    makeBytes 16


bytes1024 : Bytes
bytes1024 =
    makeBytes 1024


bytes10k : Bytes
bytes10k =
    makeBytes 10000


bytesList0to32 : List Bytes
bytesList0to32 =
    List.map makeBytes (List.range 0 32)


b64string16 : String
b64string16 =
    Danfishgold.Base64.fromBytes bytes16
        |> Maybe.withDefault ""


b64string1024 : String
b64string1024 =
    Danfishgold.Base64.fromBytes bytes1024
        |> Maybe.withDefault ""



-- ENCODING: all return String


{-| ours encode 16 bytes.
-}
ours_enc_16 : () -> String
ours_enc_16 () =
    Base64.fromBytes bytes16


{-| ours encode 1024 bytes.
-}
ours_enc_1024 : () -> String
ours_enc_1024 () =
    Base64.fromBytes bytes1024


{-| ours encode 10k bytes.
-}
ours_enc_10k : () -> String
ours_enc_10k () =
    Base64.fromBytes bytes10k


{-| danfishgold encode 16 bytes.
-}
danfishgold_enc_16 : () -> String
danfishgold_enc_16 () =
    Danfishgold.Base64.fromBytes bytes16
        |> Maybe.withDefault ""


{-| danfishgold encode 1024 bytes.
-}
danfishgold_enc_1024 : () -> String
danfishgold_enc_1024 () =
    Danfishgold.Base64.fromBytes bytes1024
        |> Maybe.withDefault ""


{-| danfishgold encode 10k bytes.
-}
danfishgold_enc_10k : () -> String
danfishgold_enc_10k () =
    Danfishgold.Base64.fromBytes bytes10k
        |> Maybe.withDefault ""



-- DECODING: all return Int (byte count)


{-| ours decode 16 bytes.
-}
ours_dec_16 : () -> Int
ours_dec_16 () =
    Bytes.width (Base64.toBytesUnsafe b64string16)


{-| ours decode 1024 bytes.
-}
ours_dec_1024 : () -> Int
ours_dec_1024 () =
    Bytes.width (Base64.toBytesUnsafe b64string1024)


{-| ours safe decode 16 bytes.
-}
ours_safe_dec_16 : () -> Int
ours_safe_dec_16 () =
    Base64.toBytes b64string16
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0


{-| ours safe decode 1024 bytes.
-}
ours_safe_dec_1024 : () -> Int
ours_safe_dec_1024 () =
    Base64.toBytes b64string1024
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0


{-| danfishgold decode 16 bytes.
-}
danfishgold_dec_16 : () -> Int
danfishgold_dec_16 () =
    Danfishgold.Base64.toBytes b64string16
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0


{-| danfishgold decode 1024 bytes.
-}
danfishgold_dec_1024 : () -> Int
danfishgold_dec_1024 () =
    Danfishgold.Base64.toBytes b64string1024
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0



-- ENCODING SWEEP: sizes 0 to 32


{-| ours encode all sizes 0..32.
-}
ours_enc_0to32 : () -> Int
ours_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64.fromBytes b)) 0 bytesList0to32


{-| danfishgold encode all sizes 0..32.
-}
danfishgold_enc_0to32 : () -> Int
danfishgold_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Maybe.withDefault "" (Danfishgold.Base64.fromBytes b))) 0 bytesList0to32
