module Bench exposing
    ( chelovek0v_dec_1024
    , chelovek0v_dec_16
    , chelovek0v_enc_1024
    , chelovek0v_enc_16
    , danfishgold_dec_1024
    , danfishgold_dec_16
    , danfishgold_enc_1024
    , danfishgold_enc_0to32
    , danfishgold_enc_10k
    , danfishgold_enc_16
    , newlandsvalley_dec_1024
    , newlandsvalley_dec_16
    , newlandsvalley_enc_1024
    , newlandsvalley_enc_16
    , ours_arrchar_enc_0to32
    , ours_arrchar_enc_1024
    , ours_arrchar_enc_10k
    , ours_arrstr_enc_0to32
    , ours_arrstr_enc_1024
    , ours_arrstr_enc_10k
    , ours_bis_enc_0to32
    , ours_bis_enc_1024
    , ours_bis_enc_10k
    , ours_bis_enc_16
    , ours_dec_1024
    , ours_dec_16
    , ours_enc_0to32
    , ours_enc_1024
    , ours_enc_10k
    , ours_enc_16
    , ours_inline_enc_0to32
    , ours_inline_enc_1024
    , ours_inline_enc_10k
    , ours_safe_dec_1024
    , ours_safe_dec_16
    , ours_slice_enc_0to32
    , ours_slice_enc_1024
    , ours_slice_enc_10k
    , truqu_dec_1024
    , truqu_dec_16
    , truqu_enc_1024
    , truqu_enc_10k
    , truqu_enc_16
    , waratuman_dec_1024
    , waratuman_dec_16
    , waratuman_enc_1024
    , waratuman_enc_16
    )

{-| Benchmark functions for Base64 encoding and decoding.

All encoding functions return `String`, all decoding functions return `Int`
(byte width or list length) so they can be compared in a single elm-bench run.

Only `ours`, `ours_bis` and `danfishgold` are directly comparable: they all
operate on `Bytes` inputs of identical content. Other libraries (truqu,
waratuman, newlandsvalley, chelovek0v) have different input types (`String`,
`List Int`) and/or are fed payloads built independently, so their numbers are
not apples-to-apples and are kept here only for reference.


## Encoding (-> String)

Mixed (sweep over sizes 0..32):

```sh
elm-bench -f Bench.ours_enc_0to32 -f Bench.ours_bis_enc_0to32 -f Bench.danfishgold_enc_0to32 "()"
```

Small (16 bytes):

```sh
elm-bench -f Bench.ours_enc_16 -f Bench.ours_bis_enc_16 -f Bench.danfishgold_enc_16 "()"
```

Big (1024 bytes):

```sh
elm-bench -f Bench.ours_enc_1024 -f Bench.ours_bis_enc_1024 -f Bench.danfishgold_enc_1024 "()"
```

Bigger (10k bytes):

```sh
elm-bench -f Bench.ours_enc_10k -f Bench.ours_bis_enc_10k -f Bench.danfishgold_enc_10k "()"
```

Lookup-table / inlining variants (1024 bytes):

```sh
elm-bench -f Bench.ours_enc_1024 -f Bench.ours_arrchar_enc_1024 -f Bench.ours_arrstr_enc_1024 -f Bench.ours_slice_enc_1024 -f Bench.ours_inline_enc_1024 "()"
```

Lookup-table / inlining variants (10k bytes):

```sh
elm-bench -f Bench.ours_enc_10k -f Bench.ours_arrchar_enc_10k -f Bench.ours_arrstr_enc_10k -f Bench.ours_slice_enc_10k -f Bench.ours_inline_enc_10k "()"
```

Lookup-table / inlining variants (sweep 0..32):

```sh
elm-bench -f Bench.ours_enc_0to32 -f Bench.ours_arrchar_enc_0to32 -f Bench.ours_arrstr_enc_0to32 -f Bench.ours_slice_enc_0to32 -f Bench.ours_inline_enc_0to32 "()"
```


## Decoding (-> Bytes)

Small (16 bytes):

```sh
elm-bench -f Bench.ours_dec_16 -f Bench.danfishgold_dec_16 "()"
```

Big (1024 bytes):

```sh
elm-bench -f Bench.ours_dec_1024 -f Bench.danfishgold_dec_1024 "()"
```

-}

import Base64
import Base64ArrChar
import Base64ArrStr
import Base64Bis
import Base64Inline
import Base64Slice
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Chelovek0v.Base64.Decode
import Chelovek0v.Base64.Encode
import Danfishgold.Base64
import Newlandsvalley.BinaryBase64
import Truqu.Base64
import Waratuman.Base64



-- INPUT DATA


makeBytes : Int -> Bytes
makeBytes n =
    Encode.encode
        (Encode.sequence
            (List.map (\i -> Encode.unsignedInt8 (modBy 256 i)) (List.range 0 (n - 1)))
        )


makeListInt : Int -> List Int
makeListInt n =
    List.map (\i -> modBy 256 i) (List.range 0 (n - 1))


makeString : Int -> String
makeString n =
    String.fromList (List.map (\i -> Char.fromCode (modBy 128 i)) (List.range 0 (n - 1)))


bytes16 : Bytes
bytes16 =
    makeBytes 16


bytes1024 : Bytes
bytes1024 =
    makeBytes 1024


bytes10k : Bytes
bytes10k =
    makeBytes 10000


listInt16 : List Int
listInt16 =
    makeListInt 16


listInt1024 : List Int
listInt1024 =
    makeListInt 1024


string16 : String
string16 =
    makeString 16


string1024 : String
string1024 =
    makeString 1024


string10k : String
string10k =
    makeString 10000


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


{-| ours\_arrchar encode 1024 bytes.
-}
ours_arrchar_enc_1024 : () -> String
ours_arrchar_enc_1024 () =
    Base64ArrChar.fromBytes bytes1024


{-| ours\_arrchar encode 10k bytes.
-}
ours_arrchar_enc_10k : () -> String
ours_arrchar_enc_10k () =
    Base64ArrChar.fromBytes bytes10k


{-| ours\_arrstr encode 1024 bytes.
-}
ours_arrstr_enc_1024 : () -> String
ours_arrstr_enc_1024 () =
    Base64ArrStr.fromBytes bytes1024


{-| ours\_arrstr encode 10k bytes.
-}
ours_arrstr_enc_10k : () -> String
ours_arrstr_enc_10k () =
    Base64ArrStr.fromBytes bytes10k


{-| ours\_slice encode 1024 bytes.
-}
ours_slice_enc_1024 : () -> String
ours_slice_enc_1024 () =
    Base64Slice.fromBytes bytes1024


{-| ours\_slice encode 10k bytes.
-}
ours_slice_enc_10k : () -> String
ours_slice_enc_10k () =
    Base64Slice.fromBytes bytes10k


{-| ours\_inline encode 1024 bytes.
-}
ours_inline_enc_1024 : () -> String
ours_inline_enc_1024 () =
    Base64Inline.fromBytes bytes1024


{-| ours\_inline encode 10k bytes.
-}
ours_inline_enc_10k : () -> String
ours_inline_enc_10k () =
    Base64Inline.fromBytes bytes10k


{-| ours\_bis encode 16 bytes.
-}
ours_bis_enc_16 : () -> String
ours_bis_enc_16 () =
    Base64Bis.fromBytes bytes16


{-| ours\_bis encode 1024 bytes.
-}
ours_bis_enc_1024 : () -> String
ours_bis_enc_1024 () =
    Base64Bis.fromBytes bytes1024


{-| ours\_bis encode 10k bytes.
-}
ours_bis_enc_10k : () -> String
ours_bis_enc_10k () =
    Base64Bis.fromBytes bytes10k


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


{-| chelovek0v encode 16 bytes.
-}
chelovek0v_enc_16 : () -> String
chelovek0v_enc_16 () =
    Chelovek0v.Base64.Encode.encode bytes16


{-| chelovek0v encode 1024 bytes.
-}
chelovek0v_enc_1024 : () -> String
chelovek0v_enc_1024 () =
    Chelovek0v.Base64.Encode.encode bytes1024


{-| truqu encode 16 bytes.
-}
truqu_enc_16 : () -> String
truqu_enc_16 () =
    Truqu.Base64.encode string16


{-| truqu encode 1024 bytes.
-}
truqu_enc_1024 : () -> String
truqu_enc_1024 () =
    Truqu.Base64.encode string1024


{-| truqu encode 10k bytes.
-}
truqu_enc_10k : () -> String
truqu_enc_10k () =
    Truqu.Base64.encode string10k


{-| waratuman encode 16 bytes.
-}
waratuman_enc_16 : () -> String
waratuman_enc_16 () =
    Waratuman.Base64.encode listInt16
        |> Result.withDefault ""


{-| waratuman encode 1024 bytes.
-}
waratuman_enc_1024 : () -> String
waratuman_enc_1024 () =
    Waratuman.Base64.encode listInt1024
        |> Result.withDefault ""


{-| newlandsvalley encode 16 bytes.
-}
newlandsvalley_enc_16 : () -> String
newlandsvalley_enc_16 () =
    Newlandsvalley.BinaryBase64.encode listInt16


{-| newlandsvalley encode 1024 bytes.
-}
newlandsvalley_enc_1024 : () -> String
newlandsvalley_enc_1024 () =
    Newlandsvalley.BinaryBase64.encode listInt1024



-- DECODING: all return Int (byte count or list length as a uniform type)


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


{-| chelovek0v decode 16 bytes.
-}
chelovek0v_dec_16 : () -> Int
chelovek0v_dec_16 () =
    Chelovek0v.Base64.Decode.decode b64string16
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0


{-| chelovek0v decode 1024 bytes.
-}
chelovek0v_dec_1024 : () -> Int
chelovek0v_dec_1024 () =
    Chelovek0v.Base64.Decode.decode b64string1024
        |> Maybe.map Bytes.width
        |> Maybe.withDefault 0


{-| truqu decode 16 bytes.
-}
truqu_dec_16 : () -> Int
truqu_dec_16 () =
    Truqu.Base64.decode b64string16
        |> Result.map String.length
        |> Result.withDefault 0


{-| truqu decode 1024 bytes.
-}
truqu_dec_1024 : () -> Int
truqu_dec_1024 () =
    Truqu.Base64.decode b64string1024
        |> Result.map String.length
        |> Result.withDefault 0


{-| waratuman decode 16 bytes.
-}
waratuman_dec_16 : () -> Int
waratuman_dec_16 () =
    Waratuman.Base64.decode b64string16
        |> Result.map List.length
        |> Result.withDefault 0


{-| waratuman decode 1024 bytes.
-}
waratuman_dec_1024 : () -> Int
waratuman_dec_1024 () =
    Waratuman.Base64.decode b64string1024
        |> Result.map List.length
        |> Result.withDefault 0


{-| newlandsvalley decode 16 bytes.
-}
newlandsvalley_dec_16 : () -> Int
newlandsvalley_dec_16 () =
    Newlandsvalley.BinaryBase64.decode b64string16
        |> Result.map List.length
        |> Result.withDefault 0


{-| newlandsvalley decode 1024 bytes.
-}
newlandsvalley_dec_1024 : () -> Int
newlandsvalley_dec_1024 () =
    Newlandsvalley.BinaryBase64.decode b64string1024
        |> Result.map List.length
        |> Result.withDefault 0



-- ENCODING SWEEP: sizes 0 to 32


{-| ours encode all sizes 0..32.
-}
ours_enc_0to32 : () -> Int
ours_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64.fromBytes b)) 0 bytesList0to32


{-| ours\_bis encode all sizes 0..32.
-}
ours_bis_enc_0to32 : () -> Int
ours_bis_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64Bis.fromBytes b)) 0 bytesList0to32


{-| danfishgold encode all sizes 0..32.
-}
danfishgold_enc_0to32 : () -> Int
danfishgold_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Maybe.withDefault "" (Danfishgold.Base64.fromBytes b))) 0 bytesList0to32


{-| ours\_arrchar encode all sizes 0..32.
-}
ours_arrchar_enc_0to32 : () -> Int
ours_arrchar_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64ArrChar.fromBytes b)) 0 bytesList0to32


{-| ours\_arrstr encode all sizes 0..32.
-}
ours_arrstr_enc_0to32 : () -> Int
ours_arrstr_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64ArrStr.fromBytes b)) 0 bytesList0to32


{-| ours\_slice encode all sizes 0..32.
-}
ours_slice_enc_0to32 : () -> Int
ours_slice_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64Slice.fromBytes b)) 0 bytesList0to32


{-| ours\_inline encode all sizes 0..32.
-}
ours_inline_enc_0to32 : () -> Int
ours_inline_enc_0to32 () =
    List.foldl (\b acc -> acc + String.length (Base64Inline.fromBytes b)) 0 bytesList0to32
