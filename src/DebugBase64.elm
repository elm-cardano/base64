module DebugBase64 exposing (main)

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode as Encode
import Html exposing (text)


makeBytesN : Int -> Bytes
makeBytesN n =
    Encode.encode
        (Encode.sequence
            (List.map (\i -> Encode.unsignedInt8 (modBy 256 i)) (List.range 0 (n - 1)))
        )


main =
    let
        bytes = makeBytesN 12
        b64 = Base64.fromBytes bytes
        decoded = Base64.toBytes b64
        reEncoded = decoded |> Maybe.map Base64.fromBytes
        unsafeDecoded = Base64.toBytesUnsafe b64
        unsafeReEncoded = Base64.fromBytes unsafeDecoded
    in
    text (
        "b64=" ++ b64
        ++ " | decoded_width=" ++ (decoded |> Maybe.map (Bytes.width >> String.fromInt) |> Maybe.withDefault "Nothing")
        ++ " | reEncoded=" ++ (reEncoded |> Maybe.withDefault "Nothing")
        ++ " | unsafeReEncoded=" ++ unsafeReEncoded
        ++ " | match=" ++ (if reEncoded == Just b64 then "YES" else "NO")
        ++ " | unsafeMatch=" ++ (if unsafeReEncoded == b64 then "YES" else "NO")
    )
