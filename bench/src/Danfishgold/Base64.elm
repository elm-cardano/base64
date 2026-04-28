module Danfishgold.Base64 exposing (fromBytes, toBytes)

import Bytes exposing (Bytes)
import Bytes.Decode
import Bytes.Encode
import Danfishgold.Decode
import Danfishgold.Encode


fromBytes : Bytes -> Maybe String
fromBytes =
    Danfishgold.Decode.fromBytes


toBytes : String -> Maybe Bytes
toBytes =
    Danfishgold.Encode.toBytes
