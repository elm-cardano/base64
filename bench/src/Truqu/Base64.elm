module Truqu.Base64 exposing (encode, decode)

import Truqu.Base64.Decode as Internal
import Truqu.Base64.Encode as Internal


encode : String -> String
encode =
    Internal.encode


decode : String -> Result String String
decode =
    Internal.decode
