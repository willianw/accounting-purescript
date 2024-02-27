module Views where

import Prelude
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import HTTPurple

import Contabil


resumoView :: String -> String
resumoView body = do
  "kkk"