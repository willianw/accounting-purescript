module Views where

import Contabil
import HTTPurple
import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))



type ResumoRequest = { name :: String }

resumoSerializer :: Json -> Either String { status :: String }
resumoSerializer json = Right $ resumoView json

resumoView :: Json -> { status :: String }
resumoView json = {status: "1"}