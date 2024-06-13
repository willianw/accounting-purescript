module Views where

import Contabil
import HTTPurple
import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:), (.:?))
import Data.Argonaut.Decode.Error (JsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))



-- resumoSerializer :: Json -> Either JsonDecodeError ResumoFinanceiroEntrada
-- resumoSerializer jsonData = do
--     json <- decodeJson jsonData
--     entradas <- json .: "entradas"
--     saidas <- json .: "saidas"
--     tratamentos <- json .: "tratamentos"
--     pure $ ResumoFinanceiroEntrada entradas saidas tratamentos




resumoView :: Json -> { status :: String }
resumoView json = {status: "1"}