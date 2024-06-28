module Main where

import HTTPurple
import Prelude hiding ((/))

import Accounting.Transaction (TransactionData(..))
import Data.Argonaut.Core (Json, stringify, fromString)
import Data.Argonaut.Decode (JsonDecodeError, decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..), hush, either)
import Effect.Console (log)
import Effect.Class (liftEffect)


data Route = Home 
  | Resumo 
  | Calculo String
  | Busca { q :: String }
derive instance Generic Route _

route :: RouteDuplex' Route
route = mkRoute
  { "Home": noArgs,
    "Resumo": "resumo" / noArgs,
    "Calculo": "calculo" / string segment,
    "Busca": "busca" ? {q: string}
  }

testDecoder :: JsonDecoder String Json
testDecoder = JsonDecoder fromJsonString
  where
  fromJsonString :: String -> Either String Json
  fromJsonString = jsonParser

-- testEncoder :: JsonEncoder TransactionData
-- testEncoder (TransactionData t) = "{\"status\": \"" <> t.id <> "\" }"

main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Home } = ok $ "Versao 0.2.0"
  router { route: Resumo, method: Post, body } = usingCont do
    bodyStr <- toString body 
    bodyJson <- fromJson testDecoder body
    let
      transaction :: Either JsonDecodeError TransactionData
      transaction = decodeJson bodyJson
    let transactionJson = either (\err -> fromString $ "Error: " <> show err) encodeJson transaction
    liftEffect $ log $ stringify $ transactionJson
    ok $ stringify transactionJson
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q

