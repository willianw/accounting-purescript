module Main where

import HTTPurple
import Prelude hiding ((/))

import Accounting.CashFlow (CashFlowRecord(..), CashFlowSummary, summarizeCashFlow)
import Accounting.Transaction (TransactionData(..))
import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (Json, stringify, fromString)
import Data.Argonaut.Decode (JsonDecodeError, decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..), hush, either)
import Data.Map (Map)
import Effect.Class (liftEffect)
import Effect.Console (log)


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
  router { route: Home } = ok $ "Versao 0.3.0"
  router { route: Resumo, method: Post, body } = usingCont do
    bodyStr <- toString body 
    bodyJson <- fromJson testDecoder body
    let 
      cashFlowArrayEither = decodeJson bodyJson
      errJson = \err -> fromString $ "Error: " <> show err
      returnJson = case cashFlowArrayEither of
        Left err -> errJson err
        Right cashFlowArray -> encodeJson $ summarizeCashFlow cashFlowArray
    liftEffect $ log $ stringify returnJson
    ok $ stringify returnJson
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q

