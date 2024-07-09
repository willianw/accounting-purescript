module Main where

import HTTPurple
import Prelude hiding ((/))

import Accounting.CashFlow (CashFlowRecord(..), CashFlowSummary, summarizeCashFlow)
import Accounting.Transaction (TransactionData(..))
import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (Json, stringify, fromString)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError, decodeJson)
import Data.Argonaut.Decode.Class (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Argonaut.Encode.Class (class EncodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..), hush, either)
import Data.Map (Map)
import Effect.Class (liftEffect)
import Effect.Console (log)
import HTTPurple.Body (RequestBody)
import HTTPurple.Response (ResponseM)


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

mainDecoder :: JsonDecoder String Json
mainDecoder = JsonDecoder fromJsonString
  where
  fromJsonString :: String -> Either String Json
  fromJsonString = jsonParser


view :: RequestBody -> ResponseM
view body = usingCont do
  bodyStr <- toString body
  eitherBodyJson <- fromJson mainDecoder body
  let cashFlowArrayEither = decodeJson eitherBodyJson
  case cashFlowArrayEither of
    Left err -> badRequest $ show err
    Right cashFlowArray -> ok $ stringify $ encodeJson $ summarizeCashFlow cashFlowArray


main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Home } = ok $ "Versao 0.3.0"
  router { route: Resumo, method: Post, body } = view body
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q
