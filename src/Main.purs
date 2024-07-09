module Main where

import HTTPurple
import Prelude

import Accounting.CashFlow (summarizeCashFlow)
import Accounting.FinanceSummary (financeSummary)
import Data.Argonaut.Core (stringify, stringifyWithIndent)
import Data.Argonaut.Decode (decodeJson, fromJsonString)
import Data.Argonaut.Decode.Class (class DecodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Encode.Class (class EncodeJson)
import Data.Either (Either(..))
import HTTPurple.Body (RequestBody)
import HTTPurple.Response (ResponseM)

data Route = Home 
  | Resumo
  | FluxoCaixa
  | Calculo String
  | Busca { q :: String }
derive instance Generic Route _

route :: RouteDuplex' Route
route = mkRoute {
    "Home": noArgs,
    "Resumo": gsep "resumo" noArgs,
    "FluxoCaixa": gsep "fluxo-caixa" noArgs,
    "Calculo": gsep "calculo" (string segment),
    "Busca": "busca" ? {q: string}
  }


-- Decodes body, apply f, encode back
view :: forall a b. DecodeJson a => EncodeJson b => (a -> b) -> RequestBody -> ResponseM
view f body = usingCont do
  bodyStr <- toString body
  let eitherBodyJson = fromJsonString bodyStr
  case eitherBodyJson of
    Left err -> badRequest $ show err
    Right decodedBody -> case decodeJson decodedBody of
      Left err -> badRequest $ show err
      Right input -> ok $ stringifyWithIndent 2 $ encodeJson $ f input


main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Home } = ok $ "Versao 0.3.0"
  router { route: FluxoCaixa, method: Post, body } = view summarizeCashFlow body
  router { route: FluxoCaixa } = methodNotAllowed
  -- router { route: Resumo, method: Post, body } = view financeSummary body
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q
