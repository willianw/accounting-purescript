module Main where

import HTTPurple
import Prelude hiding ((/))
import Views

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(..), hush)
import Effect (Effect)
import Effect.Aff (launchAff_)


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

testEncoder :: JsonEncoder { status :: String }
testEncoder = JsonEncoder $ \{ status } -> "{\"status\": \"" <> status <> "\" }"

main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Home } = ok $ "Versao 0.2.0"
  router { route: Resumo, method: Post, body } = usingCont do
      jsonRequest <- fromJson testDecoder body -- parse the json input
      input <- fromValidated resumoSerializer jsonRequest -- validate the input data
      -- output <- lift $ doSomethingAndReturnAff input -- do your business logic
      ok $ toJson testEncoder input -- return output as json
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q

