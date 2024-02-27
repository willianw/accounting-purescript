module Main where

import Prelude hiding ((/))
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..), hush)
import Effect (Effect)
import Effect.Aff (launchAff_)
import HTTPurple

import Views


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

main :: ServerM
main =
  serve { port: 8080 } { route, router }
  where
  router { route: Home } = ok $ "Versao 0.2.0"
  router { route: Resumo, method: Post, body } = toString body >>= ok
  router { route: Resumo } = methodNotAllowed
  router { route: Calculo c } = ok $ "Calculo: " <> c
  router { route: Busca { q } } = ok $ "Busca: " <> q
  
 