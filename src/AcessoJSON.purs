module AcessoJSON where

import Prelude

import Data.Argonaut.Core (Json, toArray)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:))
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(Left, Right), either, hush)
import Data.List (List, fromFoldable, mapMaybe)
import Data.Maybe (Maybe(..), maybe)

import Contabil(
  Lancamento(..)
)

type JsonDecodeError = String

-- TODO: Generalizar para tipos
parse :: forall a. DecodeJson a => String -> Either JsonDecodeError (Array a)
parse str = case jsonParser str of
  Left err -> Left $ "Erro de Sintaxe JSON: " <> err
  Right json -> case decodeJson json of
    Left err -> Left $ "Erro de Parsing JSON " <> (show err)
    Right lancamentos -> Right lancamentos

