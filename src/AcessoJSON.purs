module AcessoJSON where

import Prelude

import Data.Argonaut.Core (Json, toArray)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:))
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(Left, Right))
import Data.List (List, fromFoldable, mapMaybe)
import Data.Maybe (Maybe(..))



-- Dados


newtype Moeda = Moeda Number

data Lancamento = Lancamento {
      valor :: Moeda -- Se > 0, é uma entrada, senao é uma saída
    , pago :: Boolean
    , data :: String
}

novoLancamento :: Number -> Lancamento
novoLancamento valor = Lancamento {
      valor: Moeda valor
    , pago: true
    , data: "2021-01-01"
}

instance decodeJsonLancamento :: DecodeJson Lancamento where
  decodeJson json = do
    obj <- decodeJson json
    valor <- obj .: "valor"
    pago <- obj .: "pago"
    pure $ Lancamento { valor: Moeda valor, pago, data: "2021-01-01"}


instance decodeJsonMoeda :: DecodeJson Moeda where
  decodeJson json = Moeda <$> decodeJson json

type JsonDecodeError = String

-- TODO: Convert to -> Lancamento
parseLancamento :: String -> Either JsonDecodeError Lancamento
parseLancamento str = case jsonParser str of
  Right json -> case decodeJson json of
    Right l -> Right l
    Left err -> Left $ "Decode error: " <> show err
  Left err -> Left $ "Parse error: " <> show err

parseJSONLancamento :: Json -> Maybe Lancamento
parseJSONLancamento json = case decodeJson json of
    Right l -> Just l
    Left _ -> Nothing



parseJSONLancamentos :: Array Json -> List Lancamento
parseJSONLancamentos json = mapMaybe parseJSONLancamento (fromFoldable json)

parseJSONList :: String -> Maybe Json
parseJSONList str = case jsonParser str of
    Right json -> Just json
    Left _ -> Nothing

parseFinal :: Maybe Json -> List Lancamento
parseFinal (Just json) = case toArray json of
  Just arr -> parseJSONLancamentos arr
  Nothing -> (fromFoldable [])
parseFinal Nothing = (fromFoldable [])

parseStringFinal :: String -> List Lancamento
parseStringFinal = parseFinal <$> parseJSONList



instance Show Moeda where
  show (Moeda m) = show m

instance Show Lancamento where
  show (Lancamento l) = "Lancamento" <> " " <> (show l.valor)

newtype Lancamentos = List Lancamento

instance showListLancamento :: Show Lancamentos where
  show list = show $ list

