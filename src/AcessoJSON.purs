module AcessoJSON where

import Prelude

import Data.Argonaut.Core (Json, toArray)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:))
import Data.Argonaut.Parser (jsonParser)
import Data.Either (Either(Left, Right), either, hush)
import Data.List (List, fromFoldable, mapMaybe)
import Data.Maybe (Maybe(..), maybe)



-- Dados


-- class DecodeJson a => JSONAcesso a where
--   parseJSON :: Json -> Maybe a


type JsonDecodeError = String
newtype Moeda = Moeda Number

data Lancamento = Lancamento {
      valor :: Moeda -- Se > 0, é uma entrada, senao é uma saída
    , pago :: Boolean
    , data :: String
}

instance decodeJsonLancamento :: DecodeJson Lancamento where
  decodeJson json = do
    obj <- decodeJson json
    valor <- obj .: "valor"
    pago <- obj .: "pago"
    pure $ Lancamento { valor: Moeda valor, pago, data: "2021-01-01"}


instance decodeJsonMoeda :: DecodeJson Moeda where
  decodeJson json = Moeda <$> decodeJson json


novoLancamento :: Number -> Lancamento
novoLancamento valor = Lancamento {
      valor: Moeda valor
    , pago: true
    , data: "2021-01-01"
}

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

parseFinal :: Either JsonDecodeError Json -> List Lancamento
parseFinal (Right json) = case toArray json of
  Just arr -> parseJSONLancamentos arr
  Nothing -> (fromFoldable [])
parseFinal (Left _) = (fromFoldable [])

parseStringFinal :: String -> List Lancamento
parseStringFinal = parseFinal <$> jsonParser



parseLancamentos :: String -> Either JsonDecodeError (Array Lancamento)
parseLancamentos str = case jsonParser str of
  Left err -> Left $ "Failed to parse JSON: " <> err
  Right json -> case decodeJson json of
    Left err -> Left $ "Failed to decode Lancamento: " <> (show err)
    Right lancamentos -> Right lancamentos


-- TODO: Generalizar para tipos
parse0 :: forall a. DecodeJson a => String -> Either JsonDecodeError (Array a)
parse0 str = case jsonParser str of
  Left err -> Left $ "Erro de Sintaxe JSON: " <> err
  Right json -> case decodeJson json of
    Left err -> Left $ "Erro de Parsing JSON " <> (show err)
    Right lancamentos -> Right lancamentos
 

instance Show Moeda where
  show (Moeda m) = show m

instance Show Lancamento where
  show (Lancamento l) = "Lancamento" <> " " <> (show l.valor)

