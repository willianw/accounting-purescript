module Contabil where

import Prelude
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Array.NonEmpty (NonEmptyArray, toArray)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:))
import Data.Argonaut.Encode (class EncodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Maybe (Maybe)
import Data.Newtype (class Newtype, wrap, unwrap)
import Data.Ord (comparing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Record (get)


class CampoContabil a where
  receitaBruta :: a -> Number
  custos :: a -> Number
  descontos :: a -> Number
  cancelamentos :: a -> Number


newtype Lancamento = Lancamento {
  valor :: Number,
  data :: String,
  pago :: Boolean
}
type Entrada = Lancamento
type Saida = Lancamento --  & { grupoPlano :: Maybe GrupoPlano }
derive instance newtypeLancamento :: Newtype Lancamento _
instance Show Lancamento where
  show (Lancamento l) = "Lanç." <> " " <> (show l.valor)
instance decodeJsonLancamento :: DecodeJson Lancamento where
  decodeJson json = do
    obj <- decodeJson json
    valor <- obj .: "valor"
    pago <- obj .: "pago"
    pure $ Lancamento { valor: valor, pago, data: "2021-01-01"}
instance campoContabilLancamento :: CampoContabil Lancamento where
  receitaBruta (Lancamento l) = case l.pago of
    true -> l.valor
    false -> 0.0
  custos (Lancamento l) = 0.0
  descontos (Lancamento l) = 0.0
  cancelamentos (Lancamento l) = 0.0


newtype Tratamento = Tratamento {
  maoObra :: Number,
  material :: Number,
  laboratorio :: Number,
  imposto :: Number,
  desconto :: Number
}
derive instance newtypeTratamento :: Newtype Tratamento _


newtype Bem = Bem {
  valorAquisicao :: Number,
  movel :: Boolean
}
derive instance newtypeBem :: Newtype Bem _


type FluxoCaixa = {
  data :: String,
  saldo :: Number,
  acumulado :: Number
}

-- Fluxo de Caixa
fc :: Array Lancamento -> Array Lancamento -> Array FluxoCaixa
fc entradas saidas =
  let
    entradasL = map (\(Lancamento l) -> l) entradas
    saidasL = map (\(Lancamento l) -> l{valor = -l.valor}) saidas
    lancamentosRecords = entradasL <> saidasL
    agrupados = groupAllBy (comparing _.data) lancamentosRecords
    groupDate g = {
      data: fromMaybe "" (head (map _.data g)),
      saldo: (sum (map _.valor g)),
      acumulado: 0.0
    }
    saldos = (groupDate <<< toArray) <$> agrupados
    saldosValores = map _.saldo saldos
    parciaisAcumulados = scanl (+) 0.0 saldosValores
    zipAcumulados = zip saldos parciaisAcumulados
    adicionarAcumulado (Tuple s p) = s{acumulado = p}
    parciais = map adicionarAcumulado zipAcumulados
  in
    parciais


