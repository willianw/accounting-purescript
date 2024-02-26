module Contabil where

import Prelude

import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:))
import Data.Argonaut.Encode (class EncodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Array.NonEmpty (NonEmptyArray, toArray)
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
derive instance eqLancamento :: Eq Lancamento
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
  receitaBruta (Lancamento l) = l.valor
  custos (Lancamento l) = 0.0
  descontos (Lancamento l) = 0.0
  cancelamentos (Lancamento l) = 0.0


newtype Tratamento = Tratamento {
  precoVenda :: Number,
  maoObra :: Number,
  material :: Number,
  laboratorio :: Number,
  imposto :: Number,
  desconto :: Number
  -- TODO: status e outros campos (ERP)
}
derive instance newtypeTratamento :: Newtype Tratamento _
instance Show Tratamento where
  show (Tratamento t) = "Trat." <> " " <> (show t.precoVenda)
instance decodeJsonTratamento :: DecodeJson Tratamento where
  decodeJson json = do
    obj <- decodeJson json
    pv <- obj .: "preco_venda"
    mo <- obj .: "mao_obra"
    mat <- obj .: "material"
    lab <- obj .: "laboratorio"
    imp <- obj .: "imposto"
    desc <- obj .: "desconto"
    pure $ Tratamento {
      precoVenda: pv,
      maoObra: mo,
      material: mat,
      laboratorio: lab,
      imposto: imp,
      desconto: desc
    }
instance campoContabilTratamento :: CampoContabil Tratamento where
  receitaBruta (Tratamento t) = t.precoVenda
  custos (Tratamento t) = t.maoObra + t.material + t.laboratorio + t.imposto
  descontos (Tratamento t) = t.desconto
  cancelamentos (Tratamento t) = 0.0 -- Depende do status


newtype Bem = Bem {
  valorAquisicao :: Number,
  movel :: Boolean
}
derive instance newtypeBem :: Newtype Bem _



-- TIPOS DE CÁLCULO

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


type ResumoFinanceiro = {
  entradas :: Array Entrada,
  saidas :: Array Saida,
  entradasCurtoPrazo :: Array Entrada,
  saidasCurtoPrazo :: Array Saida,
  entradasLongoPrazo :: Array Entrada,
  saidasLongoPrazo :: Array Saida,

  receitaBruta :: Number,
  descontos :: Number,
  custos :: Number,
  cancelamentos :: Number,
  jurosTaxas :: Number,
  lucro :: Number,

  fluxoCaixa :: Array FluxoCaixa,

  materialEntrada :: Number,
  materialSaida :: Number
}


resumo :: Array Lancamento -> Array Lancamento -> ResumoFinanceiro
resumo entradas saidas =
  let
    fluxo = fc entradas saidas
  in
    {
      entradas: entradas,
      saidas: saidas,
      entradasCurtoPrazo: entradas,
      saidasCurtoPrazo: saidas,
      entradasLongoPrazo: entradas,
      saidasLongoPrazo: saidas,

      receitaBruta: 0.0,
      descontos: 0.0,
      custos: 0.0,
      cancelamentos: 0.0,
      jurosTaxas: 0.0,
      lucro: 0.0,

      fluxoCaixa: fluxo,

      materialEntrada: 0.0,
      materialSaida: 0.0
    
    }

-- TODO: Adicionar curto e longo prazo