module Contabil where

import Prelude

import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:), (.:?))
import Data.Argonaut.Encode (class EncodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Array.NonEmpty (NonEmptyArray, toArray)
import Data.Date (Date, canonicalDate, day, exactDate, month, year)
import Data.Either (fromRight)
import Data.Enum (succ)
import Data.Foldable (sum)
import Data.Formatter.DateTime (Formatter, parseFormatString, unformat, format)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Maybe (Maybe)
import Data.Newtype (class Newtype, wrap, unwrap)
import Data.Ord (comparing)
import Data.Profunctor (dimap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.AVar (status)
import Effect.Console (log)
import Effect.Now (nowDate, nowTime)
import Partial.Unsafe (unsafePartial)
import Record (get)


class CampoContabil a where
  receitaBruta :: a -> Number
  custos :: a -> Number
  descontos :: a -> Number
  cancelamentos :: a -> Number
  jurosTaxas :: a -> Number


newtype Lancamento = Lancamento {
  valor :: Number,
  data :: String,
  pago :: Boolean,
  jurosTaxas :: Number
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
    data_criacao <- obj .: "data"
    jurosTaxas <- obj .:? "juros_taxas" >>= pure <<< fromMaybe 0.0
    pure $ Lancamento { 
      valor: valor,
      pago: pago,
      data: data_criacao,
      jurosTaxas: jurosTaxas
    }
instance campoContabilLancamento :: CampoContabil Lancamento where
  receitaBruta (Lancamento l) = l.valor
  custos (Lancamento l) = 0.0
  descontos (Lancamento l) = 0.0
  cancelamentos (Lancamento l) = 0.0
  jurosTaxas (Lancamento l) = l.jurosTaxas


newtype Tratamento = Tratamento {
  precoVenda :: Number,
  maoObra :: Number,
  material :: Number,
  laboratorio :: Number,
  imposto :: Number,
  desconto :: Number,
  status :: String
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
      desconto: desc,
      status: ""
    }
instance campoContabilTratamento :: CampoContabil Tratamento where
  receitaBruta (Tratamento t) = t.precoVenda
  custos (Tratamento t) = t.maoObra + t.material + t.laboratorio + t.imposto
  descontos (Tratamento t) = t.desconto
  cancelamentos (Tratamento t) = 0.0 -- Depende do status
  jurosTaxas (Tratamento t) = 0.0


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
  lucroOperacional :: Number,
  receitaLiquida :: Number,

  fluxoCaixa :: Array FluxoCaixa,

  materialEntrada :: Number,
  materialSaida :: Number
}


-- umAnoApos :: Effect Date
-- umAnoApos = do
--   hoje <- nowDate
--   proximoAno <- succ (year hoje)
--   mes <- month hoje
--   dia <- day hoje
--   longoPrazo <- canonicalDate proximoAno mes dia
--   pure longoPrazo


resumo :: Array Lancamento -> Array Lancamento -> Array Tratamento -> ResumoFinanceiro
resumo entradas saidas tratamentos =
  let
    fluxo = fc entradas saidas
    lo c = receitaBruta c - custos c - descontos c - cancelamentos c
    lo_total = sum (map lo tratamentos)
    juros_taxas_total = sum (map jurosTaxas saidas)
  in
    {
      entradas: entradas,
      saidas: saidas,
      entradasCurtoPrazo: entradas,
      saidasCurtoPrazo: saidas,
      entradasLongoPrazo: entradas,
      saidasLongoPrazo: saidas,

      receitaBruta: sum (map receitaBruta tratamentos),
      descontos: sum (map descontos tratamentos),
      custos: sum (map custos tratamentos),
      cancelamentos: sum (map cancelamentos tratamentos),
      
      jurosTaxas: juros_taxas_total,
      lucroOperacional: lo_total,
      receitaLiquida: lo_total - juros_taxas_total,


      fluxoCaixa: fluxo,

      materialEntrada: 0.0,
      materialSaida: 0.0
    
    }

{- TODO:
  - Adicionar curto e longo prazo
  - Adicionar estoque
-}