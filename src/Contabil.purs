module Contabil where

import Prelude

import Data.Ord (comparing)
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Array.NonEmpty (NonEmptyArray, toArray)
import Data.Foldable (sum)
import Data.Newtype (class Newtype, wrap, unwrap)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Maybe (Maybe)
import Data.Show (class Show, show)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Record (get)

newtype Lancamento = Lancamento {
  valor :: Number,
  data :: String
  }
derive instance newtypeLancamento :: Newtype Lancamento _

type Entrada = Lancamento
type Saida = Lancamento --  & { grupoPlano :: Maybe GrupoPlano }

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

-- type FinanceiroSummary = {
--   entradas :: List Entrada,
--   saidas :: List Saida,
--   orcamentos :: List Orcamento,
--   materiaisEntrada :: List EntradaMaterial,
--   materiaisSaida :: List SaidaMasterial,
--   bens :: List Bem }

type FluxoCaixa = {
  data :: String,
  saldo :: Number,
  acumulado :: Number
}

-- Fluxo de Caixa
fc :: Array Lancamento -> Array FluxoCaixa
fc lancamentos =
  let
    lancamentos_records = map unwrap lancamentos
    agrupados = groupAllBy (comparing _.data) lancamentos_records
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



-- Test example
ls :: Array Lancamento
ls = Lancamento <$> [
  {valor: 300.00, data: "2022-01-02"},
  {valor: 150.00, data: "2022-01-01"},
  {valor: 200.00, data: "2022-01-02"},
  {valor: 100.00, data: "2022-01-02"}
]
