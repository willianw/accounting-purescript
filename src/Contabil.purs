module Contabil where

import Prelude

import Data.Array (filter, head, groupBy, (:))
import Data.Array.NonEmpty (NonEmptyArray, toArray)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Maybe (Maybe)
import Data.Show (class Show, show)
import Effect (Effect)
import Effect.Console (log)
import Record (get)

data Lancamente = NovoLancamento {
  valor :: Number,
  data :: String
}

  
eqData ∷ Lancamente -> Lancamente -> Boolean
eqData (NovoLancamento a) (NovoLancamento b) = a.data == b.data

instance showLancamente :: Show Lancamente where
  show (NovoLancamento {valor: v, data: d}) = "Lancamento " <> d <> " " <> show v

getData :: Lancamente -> String
getData (NovoLancamento {data: d}) = d

getValor :: Lancamente -> Number
getValor (NovoLancamento {valor: v}) = v

obtainDataFromGroup :: NonEmptyArray Lancamente -> String
obtainDataFromGroup g = case head (toArray g) of
  Just l -> getData l
  Nothing -> ""

obtainValorFromGroup :: NonEmptyArray Lancamente -> Number
obtainValorFromGroup g = sum (map getValor g)

getGroup :: (NonEmptyArray Lancamente) -> Lancamente
getGroup g = NovoLancamento {
  data: obtainDataFromGroup g,
  valor: (sum (map getValor g))
}

-- Fluxo de Caixa
fc :: Array Lancamente -> Array Lancamente
fc ls =
  let
    grouped = gb ls
    summed = getGroup <$> grouped
  in
    summed

gb :: Array Lancamente -> Array (NonEmptyArray Lancamente)
gb ls = groupBy eqData ls


-- Test example
ls :: Array Lancamente
ls = [
  NovoLancamento {valor: 150.00, data: "2022-01-01"},
  NovoLancamento {valor: 300.00, data: "2022-01-02"},
  NovoLancamento {valor: 200.00, data: "2022-01-02"},
  NovoLancamento {valor: 100.00, data: "2022-01-02"}
]

-- testResult :: Array Lancamente
-- testResult = groupedSum testLancamentes


-- Output: [{ data: "2022-01-01", valor: 300.0 }, { data: "2022-01-02", valor: 700.0 }]
