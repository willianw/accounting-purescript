module Accounting.Utils where

import Prelude
import Data.Maybe
import Data.Int (fromString, rem, round, toNumber)
import Data.String (Pattern(..), joinWith, split)
import Data.Array (filter, replicate, snoc, (..))
import Data.Foldable (sum, all)
import Data.Number (nan)



type Value = Number

-- | Converte um decimal para um formato de 2 casas
-- | ```purs
-- | > roundMoney 1.2345
-- | 1.23
-- | ```
roundMoney :: Number -> Number
roundMoney n = toNumber (round (n * 100.0)) / 100.0

-- | Calcula o lucro liquido com base no preço de venda e no custo total
-- | ```purs
-- | > profit 20.0 16.0
-- | 4.0
-- | ```
profit :: Value -> Value -> Value
profit price cost = price - cost

-- | Calcula o lucro liquido com base no preço de venda e no custo total
-- | ```purs
-- | > profit 20.0 16.0
-- | 4.0
-- | ```
sellPrice :: Value -> Value -> Value
sellPrice cost markup = cost * (1.0 + markup)


-- | Divide um valor total em parcelas iguais, resolvendo dizimas de centavos
-- | ```purs
-- | > split 100.0 3
-- | [33.33, 33.33, 33.34]
splitInstallment :: Value -> Int -> Array Value
splitInstallment total n = 
  let 
    regularSplits = roundMoney (total / toNumber n)
    remainder = total - (regularSplits * toNumber n)
    initialArray = replicate (n - 1) regularSplits
  in
    snoc initialArray (regularSplits + remainder)

splitInstallmentTest :: Array Value
splitInstallmentTest = splitInstallment 100.0 3


profitMargin :: Value -> Value -> Value
profitMargin price cost = (profit price cost) / cost

profitMarginTest ∷ Number
profitMarginTest = profitMargin 20.0 16.0


sumMapFilters :: forall a b. Semiring b => (a -> b) -> Array (a -> Boolean) -> Array a -> b
sumMapFilters objValue criterias array = sum $ map objValue filteredCriteria
  where filteredCriteria = filter (\item -> all (\f -> f item) criterias) array

safeDiv :: Number -> Number -> Number
safeDiv a b = if b == 0.0 then nan else a / b

infixl 7 safeDiv as /*


-- | Adiciona um ano a uma data no formato "YYYY-MM-DD"
-- | Caso não seja uma data válida retorna a string original
-- | ```purescript
-- | > oneYearAfterDate "2021-01-01"
-- | "2022-01-01"
-- | ```
oneYearAfterDate :: String -> String
oneYearAfterDate dateStr =
  let
    parts = split (Pattern "-") dateStr
  in
    case parts of
      [y, m, d] -> 
        case (fromString y) of
          Just year -> joinWith "-" [show (year + 1), m, d]
          Nothing -> dateStr
      _ -> dateStr

oneYearAfterDateTest :: String
oneYearAfterDateTest = oneYearAfterDate "2021-01-01"

