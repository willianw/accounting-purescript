module Utils where

import Data.Array
import Data.Maybe
import Prelude

import Data.Int (fromString, rem, round, toNumber)
import Data.Maybe (Maybe(..))
import Data.Either (Either(..))
import Data.String (Pattern(..), joinWith, split)
import Data.Date (adjust, Year)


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


filterCriterias :: forall t. Array (t -> Boolean) -> Array t -> Array t
filterCriterias funcs values =
  filter (\value -> all (\func -> func value) funcs) values

a :: Int -> Int
a = \x -> rem x 2

b ∷ Int → Int
b = \x -> rem x 3

filterCriteriasTest :: Array Int
filterCriteriasTest = filterCriterias [ (\x -> a x == 0), (\x -> b x == 0) ] (1..50)

-- filterView :: Array Int
-- filterView = map a []


-- # Date Utils
oneYearAfter :: String -> String
oneYearAfter dateStr =
  let
    parts = split (Pattern "-") dateStr
  in
    case (map fromString parts) of
      [Just year, Just month, Just day] -> joinWith "-" [show (year + 1), show month, show day]
      _ -> dateStr


oneYearAfter :: String -> String
oneYearAfter dateStr =
  let
    parsedDate = fromString dateStr
  in
    case parsedDate of
      Right date -> 
        let
          incrementedDate = adjust (Year toEnum 1) date
        in
          format "YYYY-MM-DD" incrementedDate
      Left _ -> dateStr
