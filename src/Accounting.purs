module Accounting where

import Prelude

import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)

type Value = Number -- | Value Number | Percent Number
--   deriving (Generic, Show)
type Percent = Number
--   deriving (Generic, Show)


class Accounting a where
  revenue :: a -> Value
  profit :: a -> Value -- Raw profit
  markup :: a -> Percent
  sellPrice :: a -> Value


data Transaction = Transaction String Number
data CashIn = CashIn Transaction
data CashOut = CashOut Transaction


value :: Transaction -> Value
value (Transaction _ v) = v



data Sale = Sale CashIn CashOut


type ResumoFinanceiroInput = {
  cashesIn :: Array CashIn,
  cashesOut :: Array CashOut,
  date :: String
}


type ResumoFinanceiroOutput = {
  shortTermCashIn :: Array CashIn,
  shortTermCashOut :: Array CashOut,
  longTermCashIn :: Array CashIn,
  longTermCashOut :: Array CashOut,

  grossRevenue :: Number,
  discounts :: Number,
  costs :: Number,
  cancellations :: Number,
  interestRates :: Number,
  operatingProfit :: Number,
  netRevenue :: Number,

  -- cashFlow :: Array CashFlow,

  inventoryValue :: Number -- Value in R$ of the current inventory

}


resumoFinanceiro :: ResumoFinanceiroInput -> ResumoFinanceiroOutput
resumoFinanceiro {
  cashesIn: cashesIn,
  cashesOut: cashesOut,
  date: date
  } = let oneYearAfter = "2022-01-01" -- TODO: Implement as function of date
      
  in {
  shortTermCashIn: filter (\c -> cashBeforeDate c date) cashesIn,
  -- shortTermCashIn: [CashIn $ Transaction "Entrada curto prazo" 1000.0],
  shortTermCashOut: [CashOut $ Transaction "Saida curto prazo" 100.0],
  longTermCashIn: [],
  longTermCashOut: [],
  grossRevenue: 0.0,
  discounts: 0.0,
  costs: 0.0,
  cancellations: 0.0,
  interestRates: 0.0,
  operatingProfit: 0.0,
  netRevenue: 0.0,

  --   fluxoCaixa :: Array FluxoCaixa,

  inventoryValue: 0.0 -- Valor R$ do estoque (atual)
}


transactionsInTest :: Array Transaction
transactionsInTest = [
  Transaction "2021-01-01" 100.0,
  Transaction "2021-01-02" 200.0,
  Transaction "2021-01-03" 300.0,
  Transaction "2021-01-04" 400.0
]

transactionsOutTest :: Array Transaction
transactionsOutTest = [
  Transaction "2021-01-01" 100.0,
  Transaction "2021-01-02" 200.0,
  Transaction "2021-01-03" 300.0,
  Transaction "2021-01-04" 400.0
]

cashesInTest :: Array CashIn
cashesInTest = map CashIn $ transactionsInTest

cashesOutTest :: Array CashOut
cashesOutTest = map CashOut $ transactionsOutTest

resumoFinanceiroTest :: ResumoFinanceiroOutput
resumoFinanceiroTest = resumoFinanceiro {
  date: "2021-01-01",
  cashesIn: cashesInTest,
  cashesOut: cashesOutTest
}