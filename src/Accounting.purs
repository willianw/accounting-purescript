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


data Transaction = CashIn String Number | CashOut String Number


transactionDate :: Transaction -> String
transactionDate (CashIn d _) = d
transactionDate (CashOut d _) = d

transactionValue :: Transaction -> Number
transactionValue (CashIn _ v) = v
transactionValue (CashOut _ v) = v


type ResumoFinanceiroInput = {
  cashesIn :: Array Transaction,
  cashesOut :: Array Transaction,
  date :: String
}


type ResumoFinanceiroOutput = {
  shortTermCashIn :: Array Transaction,
  shortTermCashOut :: Array Transaction,
  longTermCashIn :: Array Transaction,
  longTermCashOut :: Array Transaction,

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
  shortTermCashIn:  filter (\t -> transactionDate t <  date) cashesIn,
  shortTermCashOut: filter (\t -> transactionDate t <  date) cashesOut,
  longTermCashIn:   filter (\t -> transactionDate t >= date) cashesIn,
  longTermCashOut:  filter (\t -> transactionDate t >= date) cashesOut,

  grossRevenue: sum $ map (\t -> transactionValue t) cashesIn,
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
  CashIn "2021-01-01" 100.0,
  CashIn "2021-01-02" 200.0,
  CashIn "2021-01-03" 300.0,
  CashIn "2021-01-04" 400.0
]

transactionsOutTest :: Array Transaction
transactionsOutTest = [
  CashOut "2021-01-01" 100.0,
  CashOut "2021-01-02" 200.0,
  CashOut "2021-01-03" 300.0,
  CashOut "2021-01-04" 400.0
]

cashesInTest :: Array Transaction
cashesInTest = transactionsInTest

cashesOutTest :: Array Transaction
cashesOutTest = transactionsOutTest

resumoFinanceiroTest :: ResumoFinanceiroOutput
resumoFinanceiroTest = resumoFinanceiro {
  date: "2021-01-01",
  cashesIn: cashesInTest,
  cashesOut: cashesOutTest
}