module Accounting where

import Prelude

import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Foldable (sum)

type Value = Number -- | Value Number | Percent Number
--   deriving (Generic, Show)
type Percent = Number
--   deriving (Generic, Show)


class Accounting a where
  revenue :: a -> Value
  profit :: a -> Value -- Raw profit
  markup :: a -> Percent
  sellPrice :: a -> Value

data TransactionStatus = Unpaid | Paid | Cancelled
derive instance eqTransactionStatus :: Eq TransactionStatus
-- derive instance ordTransactionStatus :: Ord TransactionStatus
-- derive instance showTransactionStatus :: Show TransactionStatus

data TransactionWay = CashIn | CashOut
derive instance eqTransactionWay :: Eq TransactionWay


type Transaction = {
  id :: String,
  date :: String,
  value :: Number,
  discount :: Number,
  status :: TransactionStatus,
  way :: TransactionWay
}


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
  shortTermCashIn:  filter (\t -> t.date <  oneYearAfter) cashesIn,
  shortTermCashOut: filter (\t -> t.date <  oneYearAfter) cashesOut,
  longTermCashIn:   filter (\t -> t.date >= oneYearAfter) cashesIn,
  longTermCashOut:  filter (\t -> t.date >= oneYearAfter) cashesOut,

  grossRevenue: sum $ map (_.value) (filter (\t -> t.status /= Cancelled) cashesIn),
  discounts: sum $ map (_.discount) (filter (\t -> t.status /= Cancelled) cashesIn),
  costs: sum $ map (_.value) (filter (\t -> t.status /= Cancelled) cashesOut),
  cancellations: sum $ map (_.value) (filter (\t -> t.status == Cancelled) cashesIn),
  interestRates: 0.0,
  operatingProfit: 0.0,
  netRevenue: 0.0,
  --   fluxoCaixa :: Array FluxoCaixa,

  inventoryValue: 0.0 -- Valor R$ do estoque (atual)
  }


transactionsInTest :: Array Transaction
transactionsInTest = [
  {id: "", date: "2021-01-01", value: 100.0, discount: 0.0, status: Paid, way: CashIn},
  {id: "", date: "2021-01-02", value: 200.0, discount: 0.0, status: Paid, way: CashIn},
  {id: "", date: "2021-01-03", value: 300.0, discount: 0.0, status: Paid, way: CashIn},
  {id: "", date: "2021-01-04", value: 400.0, discount: 0.0, status: Paid, way: CashIn}
]

transactionsOutTest :: Array Transaction
transactionsOutTest = [
  {id: "", date: "2021-01-01", value: 10.0, discount: 0.0, status: Paid, way: CashOut},
  {id: "", date: "2021-01-02", value: 20.0, discount: 0.0, status: Paid, way: CashOut},
  {id: "", date: "2021-01-03", value: 30.0, discount: 0.0, status: Paid, way: CashOut},
  {id: "", date: "2021-01-04", value: 40.0, discount: 0.0, status: Paid, way: CashOut}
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