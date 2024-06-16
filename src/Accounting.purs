module Accounting where

import Prelude

import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Foldable (sum)
import Data.Generic.Rep (class Generic)
import Matematica (cost)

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
  interestRates :: Number, -- Estimated
  status :: TransactionStatus,
  way :: TransactionWay
}


type Service = { -- Or Product
  price :: Number,
  discount :: Number,

  costWorkforce :: Number,
  costMaterial :: Number,
  costLaboratory :: Number,
  costTaxes :: Number,

  status :: TransactionStatus
}


type FinanceSummaryInput = { -- TODO: CashFlow
  cashesIn :: Array Transaction,
  cashesOut :: Array Transaction,
  date :: String
}


newtype FinanceSummaryOutput = FinanceSummaryOutput {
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

instance showResumoFinanceiroOutput :: Show FinanceSummaryOutput where
  show (FinanceSummaryOutput ro) = "ResumoFinanceiroOutput { \n\t" <>
    "grossRevenue: " <> show ro.grossRevenue <> ", \n\t" <>
    "discounts: " <> show ro.discounts <> ", \n\t" <>
    "costs: " <> show ro.costs <> ", \n\t" <>
    "cancellations: " <> show ro.cancellations <> ", \n\t" <>
    "interestRates: " <> show ro.interestRates <> ", \n\t" <>
    "operatingProfit: " <> show ro.operatingProfit <> ", \n\t" <>
    "netRevenue: " <> show ro.netRevenue <> ", \n\t" <>
    "inventoryValue: " <> show ro.inventoryValue <> " \n}"


financeSummary :: FinanceSummaryInput -> FinanceSummaryOutput
financeSummary fsi = let 
    oneYearAfter = "2022-01-01" -- TODO: Implement as function of date
    cancelled = \t -> t.status == Cancelled
    notCancelled = \t -> t.status /= Cancelled
    shortTerm = \t -> t.date < oneYearAfter
    longTerm = \t -> t.date >= oneYearAfter
  in FinanceSummaryOutput {
    shortTermCashIn:  filter shortTerm fsi.cashesIn,
    shortTermCashOut: filter shortTerm fsi.cashesOut,
    longTermCashIn:   filter longTerm  fsi.cashesIn,
    longTermCashOut:  filter longTerm  fsi.cashesOut,

    grossRevenue: sum $ map (_.value) (filter notCancelled fsi.cashesIn),
    discounts: sum $ map (_.discount) (filter notCancelled fsi.cashesIn),
    costs: sum $ map (_.value) (filter notCancelled fsi.cashesOut),
    cancellations: sum $ map (_.value) (filter cancelled fsi.cashesIn),
    interestRates: sum $ map (_.discount) (filter notCancelled fsi.cashesIn),
    operatingProfit: 0.0,
    netRevenue: 0.0,
    --   fluxoCaixa :: Array FluxoCaixa,

    inventoryValue: 0.0 -- Valor R$ do estoque (atual)
  }


transactionsInTest :: Array Transaction
transactionsInTest = [
  {id: "", date: "2021-01-01", value: 100.0, discount: 0.2, interestRates: 0.1, status: Paid,      way: CashIn},
  {id: "", date: "2021-01-02", value: 200.0, discount: 0.2, interestRates: 0.1, status: Paid,      way: CashIn},
  {id: "", date: "2021-01-03", value: 300.0, discount: 0.2, interestRates: 0.1, status: Cancelled, way: CashIn},
  {id: "", date: "2021-01-04", value: 400.0, discount: 0.2, interestRates: 0.0, status: Paid,      way: CashIn}
]

transactionsOutTest :: Array Transaction
transactionsOutTest = [
  {id: "", date: "2021-01-01", value: 10.0, discount: 0.3, interestRates: 0.7, status: Paid, way: CashOut},
  {id: "", date: "2021-01-02", value: 20.0, discount: 0.4, interestRates: 0.8, status: Paid, way: CashOut},
  {id: "", date: "2021-01-03", value: 30.0, discount: 0.5, interestRates: 0.9, status: Paid, way: CashOut},
  {id: "", date: "2021-01-04", value: 40.0, discount: 0.6, interestRates: 1.0, status: Paid, way: CashOut}
]

cashesInTest :: Array Transaction
cashesInTest = transactionsInTest

cashesOutTest :: Array Transaction
cashesOutTest = transactionsOutTest

financeSummaryTest :: FinanceSummaryOutput
financeSummaryTest = financeSummary {
  date: "2021-01-01",
  cashesIn: cashesInTest,
  cashesOut: cashesOutTest
}