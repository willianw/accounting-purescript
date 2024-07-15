module Accounting.FinanceSummary where

import Accounting.CashFlow
import Accounting.Transaction
import Accounting.Values
import Accounting.Utils
import Prelude

import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (fromString, jsonEmptyObject)
import Data.Argonaut.Encode (class EncodeJson, encodeJson, (:=), (~>))
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Foldable (sum, all)
import Data.Functor (map)
import Data.Generic.Rep (class Generic)
import Data.Map (Map, empty, insert, lookup)
import Data.Maybe (Maybe(..), fromMaybe)


type Service = { -- Or Product
  price :: Number,
  discount :: Number,

  costWorkforce :: Number,
  costMaterial :: Number,
  costLaboratory :: Number,
  costTaxes :: Number,

  status :: TransactionStatus
}

type Material = {
  value :: Number
}

type Asset = {
  value :: Number
}


type FinanceSummaryInput = { -- TODO: CashFlow
  date :: String,
  cashesIn :: Array Transaction,
  cashesOut :: Array Transaction,
  services :: Array Service,
  inventory :: Array Material,
  assets :: Array Asset
}


newtype FinanceSummaryOutput = FinanceSummaryOutput {
  shortTermCashIn :: Array Transaction,
  shortTermCashOut :: Array Transaction,
  longTermCashIn :: Array Transaction,
  longTermCashOut :: Array Transaction,

  cashFlow :: CashFlowOutput,
  grossRevenue :: Number,
  discounts :: Number,
  costs :: Number,
  cancellations :: Number,
  interestRates :: Number,
  operatingProfit :: Number,
  defaultRate :: Number,
  netRevenue :: Number,
  receivables :: Number,
  availableBalance :: Number,
  inventoryValue :: Number,
  currentAssets :: Number,
  fixedAssets :: Number,
  currentLiabilities :: Number,
  fixedLiabilities :: Number,
  assets :: Number,
  liabilities :: Number,
  equity :: Number,
  workingCapital :: Number,
  debtRate :: Number,
  indebtedness :: Number,
  immediateLiquidity :: Number,
  currentLiquidity :: Number,
  generalLiquidity :: Number
}

instance encodeJsonFinanceSummaryOutput :: EncodeJson FinanceSummaryOutput where
  encodeJson (FinanceSummaryOutput r) = encodeJson r


financeSummary :: FinanceSummaryInput -> FinanceSummaryOutput
financeSummary fsi = let 
    oneYearAfter = oneYearAfterDate fsi.date
    shortTerm = \t -> t.date < oneYearAfter && t.date >= fsi.date
    longTerm = \t -> t.date >= oneYearAfter
    past = \t -> t.date < fsi.date

    cancelled = \t -> t.status == Cancelled
    notCancelled = \t -> t.status /= Cancelled
    paid = \t -> t.status == Paid
    unpaid = \t -> t.status == Unpaid

    cashesInOut = filter paid (fsi.cashesIn <> fsi.cashesOut)
    cashFlow = summarizeCashFlow $ map fromTransaction cashesInOut
    grossRevenue = sumMapFilters _.value [notCancelled] fsi.cashesIn
    discounts = sumMapFilters _.discount [notCancelled] fsi.cashesIn
    costs = sumMapFilters _.value [notCancelled] fsi.cashesOut
    cancellations = sumMapFilters _.value [cancelled] fsi.cashesIn
    interestRates = sumMapFilters _.interestRates [notCancelled] fsi.cashesOut
    operatingProfit = grossRevenue - discounts - costs - cancellations
    netRevenue = operatingProfit - interestRates

    receivables = sumMapFilters _.value [notCancelled, past] fsi.cashesIn
    nonreceived = sumMapFilters _.value [unpaid, past] fsi.cashesIn
    defaultRate = nonreceived /* receivables
    availableBalance = fromMaybe 0.0 $ getLastBalance cashFlow
    inventoryValue = sumMapFilters _.value [] fsi.inventory
    valuesToReceive = sumMapFilters _.value [unpaid, shortTerm] fsi.cashesIn
    currentAssets = inventoryValue + availableBalance + valuesToReceive
    longTermAssets = sumMapFilters _.value [longTerm] fsi.cashesIn
    fixedAssets = sumMapFilters (_.value) [] fsi.assets
    currentLiabilities = sumMapFilters _.value [unpaid, shortTerm] fsi.cashesOut
    fixedLiabilities = sumMapFilters _.value [unpaid, longTerm] fsi.cashesOut
    assets = currentAssets + longTermAssets + fixedAssets
    liabilities = currentLiabilities + fixedLiabilities
    equity = assets - liabilities
    workingCapital = currentAssets - currentLiabilities
    debtRate = liabilities - workingCapital
    indebtedness = liabilities /* assets
    immediateLiquidity = availableBalance /* currentLiabilities
    currentLiquidity = currentAssets /* currentLiabilities
    generalLiquidity = assets /* liabilities

  in FinanceSummaryOutput {
    shortTermCashIn:  filter shortTerm fsi.cashesIn,
    shortTermCashOut: filter shortTerm fsi.cashesOut,
    longTermCashIn:   filter longTerm  fsi.cashesIn,
    longTermCashOut:  filter longTerm  fsi.cashesOut,

    cashFlow: cashFlow,
    grossRevenue: grossRevenue,
    discounts: discounts,
    costs: costs,
    cancellations: cancellations,
    interestRates: interestRates,
    operatingProfit: operatingProfit,
    receivables: receivables,
    defaultRate: defaultRate,
    netRevenue: netRevenue,

    availableBalance: availableBalance,
    inventoryValue: inventoryValue,
    currentAssets: currentAssets,
    fixedAssets: fixedAssets,
    currentLiabilities: currentLiabilities,
    fixedLiabilities: fixedLiabilities,
    assets: assets,
    liabilities: liabilities,
    equity: equity,
    workingCapital: workingCapital,
    debtRate: debtRate,
    indebtedness: indebtedness,
    immediateLiquidity: immediateLiquidity,
    currentLiquidity: currentLiquidity,
    generalLiquidity: generalLiquidity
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
  cashesOut: cashesOutTest,
  services: [],
  inventory: [],
  assets: []
}