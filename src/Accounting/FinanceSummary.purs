module Accounting.FinanceSummary where

import Accounting.CashFlow
import Accounting.Transaction
import Accounting.Values
import Prelude

import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (fromString, jsonEmptyObject)
import Data.Argonaut.Encode (class EncodeJson, encodeJson, (:=), (~>))
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Foldable (sum, all)
import Data.Functor (map)
import Data.Generic.Rep (class Generic)
import Data.Map (Map, empty, insert, lookup)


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
  value :: Number,
  mobile :: Boolean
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

  cashFlow :: Map String CashFlowSummary,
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
  workingCapital :: Number,
  debtRate :: Number,
  indebtedness :: Number,
  immediateLiquidity :: Number,
  currentLiquidity :: Number,
  generalLiquidity :: Number
}

{- instance encodeJsonFinanceSummaryOutput :: EncodeJson FinanceSummaryOutput where
  encodeJson (FinanceSummaryOutput fso) =
    "grossRevenue" := fso.grossRevenue ~>
    "discounts" := fso.discounts ~>
    "costs" := fso.costs ~>
    "cancellations" := fso.cancellations ~>
    "interestRates" := fso.interestRates ~>
    "operatingProfit" := fso.operatingProfit ~>
    "defaultRate" := fso.defaultRate ~>
    "netRevenue" := fso.netRevenue ~>
    "cashFlow" := fso.cashFlow ~>
    "inventoryValue" := fso.inventoryValue ~>
    jsonEmptyObject
-}

instance encodeJsonFinanceSummaryOutput :: EncodeJson FinanceSummaryOutput where
  encodeJson (FinanceSummaryOutput r) = encodeJson r


{- instance encodeJsonFinanceSummaryOutput :: EncodeJson FinanceSummaryOutput where
  encodeJson (FinanceSummaryOutput {shortTermCashIn, shortTermCashOut, longTermCashIn, longTermCashOut, cashFlow, grossRevenue, discounts, costs, cancellations, interestRates, operatingProfit, defaultRate, netRevenue, receivables, availableBalance, inventoryValue, currentAssets, fixedAssets, currentLiabilities, fixedLiabilities, assets, liabilities, workingCapital, debtRate, indebtedness, immediateLiquidity, currentLiquidity, generalLiquidity}) =
    "shortTermCashIn" := encodeJson shortTermCashIn
    ~> "shortTermCashOut" := encodeJson shortTermCashOut
    ~> "longTermCashIn" := encodeJson longTermCashIn
    ~> "longTermCashOut" := encodeJson longTermCashOut
    ~> "cashFlow" := encodeJson cashFlow
    ~> "grossRevenue" := encodeJson grossRevenue
    ~> "discounts" := encodeJson discounts
    ~> "costs" := encodeJson costs
    ~> "cancellations" := encodeJson cancellations
    ~> "interestRates" := encodeJson interestRates
    ~> "operatingProfit" := encodeJson operatingProfit
    ~> "defaultRate" := encodeJson defaultRate
    ~> "netRevenue" := encodeJson netRevenue
    ~> "receivables" := encodeJson receivables
    ~> "availableBalance" := encodeJson availableBalance
    ~> "inventoryValue" := encodeJson inventoryValue
    ~> "currentAssets" := encodeJson currentAssets
    ~> "fixedAssets" := encodeJson fixedAssets
    ~> "currentLiabilities" := encodeJson currentLiabilities
    ~> "fixedLiabilities" := encodeJson fixedLiabilities
    ~> "assets" := encodeJson assets
    ~> "liabilities" := encodeJson liabilities
    ~> "workingCapital" := encodeJson workingCapital
    ~> "debtRate" := encodeJson debtRate
    ~> "indebtedness" := encodeJson indebtedness
    ~> "immediateLiquidity" := encodeJson immediateLiquidity
    ~> "currentLiquidity" := encodeJson currentLiquidity
    ~> "generalLiquidity" := encodeJson generalLiquidity
    ~> jsonEmptyObject -}

sumMapFilters :: forall a b. Semiring b => (a -> b) -> Array (a -> Boolean) -> Array a -> b
sumMapFilters objValue criterias array = sum $ map objValue filteredCriteria
  where filteredCriteria = filter (\item -> all (\f -> f item) criterias) array

safeDiv :: Number -> Number -> Number
safeDiv a b = if b == 0.0 then 0.0 else a / b


financeSummary :: FinanceSummaryInput -> FinanceSummaryOutput
financeSummary fsi = let 
    oneYearAfter = "2022-01-01" -- TODO: Implement as function of date
    shortTerm = \t -> t.date < oneYearAfter && t.date >= fsi.date
    longTerm = \t -> t.date >= oneYearAfter
    past = \t -> t.date < fsi.date

    cancelled = \t -> t.status == Cancelled
    notCancelled = \t -> t.status /= Cancelled
    paid = \t -> t.status == Paid
    unpaid = \t -> t.status == Unpaid
    mobile = \asset -> asset.mobile
    fixed = \asset -> not asset.mobile

    cashesInOut = fsi.cashesIn <> fsi.cashesOut
    cashFlow = summarizeCashFlow $ map fromTransaction cashesInOut
    grossRevenue = sum $ map (_.value) (filter notCancelled fsi.cashesIn) 
    discounts = sum $ map (_.discount) (filter notCancelled fsi.cashesIn)
    costs = sum $ map (_.value) (filter notCancelled fsi.cashesOut)
    cancellations = sum $ map (_.value) (filter cancelled fsi.cashesIn)
    interestRates = sum $ map (_.discount) (filter notCancelled fsi.cashesIn)
    operatingProfit = grossRevenue - discounts - costs - cancellations
    netRevenue = operatingProfit - interestRates

    receivables = sumMapFilters (_.value) [notCancelled, past] fsi.cashesIn
    nonreceived = sumMapFilters (_.value) [unpaid, past] fsi.cashesIn
    defaultRate = safeDiv nonreceived receivables
    availableBalance = 0.00 -- TODO: Implement from cashFlow
    inventoryValue = sum $ map (_.value) fsi.inventory
    valuesToReceive = sumMapFilters (_.value) [unpaid, shortTerm] fsi.cashesIn
    mobileAssets = sumMapFilters (_.value) [mobile] fsi.assets
    fixedAssets = sumMapFilters (_.value) [fixed] fsi.assets
    currentAssets = mobileAssets + inventoryValue + availableBalance + valuesToReceive
    currentLiabilities = sumMapFilters _.value [unpaid, shortTerm] fsi.cashesOut
    fixedLiabilities = sumMapFilters _.value [unpaid, longTerm] fsi.cashesOut
    assets = mobileAssets + fixedAssets
    liabilities = currentLiabilities + fixedLiabilities
    workingCapital = currentAssets - currentLiabilities
    debtRate = liabilities - workingCapital
    indebtedness = safeDiv liabilities assets
    immediateLiquidity = safeDiv availableBalance currentLiabilities
    currentLiquidity = safeDiv currentAssets currentLiabilities
    generalLiquidity = safeDiv assets liabilities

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