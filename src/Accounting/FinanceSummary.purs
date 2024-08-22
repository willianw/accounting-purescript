module Accounting.FinanceSummary where

import Accounting.CashFlow
import Accounting.Transaction
import Accounting.Utils
import Accounting.Values
import Prelude

import Accounting.Transaction (Transaction, TransactionStatus(..), TransactionWay(..))
import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (fromString, jsonEmptyObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:), (.:?))
import Data.Argonaut.Encode (class EncodeJson, encodeJson, (:=), (~>))
import Data.Array (filter, head, groupAllBy, (:), take, sort, sortBy, scanl, zip)
import Data.Foldable (sum, all)
import Data.Functor (map)
import Data.Generic.Rep (class Generic)
import Data.Map (Map, empty, insert, lookup)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))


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


data CashArray = CashArray TransactionWay (Array Transaction)

derive instance genericCashArray :: Generic CashArray _

fromWayAndArrayTransaction :: TransactionWay -> Array Transaction -> CashArray
fromWayAndArrayTransaction way transactions = CashArray way transactions



newtype FinanceSummaryInput = FinanceSummaryInput { -- TODO: CashFlow
  date :: String,
  cashesIn :: CashArray,
  cashesOut :: CashArray,
  services :: Array Service,
  inventory :: Array Material,
  assets :: Array Asset
}


newtype FinanceSummaryOutput = FinanceSummaryOutput {
  shortTermCashIn :: CashArray,
  shortTermCashOut :: CashArray,
  longTermCashIn :: CashArray,
  longTermCashOut :: CashArray,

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

instance decodeJsonFinanceSummaryInput :: DecodeJson FinanceSummaryInput where
  decodeJson json = do
    obj <- decodeJson json
    date <- obj .: "date"
    cashesInArr <- obj .: "cashesIn"
    cashesOutArr <- obj .: "cashesOut"
    cashesIn <- pure $ CashArray CashIn cashesInArr
    cashesOut <- pure $ CashArray CashOut cashesOutArr
    services <- obj .: "services"
    inventory <- obj .: "inventory"
    assets <- obj .: "assets"
    pure $ FinanceSummaryInput { 
      date,
      cashesIn,
      cashesOut,
      services,
      inventory,
      assets
    }

instance encodeJsonCashArray :: EncodeJson CashArray where
  encodeJson (CashArray way transactions) =
    let
      wayStr = case way of
        CashIn -> "CashIn"
        CashOut -> "CashOut"
      transactionsJson = map encodeJson transactions
    in
      encodeJson { transactionWay: wayStr, transactions: transactionsJson }


financeSummary :: FinanceSummaryInput -> FinanceSummaryOutput
financeSummary (FinanceSummaryInput fsi) = let 

    CashArray wayIn cashesIn = fsi.cashesIn
    CashArray wayOut cashesOut = fsi.cashesOut

    oneYearAfter = oneYearAfterDate fsi.date
    shortTerm = \t -> t.date < oneYearAfter && t.date >= fsi.date
    longTerm = \t -> t.date >= oneYearAfter
    past = \t -> t.date < fsi.date

    cancelled = \t -> t.status == Cancelled
    notCancelled = \t -> t.status /= Cancelled
    paid = \t -> t.status == Paid
    unpaid = \t -> t.status == Unpaid

    shortTermCashIn =  filter shortTerm cashesIn
    shortTermCashOut = filter shortTerm cashesOut
    longTermCashIn =   filter longTerm  cashesIn
    longTermCashOut =  filter longTerm  cashesOut

    cashesInOut = filter paid (cashesIn <> cashesOut)
    cashFlow = summarizeCashFlow [] -- $ map (fromTransaction) cashesInOut
    grossRevenue = sumMapFilters _.value [notCancelled] cashesIn
    discounts = sumMapFilters _.discount [notCancelled] cashesIn
    costs = sumMapFilters _.value [notCancelled] cashesOut
    cancellations = sumMapFilters _.value [cancelled] cashesIn
    interestRates = sumMapFilters _.interestRates [notCancelled] cashesOut
    operatingProfit = grossRevenue - discounts - costs - cancellations
    netRevenue = operatingProfit - interestRates

    receivables = sumMapFilters _.value [notCancelled, past] cashesIn
    nonreceived = sumMapFilters _.value [unpaid, past] cashesIn
    defaultRate = nonreceived /* receivables
    availableBalance = fromMaybe 0.0 $ getLastBalance cashFlow
    inventoryValue = sumMapFilters _.value [] fsi.inventory
    valuesToReceive = sumMapFilters _.value [unpaid, shortTerm] cashesIn
    currentAssets = inventoryValue + availableBalance + valuesToReceive
    longTermAssets = sumMapFilters _.value [longTerm] cashesIn
    fixedAssets = sumMapFilters (_.value) [] fsi.assets
    currentLiabilities = sumMapFilters _.value [unpaid, shortTerm] cashesOut
    fixedLiabilities = sumMapFilters _.value [unpaid, longTerm] cashesOut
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
    shortTermCashIn:  CashArray CashIn shortTermCashIn,
    shortTermCashOut: CashArray CashOut shortTermCashOut,
    longTermCashIn:   CashArray CashIn longTermCashIn,
    longTermCashOut:  CashArray CashOut longTermCashOut,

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


transactionsInTest :: CashArray
transactionsInTest = CashArray CashIn [
  {id: "", date: "2021-01-01", value: 100.0, discount: 0.2, interestRates: 0.1, status: Paid      },
  {id: "", date: "2021-01-02", value: 200.0, discount: 0.2, interestRates: 0.1, status: Paid      },
  {id: "", date: "2021-01-03", value: 300.0, discount: 0.2, interestRates: 0.1, status: Cancelled },
  {id: "", date: "2021-01-04", value: 400.0, discount: 0.2, interestRates: 0.0, status: Paid      }
]

transactionsOutTest :: CashArray
transactionsOutTest = CashArray CashOut [
  {id: "", date: "2021-01-01", value: 10.0, discount: 0.3, interestRates: 0.7, status: Paid},
  {id: "", date: "2021-01-02", value: 20.0, discount: 0.4, interestRates: 0.8, status: Paid},
  {id: "", date: "2021-01-03", value: 30.0, discount: 0.5, interestRates: 0.9, status: Paid},
  {id: "", date: "2021-01-04", value: 40.0, discount: 0.6, interestRates: 1.0, status: Paid}
]

financeSummaryTest :: FinanceSummaryOutput
financeSummaryTest = financeSummary $ FinanceSummaryInput {
  date: "2021-01-01",
  cashesIn: transactionsInTest,
  cashesOut: transactionsOutTest,
  services: [],
  inventory: [],
  assets: []
}