module Accounting.CashFlow where

import Prelude
import Accounting.Transaction (Transaction, TransactionWay(..))
import Data.Map (Map, lookup, insert, empty, toUnfoldable)
import Data.Tuple (Tuple(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Show (class Show, show)
import Data.Foldable (foldl)
import Data.Argonaut.Core 
import Data.Argonaut.Decode
import Data.Argonaut.Encode



data CashFlowRecord = CashFlowRecord String Number String

instance Show CashFlowRecord where
  show (CashFlowRecord date value id) = "{ date: " <> date <> ", value: " <> show value <> ", id: " <> id <> " }"

instance DecodeJson CashFlowRecord where
  decodeJson json = do
    obj <- decodeJson json
    id <- obj .:? "id" >>= pure <<< fromMaybe ""
    value <- obj .: "valor"
    date <- obj .: "data"
    pure $ CashFlowRecord date value id

instance EncodeJson CashFlowRecord where
  encodeJson (CashFlowRecord date value id) = 
    "data" := date
    ~> "valor" := value
    ~> "id" := id
    ~> jsonEmptyObject

fromTransaction :: Transaction -> CashFlowRecord
fromTransaction { date, id, value, way } = 
  let
    value' = case way of
      CashIn -> value
      CashOut -> -value
  in  
    CashFlowRecord date value' id



newtype CashFlowSummary = CashFlowSummary { 
    balance :: Number,
    records :: Array CashFlowRecord
  }

instance EncodeJson CashFlowSummary where
  encodeJson (CashFlowSummary {balance, records}) =
    "saldo" := encodeJson balance
    ~> "lancamentos" := encodeJson records
    ~> jsonEmptyObject



newtype CashFlowOutput = CashFlowOutput (Map String CashFlowSummary)

instance EncodeJson CashFlowOutput where
  encodeJson (CashFlowOutput m) = foldl inputMap jsonEmptyObject keyValueArray
    where
      keyValueArray :: Array (Tuple String CashFlowSummary)
      keyValueArray = toUnfoldable m
      inputMap :: Json -> Tuple String CashFlowSummary -> Json
      inputMap acc (Tuple key value) = (key := value) ~> acc

summarizeCashFlow :: Array CashFlowRecord -> CashFlowOutput
summarizeCashFlow records = CashFlowOutput $ foldl updateMap empty records
  where
    updateMap :: Map String CashFlowSummary -> CashFlowRecord -> Map String CashFlowSummary
    updateMap map (CashFlowRecord date value id) =
      let
        updatedSummary = case lookup date map of
          Just (CashFlowSummary summary) -> CashFlowSummary { 
              balance: summary.balance + value,
              records: summary.records <> [CashFlowRecord date value id]
            }
          Nothing -> CashFlowSummary {
              balance: value,
              records: [CashFlowRecord date value id]
            }
      in
        insert date updatedSummary map



summarizeCashFlowTest :: CashFlowOutput
summarizeCashFlowTest = summarizeCashFlow [
  CashFlowRecord "2021-01-01"   100.00  "a",
  CashFlowRecord "2021-01-01"  (-50.00) "b",
  CashFlowRecord "2021-01-01"   200.00  "c",
  CashFlowRecord "2021-01-02" (-150.00) "d"
]

summarizeCashFlowJsonTest :: Json
summarizeCashFlowJsonTest = encodeJson summarizeCashFlowTest
