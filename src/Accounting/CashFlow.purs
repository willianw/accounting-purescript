module Accounting.CashFlow where

import Data.Argonaut.Core
import Data.Argonaut.Decode
import Data.Argonaut.Encode
import Prelude

import Accounting.Transaction (Transaction, TransactionWay(..))
import Data.Foldable (foldl, maximum)
import Data.Set
import Data.List (last)
import Data.Map.Internal (keys)
import Data.Map (Map, empty, insert, lookup, toUnfoldable)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype)
import Data.Show (class Show, show)
import Data.Tuple (Tuple(..), fst)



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
derive instance Newtype CashFlowSummary _

instance EncodeJson CashFlowSummary where
  encodeJson (CashFlowSummary {balance, records}) =
    "balance" := encodeJson balance
    ~> "transactions" := encodeJson records
    ~> jsonEmptyObject



newtype CashFlowOutput = CashFlowOutput (Map String CashFlowSummary)

derive instance Newtype CashFlowOutput _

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


getLastBalance :: CashFlowOutput -> Maybe Number
getLastBalance (CashFlowOutput m) = do
  k <- last (keys m)
  (CashFlowSummary summary) <- lookup k m
  pure summary.balance


summarizeCashFlowTest :: CashFlowOutput
summarizeCashFlowTest = summarizeCashFlow [
  CashFlowRecord "2021-01-01"   100.00  "a",
  CashFlowRecord "2021-01-01"  (-50.00) "b",
  CashFlowRecord "2021-01-01"   200.00  "c",
  CashFlowRecord "2021-01-02" (-150.00) "d"
]

summarizeCashFlowJsonTest :: Json
summarizeCashFlowJsonTest = encodeJson summarizeCashFlowTest
