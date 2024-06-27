module Accounting.CashFlow where

import Prelude
import Accounting.Transaction (Transaction, TransactionWay(..))
import Data.Map (Map, lookup, insert, empty)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Show (class Show, show)
import Data.Foldable (foldl)


data CashFlowRecord = CashFlowRecord String Number String

instance Show CashFlowRecord where
  show (CashFlowRecord date value id) = "{ id: " <> id <> ", value: " <> show value <> ", date: " <> date <> " }"


fromTransaction :: Transaction -> CashFlowRecord
fromTransaction { date, id, value, way } = 
  let
    value' = case way of
      CashIn -> value
      CashOut -> -value
  in  
    CashFlowRecord date value' id



type CashFlowSummary = { balance :: Number, records :: Array CashFlowRecord }

-- The summarizeCashFlow function takes an array of CashFlowRecord and returns a map from date to CashFlowSummary.
-- It will iterate over each CashFlowRecord, updating the map for each date with the new balance and appending the record to the list of records for that date.

summarizeCashFlow :: Array CashFlowRecord -> Map String CashFlowSummary
summarizeCashFlow records = foldl updateMap empty records
  where
    updateMap :: Map String CashFlowSummary -> CashFlowRecord -> Map String CashFlowSummary
    updateMap map (CashFlowRecord date value id) =
      let
        -- If the date already exists in the map, update the balance and append the record to the list.
        -- Otherwise, create a new entry for the date with the current record and its value as the balance.
        updatedSummary = case lookup date map of
          Just summary -> { 
            balance: summary.balance + value,
            records: summary.records <> [CashFlowRecord date value id]
          }
          Nothing -> { balance: value, records: [CashFlowRecord date value id] }
      in
        insert date updatedSummary map


summarizeCashFlowTest :: Map String CashFlowSummary
summarizeCashFlowTest = summarizeCashFlow [
  CashFlowRecord "2021-01-01"   100.00  "a",
  CashFlowRecord "2021-01-01"  (-50.00) "b",
  CashFlowRecord "2021-01-01"   200.00  "c",
  CashFlowRecord "2021-01-02" (-150.00) "d"
]