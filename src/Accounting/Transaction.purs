module Accounting.Transaction where

import Prelude

import Data.Argonaut.Core (fromString, jsonEmptyObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:), (.:?))
import Data.Argonaut.Encode (class EncodeJson, encodeJson, (:=), (~>))
import Data.Argonaut.Encode.Combinators ((~>))
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)



data TransactionStatus = Unpaid | Paid | Cancelled
derive instance eqTransactionStatus :: Eq TransactionStatus
derive instance genericTransactionStatus :: Generic TransactionStatus _

instance decodeJsonTransactionStatus :: DecodeJson TransactionStatus where
  decodeJson jsonValue = case decodeJson jsonValue of
    Right json -> case json of
      "unpaid" -> pure Unpaid
      "cancelled" -> pure Cancelled
      _ -> pure Paid
    Left error -> Left error

instance encodeJsonTransactionStatus :: EncodeJson TransactionStatus where
  encodeJson status = case status of
    Unpaid -> fromString "unpaid"
    Paid -> fromString "paid"
    Cancelled -> fromString "cancelled"



data TransactionWay = CashIn | CashOut
derive instance eqTransactionWay :: Eq TransactionWay

instance decodeJsonTransactionWay :: DecodeJson TransactionWay where
  decodeJson jsonValue = case decodeJson jsonValue of
    Right json -> case json of
      "in" -> pure CashIn
      "out" -> pure CashOut
      _ -> pure CashOut
    Left error -> Left error

instance encodeJsonTransactionWay :: EncodeJson TransactionWay where
  encodeJson way = case way of
    CashIn -> fromString "in"
    CashOut -> fromString "out"



type Transaction = {
  id :: String,
  date :: String,
  value :: Number,
  discount :: Number,
  interestRates :: Number, -- Estimated
  status :: TransactionStatus,
  way :: TransactionWay
}

newtype TransactionData = TransactionData Transaction -- | TransactionError String


instance decodeJsonTransaction :: DecodeJson TransactionData where
  decodeJson jsonValue = case decodeJson jsonValue of
    Right json -> do
      id <- json .: "id"
      date <- json .: "data"
      value <- json .: "valor"
      discount <- json .:? "desconto" >>= pure <<< fromMaybe 0.0
      interestRates <- json .:? "juros" >>= pure <<< fromMaybe 0.0
      pure $ TransactionData { id, date, value, discount, interestRates, status, way }
      where
      status = Unpaid
      way = CashIn
    Left error -> Left error


instance encodeJsonTransaction :: EncodeJson TransactionData where
  encodeJson (TransactionData t) =
    "id" := t.id ~>
    "value" := t.value ~>
    "date" := t.date ~>
    jsonEmptyObject


netProfit :: Transaction -> Number
netProfit t = t.value * (1.0 - t.interestRates) - t.discount
