module Accounting.Transaction where

import Prelude
import Data.Argonaut.Core (jsonEmptyObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, (.:), (.:?))
import Data.Argonaut.Encode (class EncodeJson, encodeJson, (:=), (~>))
import Data.Argonaut.Encode.Combinators ((~>))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)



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

data TransactionData = TransactionData Transaction -- | TransactionError String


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
    -- Left _ -> Left $ TypeMismatch "Expected an object for TransactionData"
    Left error -> Left error


instance encodeJsonTransaction :: EncodeJson TransactionData where
  encodeJson (TransactionData t) =
    "id" := t.id ~>
    "value" := t.value ~>
    "date" := t.date ~>
    jsonEmptyObject


netProfit :: Transaction -> Number
netProfit t = t.value * (1.0 - t.interestRates) - t.discount
