module Accounting.Values where

import Prelude
-- import Data.Either(Either(..))
-- import Foreign (Foreign, readNumber, unsafeToForeign, unsafeToForeign,ForeignError(..), renderForeignError, unsafeFromForeign)
-- import Foreign.Object (Object, fromHomogeneous)
-- import Control.Monad.Except (runExcept, Except)

type Value = Number
type Percent = Number

-- type T = { a :: Number, b :: Number }

-- t :: T -> Number
-- t { a, b } = a * a + b * b

-- -- Manually decode a JavaScript object to a PureScript record
-- decodeT :: Foreign -> Except ForeignError T
-- decodeT obj = do
--   a <- readProp "a" obj >>= unsafeFromForeign
--   b <- readProp "b" obj >>= unsafeFromForeign
--   pure { a, b }

-- -- JavaScript compatible wrapper for `t`
-- tJS :: Foreign -> Foreign
-- tJS input = case runExcept (decodeT input) of
--   Left err -> ForeignError $ "Decoding error: " <> renderForeignError err
--   Right val -> unsafeToForeign $ t val

-- -- Export `tJS` as a JavaScript function
-- exportT :: Object Foreign
-- exportT = fromHomogeneous { t: tJS }
