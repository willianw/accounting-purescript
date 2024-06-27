module Obj where

import Prelude

import Control.Monad.Except (Except, runExcept)
import Data.List.NonEmpty (NonEmptyList)
import Effect (Effect)
import Effect.Console (logShow)
import Foreign (Foreign, ForeignError(..), readNumber, fail, unsafeToForeign)
import Foreign.Index ((!))
import Data.Function.Uncurried (Fn3, runFn3)
import Data.Either (Either(..))

type Point = { x :: Number, y :: Number }

foreign import foreignValueImpl :: forall r. Fn3 (String -> r) (Foreign -> r) String r

foreignValue :: String -> Except (NonEmptyList ForeignError) Foreign
foreignValue json = runFn3 foreignValueImpl (fail <<< ForeignError) pure json

readPoint :: Foreign -> Except (NonEmptyList ForeignError) Point
readPoint value = do
  x <- value ! "x" >>= readNumber
  y <- value ! "y" >>= readNumber
  pure { x, y }

t :: Point -> Point
t { x, y } = {x: y, y: x}

tJS :: Foreign -> Foreign
tJS input = case runExcept (readPoint input) of
  Left err -> unsafeToForeign $ "Decoding error: " <> show err
  Right val -> unsafeToForeign $ t val

main :: Effect Unit
main = do
  logShow $ runExcept $
    readPoint =<< foreignValue """{ "x": 1, "y": 2 }"""