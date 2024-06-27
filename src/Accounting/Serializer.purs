module Accounting.Serializer (
  Serializer,
  View
  ) where

import Prelude

import Control.Monad.Except (Except, runExcept)
import Data.List.NonEmpty (NonEmptyList)
import Effect (Effect)
import Effect.Console (logShow)
import Foreign (Foreign, ForeignError(..), readNumber, fail, unsafeToForeign)
import Foreign.Object(Object, fromHomogeneous)
import Foreign.Index ((!))
import Data.Function.Uncurried (Fn3, runFn3)
import Data.Either (Either(..))


type Serializer a = Foreign -> Except (NonEmptyList ForeignError) a

type View = Foreign -> Foreign

view :: forall a b. Serializer a -> (a -> b) -> Foreign -> Foreign
view serializer f input = case runExcept (serializer input) of
  Left err -> unsafeToForeign $ { error: "Decoding error: " <> show err }
  Right val -> unsafeToForeign $ f val



-- Testing

type TypeTest = { x :: Number, y :: Number }

typeTestSerializer :: Serializer Point
typeTestSerializer value = do
  x <- value ! "x" >>= readNumber
  y <- value ! "y" >>= readNumber
  pure { x, y }

-- Could be Point -> a
t :: Point -> Point
t { x, y } = {x: y, y: x}

makeView1 :: View
makeView1 = makeView readPoint t