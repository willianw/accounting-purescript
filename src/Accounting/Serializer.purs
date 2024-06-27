module Accounting.Serializer (
  class Serializer,
  serializer,
  makeViewTest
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


-- type Serializer a = Foreign -> Except (NonEmptyList ForeignError) a

class Serializer a where
  serializer :: Foreign -> Except (NonEmptyList ForeignError) a
  -- transform :: forall b. (a -> b)


makeView :: forall a b. Serializer a => (a -> b) -> Foreign -> Foreign
makeView transform input = case runExcept (serializer input) of
  Left err -> unsafeToForeign $ { error: "Decoding error: " <> show err }
  Right val -> unsafeToForeign $ transform val


-- Testing

type TypeTestRecord = { x :: Number, y :: Number }
data TypeTest = TypeTest TypeTestRecord

instance Serializer TypeTest where
  serializer value = do
    x <- value ! "x" >>= readNumber
    y <- value ! "y" >>= readNumber
    pure $ TypeTest { x, y }
  
transformTest :: TypeTest -> TypeTestRecord
transformTest (TypeTest { x, y }) = { x: y, y: x }

makeViewTest :: Foreign -> Foreign
makeViewTest = makeView transformTest