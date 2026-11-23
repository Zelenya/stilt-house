module App.Pillars (PillarId(..), Pillars(..), entries, modify, number) where

import Prelude

import Data.Enum.Generic (genericFromEnum)
import Data.Foldable (class Foldable)
import Data.Generic.Rep (class Generic)
import Data.Traversable (class Traversable)
import Yoga.JSON (class ReadForeign, class WriteForeign)

data PillarId = First | Second | Third | Fourth
  derive (Eq, Ord, Generic)

newtype Pillars a = Pillars
  { first :: a
  , second :: a
  , third :: a
  , fourth :: a
  }
  derive (Functor, Foldable, Traversable)

derive newtype instance ReadForeign a => ReadForeign (Pillars a)
derive newtype instance WriteForeign a => WriteForeign (Pillars a)

entries :: forall a. Pillars a -> Array { id :: PillarId, value :: a }
entries = case _ of
  Pillars pillars ->
    [ { id: First, value: pillars.first }
    , { id: Second, value: pillars.second }
    , { id: Third, value: pillars.third }
    , { id: Fourth, value: pillars.fourth }
    ]

modify :: forall a. PillarId -> (a -> a) -> Pillars a -> Pillars a
modify id transform = case _ of
  Pillars pillars -> Pillars case id of
    First -> pillars { first = transform pillars.first }
    Second -> pillars { second = transform pillars.second }
    Third -> pillars { third = transform pillars.third }
    Fourth -> pillars { fourth = transform pillars.fourth }

number :: PillarId -> Int
number = (_ + 1) <<< genericFromEnum
