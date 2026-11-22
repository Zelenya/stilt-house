module App.Storage
  ( Loaded
  , OnboardingStatus(..)
  , Restored
  , StorageError(..)
  , completeOnboarding
  , saveHouse
  , load
  ) where

import Prelude

import App.House as House
import App.Pillars (Pillars)
import Data.Either (Either(..), either, note)
import Data.Foldable (any)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.Common (toLower, trim)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (Error, try)
import Web.HTML as HTML
import Web.HTML.Window as Window
import Web.Storage.Storage as Storage
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.JSON as JSON
import Yoga.JSON.Generics.EnumSumRep as Enum

completeOnboarding :: forall m. MonadEffect m => m (Maybe StorageError)
completeOnboarding = writeValue onboardingKey Complete

saveHouse :: forall m. MonadEffect m => House.Board -> m (Maybe StorageError)
saveHouse = writeValue houseKey <<< toDocument

load :: forall m. MonadEffect m => m Loaded
load = do
  onboarding <- readValue onboardingKey
  house <- readValue houseKey
  pure
    { onboarding: fromMaybe Pending <$> onboarding
    , house: house >>= traverse fromDocument
    }

readValue :: forall a m. MonadEffect m => ReadForeign a => String -> m (Restored a)
readValue key = do
  result <- withStorage (Storage.getItem key)
  pure case result of
    Left _ -> Left ReadFailed
    Right stored -> traverse (note Unrecognized <<< JSON.readJSON_) stored

writeValue :: forall a m. MonadEffect m => WriteForeign a => String -> a -> m (Maybe StorageError)
writeValue key value =
  either (const (Just WriteFailed)) (const Nothing)
    <$> withStorage (\storage -> Storage.setItem key (JSON.writeJSON value) storage)

withStorage :: forall a m. MonadEffect m => (Storage.Storage -> Effect a) -> m (Either Error a)
withStorage use = liftEffect $ try (HTML.window >>= Window.localStorage >>= use)

type Loaded =
  { onboarding :: Either StorageError OnboardingStatus
  , house :: Restored House.Board
  }

data HousePhase = Draft | Finished
  derive (Generic)

instance ReadForeign HousePhase where
  readImpl = Enum.genericReadForeignEnum phaseJsonOptions

instance WriteForeign HousePhase where
  writeImpl = Enum.genericWriteForeignEnum phaseJsonOptions

phaseJsonOptions :: Enum.Options
phaseJsonOptions = { toConstructorName: toLower }

type HouseDocument =
  { phase :: HousePhase
  , pillars :: Pillars House.Pillar
  }

fromDocument :: HouseDocument -> Either StorageError House.Board
fromDocument { phase, pillars }
  | any (\pillar -> trim pillar.name == "") pillars = Left Unrecognized
  | otherwise = Right case phase of
      Draft -> House.DraftBoard pillars
      Finished -> House.FinishedBoard (House.Snapshot pillars)

toDocument :: House.Board -> HouseDocument
toDocument = case _ of
  House.DraftBoard draft -> { phase: Draft, pillars: draft }
  House.FinishedBoard (House.Snapshot pillars) -> { phase: Finished, pillars }

data OnboardingStatus = Pending | Complete
  derive (Generic)

instance ReadForeign OnboardingStatus where
  readImpl = Enum.genericReadForeignEnum Enum.defaultOptions

instance WriteForeign OnboardingStatus where
  writeImpl = Enum.genericWriteForeignEnum Enum.defaultOptions

data StorageError = ReadFailed | Unrecognized | WriteFailed
  derive (Eq)

type Restored a = Either StorageError (Maybe a)

onboardingKey :: String
onboardingKey = "stilt-house.onboarding"

houseKey :: String
houseKey = "stilt-house.house"
