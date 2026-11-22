module App.Component (component) where

import Prelude

import App.House as House
import App.Onboarding as Onboarding
import App.Storage as Storage
import Data.Array as Array
import Data.Either (either, fromRight)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String.Common (joinWith)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))

type Slots = (house :: forall query. H.Slot query House.Output Unit)

type State =
  { onboarding :: Maybe Onboarding.Step
  , onboardingError :: Maybe Storage.StorageError
  , savedHouse :: Maybe House.Board
  , houseError :: Maybe Storage.StorageError
  }

data Action = OnboardingChanged Onboarding.Action | HouseSaveFinished House.Output

component :: forall query output m. MonadAff m => H.Component query Storage.Loaded output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

initialState :: Storage.Loaded -> State
initialState saved =
  { onboarding: case fromRight Storage.Pending saved.onboarding of
      Storage.Pending -> Just bottom
      Storage.Complete -> Nothing
  , onboardingError: either Just (const Nothing) saved.onboarding
  , savedHouse: fromRight Nothing saved.house
  , houseError: either Just (const Nothing) saved.house
  }

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  OnboardingChanged action -> do
    { onboarding } <- H.get
    for_ onboarding \step -> case Onboarding.update action step of
      Just next -> H.modify_ _ { onboarding = Just next }
      Nothing -> do
        onboardingError <- Storage.completeOnboarding
        H.modify_ _ { onboarding = Nothing, onboardingError = onboardingError }
  HouseSaveFinished result -> do
    { houseError } <- H.get
    let
      nextError = case result of
        House.Saved -> Nothing
        House.SaveFailed -> Just Storage.WriteFailed
    when (nextError /= houseError) (H.modify_ _ { houseError = nextError })

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state = HH.div_
  [ renderStorageStatus state
  , case state.onboarding of
      Just step -> OnboardingChanged <$> Onboarding.render finishLabel step
      Nothing -> HH.slot (Proxy :: Proxy "house") unit (House.component saveHouse) state.savedHouse HouseSaveFinished
  ]
  where
  finishLabel = if isJust state.savedHouse then "Continue to house" else "Choose pillars"
  saveHouse board = maybe House.Saved (const House.SaveFailed) <$> Storage.saveHouse board

renderStorageStatus :: forall w action. State -> HH.HTML w action
renderStorageStatus state = case notices of
  [] -> HH.text ""
  _ -> HH.p [ HP.attr (HH.AttrName "role") "status" ] [ HH.text (joinWith " " notices) ]
  where
  notices = Array.catMaybes
    [ message "onboarding progress" <$> state.onboardingError
    , message "house" <$> houseError
    ]
  houseError = if isJust state.onboarding then Nothing else state.houseError
  message subject = case _ of
    Storage.ReadFailed -> "Couldn’t load " <> subject <> " from the browser storage"
    Storage.Unrecognized -> "Loaded " <> subject <> " data couldn’t be parsed"
    Storage.WriteFailed -> "Couldn’t save " <> subject <> " in this browser"
