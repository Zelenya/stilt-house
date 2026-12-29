module App.Component (component) where

import Prelude

import App.House as House
import App.Onboarding as Onboarding
import App.Storage as Storage
import App.UI.CSS (css)
import Data.Either (either, fromRight)
import Data.Maybe (Maybe(..), maybe)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties.ARIA as ARIA
import Type.Proxy (Proxy(..))

type Slots =
  ( onboarding :: forall query. H.Slot query Unit Unit
  , house :: H.Slot House.Query House.Output Unit
  )

type State =
  { onboarding :: Storage.OnboardingStatus
  , savedHouse :: Maybe House.Board
  , houseError :: Maybe Storage.StorageError
  }

data Action = OnboardingFinished | HouseSaveFinished House.Output

component :: forall query output m. MonadAff m => H.Component query Storage.Loaded output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

initialState :: Storage.Loaded -> State
initialState saved =
  { onboarding: fromRight Storage.Pending saved.onboarding
  , savedHouse: fromRight Nothing saved.house
  , houseError: either Just (const Nothing) saved.house
  }

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  OnboardingFinished -> do
    void Storage.completeOnboarding
    H.modify_ _ { onboarding = Storage.Complete }
    H.tell (Proxy :: _ "house") unit House.Focus
  HouseSaveFinished result -> do
    { houseError } <- H.get
    let
      nextError = case result of
        House.Saved -> Nothing
        House.SaveFailed -> Just Storage.WriteFailed
    when (nextError /= houseError) (H.modify_ _ { houseError = nextError })

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state = case state.onboarding of
  Storage.Pending -> HH.slot (Proxy :: _ "onboarding") unit Onboarding.component unit (const OnboardingFinished)
  Storage.Complete -> HH.div_
    [ renderStorageStatus state.houseError
    , HH.slot (Proxy :: _ "house") unit (House.component saveHouse) state.savedHouse HouseSaveFinished
    ]
  where
  saveHouse board = maybe House.Saved (const House.SaveFailed) <$> Storage.saveHouse board

renderStorageStatus :: forall w action. Maybe Storage.StorageError -> HH.HTML w action
renderStorageStatus = case _ of
  Nothing -> HH.text ""
  Just failure -> HH.p [ css "text-board-danger", ARIA.role "status" ] [ HH.text (storageMessage failure) ]

storageMessage :: Storage.StorageError -> String
storageMessage = case _ of
  Storage.ReadFailed -> "If you had a house here, try reloading before you type any names."
  Storage.Unrecognized -> "Couldn't load the existing house. Try to refresh the page before starting a new house."
  Storage.WriteFailed -> "We couldn’t save your latest changes in this browser. You may lose them if you leave or reload. Copy any notes you want to keep"
