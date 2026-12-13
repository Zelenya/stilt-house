module App.Component (component) where

import Prelude

import App.House as House
import App.Onboarding as Onboarding
import App.Storage as Storage
import App.UI.CSS (css)
import Data.Array as Array
import Data.Either (either, fromRight)
import Data.Maybe (Maybe(..), maybe)
import Data.String.Common (joinWith)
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
  , onboardingError :: Maybe Storage.StorageError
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
  , onboardingError: either Just (const Nothing) saved.onboarding
  , savedHouse: fromRight Nothing saved.house
  , houseError: either Just (const Nothing) saved.house
  }

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  OnboardingFinished -> do
    onboardingError <- Storage.completeOnboarding
    H.modify_ _ { onboarding = Storage.Complete, onboardingError = onboardingError }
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
  Storage.Pending -> HH.slot (Proxy :: _ "onboarding") unit Onboarding.component
    (onboardingErrorMessage state)
    (const OnboardingFinished)
  Storage.Complete -> HH.div_
    [ renderStorageStatus state
    , HH.slot (Proxy :: _ "house") unit (House.component saveHouse) state.savedHouse HouseSaveFinished
    ]
  where
  saveHouse board = maybe House.Saved (const House.SaveFailed) <$> Storage.saveHouse board

renderStorageStatus :: forall w action. State -> HH.HTML w action
renderStorageStatus state = case notices of
  [] -> HH.text ""
  _ -> HH.p [ css "text-board-danger", ARIA.role "status" ] [ HH.text (joinWith " " notices) ]
  where
  notices = Array.catMaybes
    [ onboardingErrorMessage state
    , storageMessage "house" <$> state.houseError
    ]

onboardingErrorMessage :: State -> Maybe String
onboardingErrorMessage state = storageMessage "onboarding progress" <$> state.onboardingError

storageMessage :: String -> Storage.StorageError -> String
storageMessage subject = case _ of
  Storage.ReadFailed -> "Couldn’t load " <> subject <> " from the browser storage"
  Storage.Unrecognized -> "Loaded " <> subject <> " data couldn’t be parsed"
  Storage.WriteFailed -> "Couldn’t save " <> subject <> " in this browser"
