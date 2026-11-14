module App.Component (component) where

import Prelude

import App.House as House
import App.Onboarding as Onboarding
import App.SetupPillars as Setup
import Data.Maybe (maybe)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Type.Proxy (Proxy(..))

type Slots = (setup :: forall query. H.Slot query Setup.Output Unit)

data Screen = Onboarding Onboarding.Step | Choosing | Editing House.Draft | Finished House.Snapshot

data Action
  = OnboardingChanged Onboarding.Action
  | SetupFinished Setup.Output
  | HouseChanged House.Action
  | FinishClicked
  | NewBoardClicked

component :: forall query input output m. MonadAff m => H.Component query input output m
component = H.mkComponent
  { initialState: const (Onboarding bottom)
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

handleAction
  :: forall output m. MonadAff m => Action -> H.HalogenM Screen Action Slots output m Unit
handleAction = case _ of
  OnboardingChanged action -> H.modify_ case _ of
    Onboarding step -> maybe Choosing Onboarding (Onboarding.update action step)
    Choosing -> Choosing
    Editing board -> Editing board
    Finished snapshot -> Finished snapshot
  SetupFinished output -> H.modify_ case _ of
    Onboarding step -> Onboarding step
    Choosing -> case output of
      Setup.Confirmed names -> Editing (House.newDraft names)
      Setup.Cancelled -> Onboarding top
    Editing board -> Editing board
    Finished snapshot -> Finished snapshot
  HouseChanged action -> H.modify_ case _ of
    Onboarding step -> Onboarding step
    Choosing -> Choosing
    Editing board -> Editing (House.update action board)
    Finished snapshot -> Finished snapshot
  FinishClicked -> H.modify_ case _ of
    Onboarding step -> Onboarding step
    Choosing -> Choosing
    Editing board -> if House.canFinish board then Finished (House.freeze board) else Editing board
    Finished snapshot -> Finished snapshot
  NewBoardClicked -> H.modify_ case _ of
    Onboarding step -> Onboarding step
    Choosing -> Choosing
    Editing board -> Editing board
    Finished _ -> Choosing

render :: forall m. MonadAff m => Screen -> H.ComponentHTML Action Slots m
render = case _ of
  Onboarding step -> OnboardingChanged <$> Onboarding.render step
  Choosing -> HH.div_
    [ render (Onboarding top)
    , HH.slot (Proxy :: Proxy "setup") unit Setup.component unit SetupFinished
    ]
  Editing board -> House.renderDraft { change: HouseChanged, finish: FinishClicked } board
  Finished snapshot -> House.renderSnapshot NewBoardClicked snapshot
