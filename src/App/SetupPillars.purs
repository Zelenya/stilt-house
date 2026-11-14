module App.SetupPillars (Output(..), component) where

import Prelude

import App.Pillars (PillarId, Pillars(..))
import App.Pillars as Pillars
import App.UI.Button as Button
import App.UI.Choice (Choice)
import App.UI.Choice as Choice
import App.UI.ChoiceField as ChoiceField
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Data.Traversable (traverse)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event (Event, EventType(..), preventDefault)
import Web.HTML.HTMLDialogElement as Dialog

data Output = Confirmed (Pillars Choice) | Cancelled

type State = { names :: Pillars (Maybe Choice) }

data Action
  = Initialized
  | PillarChanged PillarId Choice
  | FormSubmitted Event
  | CancelRequested

component :: forall query m. MonadAff m => H.Component query Unit Output m
component = H.mkComponent
  { initialState: const initialState
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialized
      }
  }

initialState :: State
initialState =
  { names: Pillars { first: Nothing, second: Nothing, third: Nothing, fourth: Nothing } }

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Initialized -> do
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) \dialog -> H.liftEffect (Dialog.showModal dialog)
  PillarChanged target choice -> H.modify_ \state ->
    state { names = Pillars.modify target (const (Just choice)) state.names }
  FormSubmitted event -> do
    H.liftEffect (preventDefault event)
    state <- H.get
    for_ (chosenNames state) (H.raise <<< Confirmed)
  CancelRequested -> H.raise Cancelled

pillarOptions :: Array String
pillarOptions =
  [ "Energy"
  , "Family"
  , "Love life"
  , "Work"
  , "Study"
  , "Health"
  , "Food"
  , "Joy"
  , "Hobbies"
  , "Rest"
  , "Relationships"
  , "Money"
  , "Loss"
  ]

canConfirm :: State -> Boolean
canConfirm = isJust <<< chosenNames

chosenNames :: State -> Maybe (Pillars Choice)
chosenNames = traverse validate <<< _.names
  where
  validate choice = choice >>= \value ->
    if Choice.valid pillarOptions value then Just value else Nothing

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "pillar-setup"

render :: forall m. State -> H.ComponentHTML Action () m
render state = HH.dialog
  [ HP.ref dialogRef
  , HP.class_
      ( HH.ClassName
          "w-[360px] max-w-[calc(100%_-_32px)] max-h-[calc(100%_-_32px)] overflow-auto border border-solid border-[#aaa] p-5"
      )
  , HP.attr (HH.AttrName "aria-labelledby") "setup-title"
  , HE.handler (EventType "cancel") (const CancelRequested)
  ]
  [ HH.form [ HE.onSubmit FormSubmitted ]
      [ HH.h2 [ HP.id "setup-title" ] [ HH.text "Choose four pillars" ]
      , HH.p [ HP.id "setup-description" ] [ HH.text "What needs your attention right now?" ]
      , HH.div [ HP.class_ (HH.ClassName "mb-5 grid gap-3") ]
          $ Pillars.entries state.names <#> \{ id, value } -> ChoiceField.render
              { id: "pillar-" <> show (Pillars.number id)
              , label: "Pillar " <> show (Pillars.number id)
              , value
              , options: pillarOptions
              , onChange: PillarChanged id
              }
      , HH.div [ HP.class_ (HH.ClassName "flex flex-wrap items-center gap-2") ]
          [ HH.button [ HP.type_ HP.ButtonSubmit, HP.disabled (not $ canConfirm state) ]
              [ HH.text "Create" ]
          , Button.render "Cancel" CancelRequested
          ]
      ]
  ]
