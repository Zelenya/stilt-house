module App.SetupPillars (Output(..), component) where

import Prelude

import App.Pillars (PillarId, Pillars(..))
import App.Pillars as Pillars
import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.Choice (Choice)
import App.UI.Choice as Choice
import App.UI.ChoiceField as ChoiceField
import Data.Array as Array
import Data.Either (Either(..), isLeft, note)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.Common (toLower, trim)
import Data.Traversable (traverse)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event (EventType(..))
import Web.HTML.HTMLDialogElement as Dialog

data Output = Confirmed (Pillars String) | Cancelled

type State = { names :: Pillars (Maybe Choice), replacing :: Boolean }

data Action
  = Initialized
  | PillarChanged PillarId Choice
  | PillarCommitted PillarId Choice
  | ReplaceClicked
  | CancelRequested

component :: forall query m. MonadAff m => H.Component query Boolean Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialized
      }
  }

initialState :: Boolean -> State
initialState replacing =
  { names: Pillars { first: Nothing, second: Nothing, third: Nothing, fourth: Nothing }
  , replacing
  }

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Initialized -> do
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) \dialog -> H.liftEffect (Dialog.showModal dialog)
  PillarChanged target choice -> H.modify_ (setName target choice)
  PillarCommitted target choice -> do
    state <- H.modify (setName target choice)
    unless state.replacing $ for_ (validateNames state.names) (H.raise <<< Confirmed)
  ReplaceClicked -> do
    { names } <- H.get
    for_ (validateNames names) (H.raise <<< Confirmed)
  CancelRequested -> H.raise Cancelled

setName :: PillarId -> Choice -> State -> State
setName target choice state = state
  { names = Pillars.modify target (const (Just choice)) state.names }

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

data NameError = DuplicateNames | InvalidName

validateNames :: Pillars (Maybe Choice) -> Either NameError (Pillars String)
validateNames names =
  if Array.length keys /= Array.length (Array.nub keys) then Left DuplicateNames
  else note InvalidName (traverse validate names)
  where
  keys = selectedNameKeys names
  validate choice = choice >>= \value ->
    if Choice.valid pillarOptions value then Just (Choice.text value) else Nothing

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "pillar-setup"

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  if state.replacing then
    HH.dialog
      [ HP.ref dialogRef
      , css "w-[360px] max-w-[calc(100%_-_32px)] max-h-[calc(100%_-_32px)] overflow-auto border border-solid border-[#aaa] p-5"
      , HP.attr (HH.AttrName "aria-labelledby") "setup-title"
      , HE.handler (EventType "cancel") (const CancelRequested)
      ]
      fields
  else HH.main [ css "max-w-[360px]" ] fields
  where
  fields =
    [ HH.h1 [ HP.id "setup-title" ] [ HH.text "Choose four pillars" ]
    , if state.replacing then HH.text ""
      else HH.p_ [ HH.text "Press Enter or leave the field to confirm a custom name." ]
    , HH.div [ css "mb-5 grid gap-3" ]
        $ Pillars.entries state.names <#> \{ id, value } -> ChoiceField.render
            { id: "pillar-" <> show (Pillars.number id)
            , label: "Pillar " <> show (Pillars.number id)
            , value
            , options: availableOptions id value
            , onChange: PillarChanged id
            , onCommit: PillarCommitted id
            }
    , case validation of
        Left DuplicateNames ->
          HH.p [ HP.attr (HH.AttrName "role") "status" ] [ HH.text "Each pillar needs a different name." ]
        Left InvalidName -> HH.text ""
        Right _ -> HH.text ""
    , if state.replacing then
        HH.div_
          [ HH.p_ [ HH.text "The new house will replace your current pillars and notes." ]
          , HH.div [ css "flex flex-wrap items-center gap-2" ]
              [ HH.button
                  [ HP.type_ HP.ButtonButton
                  , HP.disabled (isLeft validation)
                  , HE.onClick (const ReplaceClicked)
                  ]
                  [ HH.text "Replace house" ]
              , Button.render "Cancel" CancelRequested
              ]
          ]
      else HH.text ""
    ]
  validation = validateNames state.names

  availableOptions id value = Array.filter available pillarOptions
    where
    taken = selectedNameKeys (Pillars.modify id (const Nothing) state.names)
    available option = value == Just (Choice.Preset option) || not (Array.elem (nameKey option) taken)

selectedNameKeys :: Pillars (Maybe Choice) -> Array String
selectedNameKeys names = Array.fromFoldable names
  # Array.mapMaybe (map (nameKey <<< Choice.text))
  # Array.filter (_ /= "")

nameKey :: String -> String
nameKey = toLower <<< trim
