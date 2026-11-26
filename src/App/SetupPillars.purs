module App.SetupPillars (Query(..), Output(..), component) where

import Prelude

import App.Pillars (PillarId, Pillars(..))
import App.Pillars as Pillars
import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.Combobox as Combobox
import Data.Array as Array
import Data.Foldable (all, for_)
import Data.Maybe (Maybe(..), isNothing)
import Data.String.Common (toLower, trim)
import Data.Traversable (traverse)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import Web.Event.Event (EventType(..))
import Web.HTML.HTMLDialogElement as Dialog
import Web.HTML.HTMLElement as HTMLElement

data Query a = Focus a
data Output = Confirmed (Pillars String) | Cancelled

type Slots = (choice :: forall query. H.Slot query Combobox.Value PillarId)

type State = { names :: Pillars Combobox.Value, replacing :: Boolean }

data Action
  = Initialized
  | PillarChanged PillarId Combobox.Value
  | ReplaceClicked
  | CancelRequested

component :: forall m. MonadAff m => H.Component Query Boolean Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , handleQuery = handleQuery
      , initialize = Just Initialized
      }
  }

initialState :: Boolean -> State
initialState replacing =
  { names: Pillars { first: blank, second: blank, third: blank, fourth: blank }
  , replacing
  }
  where
  blank = Combobox.Editing ""

handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM State Action Slots Output m (Maybe a)
handleQuery = case _ of
  Focus reply -> do
    heading <- H.getHTMLElementRef headingRef
    for_ heading \element -> H.liftEffect do
      HTMLElement.setTabIndex (-1) element
      HTMLElement.focus element
    pure (Just reply)

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Initialized -> do
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) \dialog -> H.liftEffect (Dialog.showModal dialog)
  PillarChanged target value -> do
    state <- H.modify \state -> state { names = Pillars.modify target (const value) state.names }
    when (not state.replacing && all isCommitted state.names) $
      for_ (validateNames state.names) (H.raise <<< Confirmed)
  ReplaceClicked -> do
    { names } <- H.get
    for_ (validateNames names) (H.raise <<< Confirmed)
  CancelRequested -> H.raise Cancelled
  where
  isCommitted :: Combobox.Value -> Boolean
  isCommitted = case _ of
    Combobox.Editing _ -> false
    Combobox.Committed _ -> true

validateNames :: Pillars Combobox.Value -> Maybe (Pillars String)
validateNames names =
  if Array.length keys /= Array.length (Array.nub keys) then Nothing
  else traverse nonEmpty (map (trim <<< Combobox.valueText) names)
  where
  keys = selectedNameKeys names
  nonEmpty name = if name == "" then Nothing else Just name

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "pillar-setup"

headingRef :: H.RefLabel
headingRef = H.RefLabel "pillar-setup-heading"

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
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
    [ HH.h1 [ css "focus:outline-none", HP.id "setup-title", HP.ref headingRef ] [ HH.text "Choose four pillars" ]
    , if state.replacing then HH.text ""
      else HH.p_ [ HH.text "Press Enter or leave the field to confirm a typed name." ]
    , HH.div [ css "mb-5 grid gap-3" ]
        $ renderPillar <$> Pillars.entries state.names
    , if state.replacing then
        HH.div_
          [ HH.p_ [ HH.text "The new house will replace your current pillars and notes." ]
          , HH.div [ css "flex flex-wrap items-center gap-2" ]
              [ HH.button
                  [ HP.type_ HP.ButtonButton
                  , HP.disabled (isNothing $ validateNames state.names)
                  , HE.onClick (const ReplaceClicked)
                  ]
                  [ HH.text "Replace house" ]
              , Button.render "Cancel" CancelRequested
              ]
          ]
      else HH.text ""
    ]

  renderPillar { id, value } = HH.slot (Proxy :: Proxy "choice") id Combobox.component
    { id: "pillar-" <> number
    , label: "Pillar " <> number
    , value
    , options: Array.filter (isNothing <<< validate) pillarOptions
    , validate
    }
    (PillarChanged id)
    where
    number = show (Pillars.number id)
    takenNames = selectedNameKeys (Pillars.modify id (const $ Combobox.Editing "") state.names)
    validate name =
      if Array.elem (pillarNameKey name) takenNames then Just "Already selected"
      else Nothing

selectedNameKeys :: Pillars Combobox.Value -> Array String
selectedNameKeys names = Array.fromFoldable names
  # map (pillarNameKey <<< Combobox.valueText)
  # Array.filter (_ /= "")

pillarNameKey :: String -> String
pillarNameKey = toLower <<< trim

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
