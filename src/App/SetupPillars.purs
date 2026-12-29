module App.SetupPillars (Mode(..), Query(..), Output(..), component) where

import Prelude

import App.Pillars (PillarId, Pillars(..))
import App.Pillars as Pillars
import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.Combobox as Combobox
import App.UI.Icon as Icon
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isNothing)
import Data.String.Common (toLower, trim)
import Data.Traversable (traverse)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Type.Proxy (Proxy(..))
import Web.Event.Event (EventType(..))
import Web.HTML.HTMLDialogElement as Dialog
import Web.HTML.HTMLElement as HTMLElement

data Mode = FirstHouse | ReplacementHouse

data Query a = Focus a

data Output = Confirmed (Pillars String) | Cancelled | HelpRequested

type Slots = (choice :: forall query. H.Slot query Combobox.Value PillarId)

type State = { names :: Pillars Combobox.Value, mode :: Mode }

data Action
  = Initialized
  | PillarChanged PillarId Combobox.Value
  | ConfirmClicked
  | CancelRequested
  | HelpClicked

component :: forall m. MonadAff m => H.Component Query Mode Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , handleQuery = handleQuery
      , initialize = Just Initialized
      }
  }

initialState :: Mode -> State
initialState mode =
  { names: Pillars { first: blank, second: blank, third: blank, fourth: blank }
  , mode
  }
  where
  blank = Combobox.Editing ""

handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM State Action Slots Output m (Maybe a)
handleQuery = case _ of
  Focus reply -> do
    heading <- H.getHTMLElementRef headingRef
    for_ heading (H.liftEffect <<< HTMLElement.focus)
    pure (Just reply)

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Initialized -> withDialog Dialog.showModal
  HelpClicked -> H.raise HelpRequested
  PillarChanged target value ->
    H.modify_ \state -> state { names = Pillars.modify target (const value) state.names }
  ConfirmClicked -> do
    { names } <- H.get
    for_ (validateNames names) (H.raise <<< Confirmed)
  CancelRequested -> do
    withDialog (Dialog.close Nothing)
    H.raise Cancelled
  where
  withDialog use = do
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) (H.liftEffect <<< use)

validateNames :: Pillars Combobox.Value -> Maybe (Pillars String)
validateNames names
  | hasDuplicateNames names = Nothing
  | otherwise = traverse nonEmpty (map (trim <<< Combobox.valueText) names)
      where
      nonEmpty name = if name == "" then Nothing else Just name

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "pillar-setup"

headingRef :: H.RefLabel
headingRef = H.RefLabel "pillar-setup-heading"

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state = case state.mode of
  FirstHouse -> HH.main
    [ css "grid min-h-[calc(100dvh_-_2_*_var(--page-margin))] place-items-center max-sm:-mx-3" ]
    [ HH.div [ css ("w-full " <> panel) ] content ]
  ReplacementHouse -> HH.dialog
    [ HP.ref dialogRef
    , css ("w-[calc(100%_-_1.5rem)] max-h-[calc(100%_-_2rem)] overflow-visible [@media(max-height:38rem)]:overflow-auto " <> panel)
    , ARIA.labelledBy "setup-title"
    , HE.handler (EventType "cancel") (const CancelRequested)
    ]
    content
  where
  panel = "board-panel max-w-lg px-3 py-5 sm:px-6"

  content = [ heading, fields, actions ]

  heading = HH.header [ css "@container relative mb-4 pr-7 sm:pr-10" ]
    [ HH.h1
        [ css "m-0 text-balance text-[clamp(1.03125rem,5.5cqi,1.4375rem)] focus:outline-none"
        , HP.id "setup-title"
        , HP.ref headingRef
        , HP.tabIndex (-1)
        , HP.attr (HH.AttrName "autofocus") ""
        ]
        [ HH.text "What are the 4 areas you'd like to focus on?" ]
    , HH.div [ css "absolute top-1/2 -right-1.5 -translate-y-1/2 sm:right-0" ]
        [ Button.icon Button.Secondary
            [ ARIA.hasPopup "dialog", HE.onClick (const HelpClicked) ]
            Icon.Help
            "Help"
        ]
    ]

  fields = HH.div [ css "grid gap-2" ] (renderPillar <$> Pillars.entries state.names)

  actions = HH.div [ css "mt-4 flex flex-wrap items-center justify-end gap-2" ] $ case state.mode of
    FirstHouse -> [ confirmButton "Create house" ]
    ReplacementHouse -> [ cancelButton, confirmButton "Replace house" ]

  cancelButton = Button.text Button.Secondary [ HE.onClick (const CancelRequested) ] "Keep current house"

  confirmButton = Button.text Button.Primary
    [ HP.disabled (isNothing $ validateNames state.names)
    , HE.onClick (const ConfirmClicked)
    ]

  renderPillar { id, value } = HH.slot (Proxy :: Proxy "choice") id Combobox.component
    { id: "pillar-" <> number
    , label: "Pillar " <> number
    , listLabel: "Suggestions for pillar " <> number
    , placeholder: "Pillar name"
    , maxLength: 32
    , validate
    , value
    , options: Array.filter (isNothing <<< validate) pillarOptions
    }
    (PillarChanged id)
    where
    number = show (Pillars.number id)
    takenNames = selectedNameKeys (Pillars.modify id (const $ Combobox.Editing "") state.names)
    validate name = if Array.elem (pillarNameKey name) takenNames then Just "duplicate" else Nothing

hasDuplicateNames :: Pillars Combobox.Value -> Boolean
hasDuplicateNames names = Array.length keys /= Array.length (Array.nub keys)
  where
  keys = selectedNameKeys names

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
