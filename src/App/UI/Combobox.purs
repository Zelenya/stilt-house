module App.UI.Combobox (Input, Value(..), component, valueText) where

import Prelude

import App.UI.CSS (css)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String.CodeUnits (contains)
import Data.String.Common (toLower, trim)
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.Event.Event (Event, EventType(..), preventDefault, stopPropagation)
import Web.UIEvent.KeyboardEvent as Keyboard

type State = { input :: Input, popup :: Popup }

type Input =
  { id :: String
  , label :: String
  , options :: Array String
  , validate :: String -> Maybe String
  , value :: Value
  }

data Value = Editing String | Committed String
  derive (Eq)

valueText :: Value -> String
valueText = case _ of
  Editing value -> value
  Committed value -> value

data Popup = Closed | Open (Maybe String)
  derive (Eq)

data Direction = Up | Down

data Action
  = Received Input
  | Opened
  | Typed String
  | Blurred
  | Tabbed
  | CaretMoved
  | Navigated Direction Event
  | Accepted Event
  | Dismissed Event
  | OptionPressed Event
  | OptionChosen String

component :: forall query m. MonadEffect m => H.Component query Input Value m
component = H.mkComponent
  { initialState: \input -> { input, popup: Closed }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Received
      }
  }

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM State Action () Value m Unit
handleAction = case _ of
  Received input -> H.modify_ _ { input = input }
  Opened -> H.modify_ _ { popup = Open Nothing }
  Typed text -> setValue (Editing text) (Open Nothing)
  Blurred -> do
    { input } <- H.get
    case input.value of
      Editing _ -> maybe closeMenu commit (matchNames input).typedName
      Committed _ -> closeMenu
  Tabbed -> closeMenu
  CaretMoved -> H.modify_ \state -> case state.popup of
    Closed -> state
    Open Nothing -> state
    Open (Just _) -> state { popup = Open Nothing }
  Navigated direction event -> do
    { input, popup } <- H.get
    let
      { options } = matchNames input
      next = Open (move direction options popup)
    unless (Array.null options) do
      H.liftEffect (preventDefault event)
      when (next /= popup) do
        H.modify_ _ { popup = next }
        option <- H.getRef activeOptionRef
        for_ option (H.liftEffect <<< revealOption)
  Accepted event -> do
    { input, popup } <- H.get
    let
      { options, typedName } = matchNames input
      activeName = highlightedIndex options popup >>= Array.index options
    for_ (maybe typedName Just activeName) \name -> do
      H.liftEffect (preventDefault event)
      commit name
  Dismissed event -> do
    { input, popup } <- H.get
    when (expanded (matchNames input).options popup) do
      H.liftEffect do
        preventDefault event
        stopPropagation event
      closeMenu
  OptionPressed event -> H.liftEffect (preventDefault event)
  OptionChosen name -> commit name
  where
  closeMenu = H.modify_ _ { popup = Closed }
  setValue value popup = do
    H.modify_ \state -> { input: state.input { value = value }, popup }
    H.raise value
  commit name = do
    { input } <- H.get
    let value = Committed name
    if input.value == value || isJust (input.validate name) then closeMenu
    else setValue value Closed

matchKey :: String -> String
matchKey = toLower <<< trim

matchNames :: Input -> { options :: Array String, customName :: Maybe String, typedName :: Maybe String }
matchNames input =
  { options: presets <> Array.fromFoldable customName
  , customName
  , typedName: maybe customName Just exact
  }
  where
  name = trim (valueText input.value)
  query = toLower name
  presets = Array.filter (contains (Pattern query) <<< matchKey) input.options
  valid = name /= "" && isNothing (input.validate name)
  exact = if valid then Array.find (\option -> matchKey option == query) presets else Nothing
  customName = if valid && isNothing exact then Just name else Nothing

expanded :: Array String -> Popup -> Boolean
expanded options = case _ of
  Closed -> false
  Open _ -> not (Array.null options)

highlightedIndex :: Array String -> Popup -> Maybe Int
highlightedIndex options = case _ of
  Closed -> Nothing
  Open name -> name >>= \value -> Array.elemIndex value options

move :: Direction -> Array String -> Popup -> Maybe String
move direction options popup = Array.index options nextIndex
  where
  currentIndex = highlightedIndex options popup
  lastIndex = Array.length options - 1
  nextIndex = case direction of
    Up -> max 0 (maybe lastIndex (_ - 1) currentIndex)
    Down -> min lastIndex (maybe 0 (_ + 1) currentIndex)

keyAction :: Event -> Maybe Action
keyAction event = do
  key <- Keyboard.fromEvent event
  if Keyboard.isComposing key || Keyboard.altKey key || Keyboard.ctrlKey key || Keyboard.metaKey key then
    Nothing
  else case Keyboard.key key of
    "Tab" -> Just Tabbed
    "ArrowLeft" -> Just CaretMoved
    "ArrowRight" -> Just CaretMoved
    _ | Keyboard.shiftKey key -> Nothing
    "ArrowUp" -> Just (Navigated Up event)
    "ArrowDown" -> Just (Navigated Down event)
    "Enter" -> Just (Accepted event)
    "Escape" -> Just (Dismissed event)
    _ -> Nothing

render :: forall m. State -> H.ComponentHTML Action () m
render { input, popup } = HH.div [ css "grid min-w-0 gap-1" ]
  [ HH.label [ HP.for input.id ] [ HH.text input.label ]
  , HH.div [ css "relative" ]
      [ HH.input $
          [ HP.id input.id
          , css "focus:outline-2 focus:outline-offset-2 focus:outline-[#53685a]"
          , HP.required true
          , HP.value name
          , HP.placeholder "Choose or type a name"
          , HP.autocomplete HP.AutocompleteOff
          , ARIA.role "combobox"
          , ARIA.autoComplete "list"
          , ARIA.expanded (show open)
          , HE.onClick (const Opened)
          , HE.onValueInput Typed
          , HE.onBlur (const Blurred)
          , HE.handler' (EventType "keydown") keyAction
          ]
            <> (if open then [ ARIA.controls listId ] else [])
            <> Array.fromFoldable (ARIA.activeDescendant <<< optionId <$> activeIndex)
            <> (if invalid then [ ARIA.invalid "true" ] else [])
            <> (if isJust fieldMessage then [ ARIA.describedBy messageId ] else [])
      , if open then
          HH.ul
            [ HP.id listId
            , ARIA.role "listbox"
            , ARIA.label input.label
            , css "absolute inset-x-0 top-full z-10 m-0 mt-1 max-h-48 list-none overflow-y-auto rounded border border-solid border-[#ccc] bg-white p-1 shadow-sm"
            ]
            (Array.mapWithIndex renderOption options)
        else HH.text ""
      ]
  , case fieldMessage of
      Nothing -> HH.text ""
      Just message -> HH.p [ HP.id messageId, ARIA.role "status", css messageClass ] [ HH.text message ]
  ]
  where
  { options, customName, typedName } = matchNames input
  open = expanded options popup
  activeIndex = highlightedIndex options popup
  name = valueText input.value
  validationError = case input.value of
    Editing _ -> input.validate (trim name)
    Committed _ -> Nothing
  invalid = isJust validationError
  fieldMessage = case input.value of
    Editing _
      | not open && isJust typedName -> Just "Press Enter to confirm."
      | otherwise -> validationError
    Committed _ -> Nothing
  messageClass = if invalid then "m-0 text-sm text-red-700" else "m-0 text-sm"
  listId = input.id <> "-options"
  messageId = input.id <> "-message"
  optionId index = listId <> "-" <> show index

  renderOption index option = HH.li
    ( [ HP.id (optionId index)
      , ARIA.role "option"
      , ARIA.selected (show selected)
      , css ("cursor-pointer wrap-anywhere rounded px-2 py-1 " <> highlightClass)
      , HE.handler (EventType "mousedown") OptionPressed
      , HE.onClick (const (OptionChosen option))
      ] <> (if selected then [ HP.ref activeOptionRef ] else [])
    )
    [ HH.text (if Just option == customName then "Use “" <> option <> "”" else option) ]
    where
    selected = activeIndex == Just index
    highlightClass = if selected then "bg-blue-100" else "hover:bg-neutral-100"

activeOptionRef :: H.RefLabel
activeOptionRef = H.RefLabel "active-option"

revealOption :: Element.Element -> Effect Unit
revealOption option = revealInParents option
  where
  revealInParents element = do
    parent <- Node.parentElement (Element.toNode element)
    for_ parent \container -> do
      height <- Element.clientHeight container
      contentHeight <- Element.scrollHeight container
      when (contentHeight > height) do
        containerBounds <- Element.getBoundingClientRect container
        border <- Element.clientTop container
        bounds <- Element.getBoundingClientRect option
        let
          top = if Element.localName container == "html" then 0.0 else containerBounds.top + border
          bottom = top + height
          offset
            | bounds.height > height || bounds.top < top = bounds.top - top
            | otherwise = max 0.0 (bounds.bottom - bottom)
        when (offset /= 0.0) do
          current <- Element.scrollTop container
          Element.setScrollTop (current + offset) container
      revealInParents container
