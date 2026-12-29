module App.UI.Combobox (Input, Value(..), component, valueText) where

import Prelude

import App.UI.CSS (css)
import App.UI.Icon as Icon
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String.CodeUnits as CodeUnits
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
  , listLabel :: String
  , placeholder :: String
  , maxLength :: Int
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

data NavigationKey = ArrowKey Direction | TabKey

data Action
  = Received Input
  | Opened
  | Typed String
  | Blurred
  | CaretMoved
  | Navigated NavigationKey Event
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
  Blurred -> closeMenu
  CaretMoved -> H.modify_ \state -> case state.popup of
    Closed -> state
    Open Nothing -> state
    Open (Just _) -> state { popup = Open Nothing }
  Navigated key event -> do
    { input, popup } <- H.get
    let
      { options } = matchNames input
      next direction = (Open <<< Just) <$> move direction options popup
      nextPopup = case key of
        ArrowKey direction -> next direction
        TabKey -> case popup of
          Closed -> Nothing
          Open _ -> do
            moved <- next Down
            if moved == popup then Nothing else Just moved
    for_ nextPopup \selection -> do
      H.liftEffect (preventDefault event)
      when (selection /= popup) do
        H.modify_ _ { popup = selection }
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
  presets = Array.filter (CodeUnits.contains (Pattern query) <<< matchKey) input.options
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
    "ArrowLeft" -> Just CaretMoved
    "ArrowRight" -> Just CaretMoved
    _ | Keyboard.shiftKey key -> Nothing
    "Tab" -> Just (Navigated TabKey event)
    "ArrowUp" -> Just (Navigated (ArrowKey Up) event)
    "ArrowDown" -> Just (Navigated (ArrowKey Down) event)
    "Enter" -> Just (Accepted event)
    "Escape" -> Just (Dismissed event)
    _ -> Nothing

render :: forall m. State -> H.ComponentHTML Action () m
render { input, popup } = HH.div
  [ css ("board-field relative flex min-h-10 min-w-0 items-center gap-1.5 pr-2.5 " <> outline) ]
  [ HH.input $
      [ HP.id input.id
      , css "flex-1 self-stretch rounded-[inherit] border-0 bg-transparent pr-0 pl-2.5 text-inherit placeholder:text-board-muted focus:outline-none"
      , HP.required true
      , HP.prop (HH.PropName "maxLength") input.maxLength
      , HP.value name
      , HP.placeholder input.placeholder
      , HP.autocomplete HP.AutocompleteOff
      , ARIA.role "combobox"
      , ARIA.label input.label
      , ARIA.describedBy (countId <> " " <> statusId)
      , ARIA.autoComplete "list"
      , ARIA.expanded (show open)
      , HE.onClick (const Opened)
      , HE.onValueInput Typed
      , HE.onBlur (const Blurred)
      , HE.handler' (EventType "keydown") keyAction
      ]
        <> (if open then [ ARIA.controls listId ] else [])
        <> Array.fromFoldable (ARIA.activeDescendant <<< optionId <$> activeIndex)
        <> (if isJust validationError then [ ARIA.invalid "true" ] else [])
  , HH.span
      [ HP.id statusId
      , ARIA.role "status"
      , css "sr-only"
      ]
      [ HH.text (fromMaybe (if atLimit then "Character limit reached" else "") validationError) ]
  , HH.label
      [ HP.for input.id, HP.id countId, css ("board-support shrink-0 cursor-text tabular-nums " <> counterStyle) ]
      [ HH.span [ ARIA.hidden "true" ] [ HH.text (show used <> "/" <> show input.maxLength) ]
      , HH.span [ css "sr-only" ] [ HH.text (show used <> " of " <> show input.maxLength <> " used") ]
      ]
  , case validationError of
      Nothing -> HH.text ""
      Just message -> HH.label
        [ HP.for input.id
        , css "grid shrink-0 cursor-text place-items-center text-board-danger"
        , HP.title message
        , ARIA.hidden "true"
        ]
        [ Icon.render Icon.Alert ]
  , if open then
      HH.ul
        [ HP.id listId
        , ARIA.role "listbox"
        , ARIA.label input.listLabel
        , css "absolute -inset-x-px top-full z-10 m-0 mt-1 max-h-36 list-none overflow-y-auto rounded-lg border border-solid border-board-divider bg-board-surface p-1 shadow-board"
        ]
        (Array.mapWithIndex renderOption options)
    else HH.text ""
  ]
  where
  { options, customName } = matchNames input
  open = expanded options popup
  activeIndex = highlightedIndex options popup
  name = valueText input.value
  used = CodeUnits.length name
  atLimit = used >= input.maxLength
  counterStyle
    | input.maxLength - used > 5 = "sr-only"
    | atLimit = "font-semibold text-board-danger"
    | otherwise = "text-board-muted"
  countId = input.id <> "-count"
  validationError = case input.value of
    Editing _ -> input.validate name
    Committed _ -> Nothing
  outline = if isJust validationError then "outline-2 outline-solid -outline-offset-2 outline-board-danger has-focus-visible:outline-3" else "has-focus-visible:focus-ring"
  statusId = input.id <> "-status"
  listId = input.id <> "-options"
  optionId index = listId <> "-" <> show index

  renderOption index option = HH.li
    ( [ HP.id (optionId index)
      , ARIA.role "option"
      , ARIA.selected (show selected)
      , css "cursor-pointer wrap-anywhere rounded px-2 py-1 aria-selected:bg-accent-surface aria-selected:shadow-[inset_3px_0_var(--color-accent)] aria-[selected=false]:hover:bg-board-subtle forced-colors:aria-selected:outline-2"
      , HE.handler (EventType "mousedown") OptionPressed
      , HE.onClick (const (OptionChosen option))
      ] <> (if selected then [ HP.ref activeOptionRef ] else [])
    )
    [ HH.text (if Just option == customName then "Use “" <> option <> "”" else option) ]
    where
    selected = activeIndex == Just index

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
