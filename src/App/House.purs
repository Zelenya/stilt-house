module App.House
  ( Weight(..)
  , Note
  , Pillar
  , Draft
  , Finished(..)
  , Board(..)
  , Query(..)
  , Output(..)
  , component
  ) where

import Prelude

import App.Help as Help
import App.Pillars (PillarId, Pillars)
import App.Pillars as Pillars
import App.SetupPillars as Setup
import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.HouseIllustration as Illustration
import App.UI.Icon as Icon
import Data.Array as Array
import Data.Foldable (all, any, for_)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String.Common (toLower, trim)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Halogen.Query.Event (eventListener)
import Type.Proxy (Proxy(..))
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.ParentNode (QuerySelector(..))
import Web.Event.Event (Event, preventDefault, target)
import Web.HTML as HTML
import Web.HTML.HTMLDialogElement as Dialog
import Web.HTML.HTMLDocument as Document
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.HTMLInputElement as Input
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent.EventTypes (click)
import Yoga.JSON (class ReadForeign, class WriteForeign)
import Yoga.JSON.Generics.EnumSumRep as Enum

data Weight = Normal | Heavy
  derive (Eq, Generic)

instance ReadForeign Weight where
  readImpl = Enum.genericReadForeignEnum weightJsonOptions

instance WriteForeign Weight where
  writeImpl = Enum.genericWriteForeignEnum weightJsonOptions

weightJsonOptions :: Enum.Options
weightJsonOptions = { toConstructorName: toLower }

type Note = { text :: String, weight :: Weight }
type Pillar = { name :: String, notes :: Array Note }
type Draft = Pillars Pillar

newtype Finished = Finished (Pillars Pillar)

data Board = DraftBoard Draft | FinishedBoard Finished

data Action
  = Initialized
  | PageClicked { document :: Node.Node, clicked :: Element.Element }
  | SetupEvent Setup.Output
  | NoteSubmitted PillarId Event
  | NoteOpened NotePosition
  | NoteClosed (Maybe Event)
  | NoteChanged String
  | WeightChanged NotePosition Weight
  | NoteRemoved
  | FinishClicked
  | ReflectionClicked
  | BackClicked
  | EscapePressed Element.Element
  | FinishConfirmed
  | RestartClicked
  | PrintClicked
  | HelpClicked

type NotePosition = { pillarId :: PillarId, index :: Int }

data NoteCardMode = Collapsed | Expanded

type Slots =
  ( setup :: H.Slot Setup.Query Setup.Output Unit
  , help :: H.Slot Help.Query Void Unit
  )

data Screen
  = Choosing (Maybe Board)
  | Showing Board (Maybe NotePosition)
  | Reflecting Draft

data DraftMode = Writing (Maybe NotePosition) | Reviewing

data Query a = Focus a

data Output = Saved | SaveFailed

component :: forall m. MonadAff m => (Board -> Effect Output) -> H.Component Query (Maybe Board) Output m
component save = H.mkComponent
  { initialState: maybe (Choosing Nothing) (\board -> Showing (discardBlankNotes board) Nothing)
  , render
  , eval: H.mkEval H.defaultEval
      { initialize = Just Initialized
      , handleAction = handleAction save
      , handleQuery = handleQuery
      }
  }
  where
  discardBlankNotes :: Board -> Board
  discardBlankNotes = case _ of
    DraftBoard draft -> DraftBoard $ draft <#> \pillar ->
      pillar { notes = Array.filter hasText pillar.notes }
    FinishedBoard finished -> FinishedBoard finished

handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM Screen Action Slots Output m (Maybe a)
handleQuery = case _ of
  Focus reply -> do
    screen <- H.get
    case screen of
      Choosing _ -> H.tell (Proxy :: _ "setup") unit Setup.Focus
      Showing _ _ -> pure unit
      Reflecting _ -> pure unit
    pure (Just reply)

handleAction
  :: forall m
   . MonadAff m
  => (Board -> Effect Output)
  -> Action
  -> H.HalogenM Screen Action Slots Output m Unit
handleAction save action = do
  screen <- H.get
  case action, screen of
    Initialized, _ -> do
      document <- H.liftEffect (HTML.window >>= Window.document)
      void $ H.subscribe $ eventListener click (Document.toEventTarget document) \event -> do
        clicked <- target event >>= Element.fromEventTarget
        pure (PageClicked { document: Document.toNode document, clicked })
      void $ H.subscribe $ eventListener keydown (Document.toEventTarget document) \event -> do
        key <- Keyboard.fromEvent event
        if Keyboard.key key == "Escape" && not (Keyboard.isComposing key) then
          EscapePressed <$> (target event >>= Element.fromEventTarget)
        else Nothing
    EscapePressed element, Reflecting draft -> do
      dialog <- H.liftEffect (Element.closest (QuerySelector "dialog[open]") element)
      when (isNothing dialog) (returnToWriting draft)
    PageClicked { document, clicked }, Showing board (Just _) -> do
      -- Opening a draft note replaces the clicked card before this event reaches the document.
      attached <- H.liftEffect (Node.contains document $ Element.toNode clicked)
      when attached do
        note <- H.liftEffect (Element.closest (QuerySelector ".house-note, .house-note-editor") clicked)
        when (isNothing note) (H.put $ Showing board Nothing)
    SetupEvent (Setup.Confirmed names), Choosing _ -> do
      for_ (Pillars.entries names) \{ id } -> do
        field <- getNoteInput id
        for_ field (H.liftEffect <<< Input.setValue "")
      saveBoard (DraftBoard $ newDraft names) Nothing
    SetupEvent Setup.Cancelled, Choosing previous ->
      for_ previous \board -> H.put (Showing board Nothing)
    SetupEvent Setup.HelpRequested, Choosing _ ->
      H.tell (Proxy :: _ "help") unit (Help.Open Help.PickingPillars)
    RestartClicked, Showing board _ ->
      H.put (Choosing $ Just board)
    PrintClicked, Showing (FinishedBoard _) _ ->
      H.liftEffect (HTML.window >>= Window.print)
    HelpClicked, Reflecting _ ->
      H.tell (Proxy :: _ "help") unit (Help.Open Help.Reflection)
    HelpClicked, Showing _ _ ->
      H.tell (Proxy :: _ "help") unit (Help.Open Help.About)
    NoteSubmitted pillarId event, Showing (DraftBoard draft) openNote -> do
      H.liftEffect (preventDefault event)
      field <- getNoteInput pillarId
      for_ field \input -> do
        text <- H.liftEffect (trim <$> Input.value input)
        let canSubmit { id, value } = id == pillarId && canAddNote value
        when (text /= "" && any canSubmit (Pillars.entries draft)) do
          let addNote pillar = pillar { notes = Array.snoc pillar.notes { text, weight: Normal } }
          saveBoard (DraftBoard $ Pillars.modify pillarId addNote draft) openNote
          H.liftEffect (Input.setValue "" input)
        focusRef (noteEntryRef pillarId)
    NoteOpened position, Showing board _ -> do
      H.put (Showing board $ Just position)
      case board of
        DraftBoard _ -> focusRef (noteEditorRef position)
        FinishedBoard _ -> pure unit
    NoteClosed event, Showing board (Just position) -> do
      for_ event (H.liftEffect <<< preventDefault)
      H.put (Showing board Nothing)
      focusRef (noteCardRef position)
    NoteChanged text, Showing (DraftBoard draft) (Just position) ->
      saveBoard (DraftBoard (changeNote position (_ { text = text }) draft)) (Just position)
    WeightChanged position weight, Showing (DraftBoard draft) openNote ->
      saveBoard (DraftBoard (changeNote position (_ { weight = weight }) draft)) openNote
    WeightChanged position weight, Reflecting draft -> do
      let updated = changeNote position (_ { weight = weight }) draft
      H.put (Reflecting updated)
      persist (DraftBoard updated)
    NoteRemoved, Showing (DraftBoard draft) (Just { pillarId, index }) -> do
      let removeNote pillar = pillar { notes = fromMaybe pillar.notes (Array.deleteAt index pillar.notes) }
      saveBoard (DraftBoard $ Pillars.modify pillarId removeNote draft) Nothing
      focusRef (noteEntryRef pillarId)
    ReflectionClicked, Showing (DraftBoard draft) _ ->
      when (canFinish draft) do
        withDialog finishDialogRef (Dialog.close Nothing)
        H.put (Reflecting draft)
        focusRef reflectionRef
    BackClicked, Reflecting draft -> returnToWriting draft
    FinishClicked, Showing (DraftBoard draft) _ -> confirm draft
    FinishClicked, Reflecting draft -> confirm draft
    FinishConfirmed, Showing (DraftBoard draft) _ -> finish draft
    FinishConfirmed, Reflecting draft -> finish draft
    _, _ -> pure unit
  where
  returnToWriting draft = do
    H.put (Showing (DraftBoard draft) Nothing)
    focusPrimary

  confirm draft = when (canFinish draft) (withDialog finishDialogRef Dialog.showModal)

  finish draft = when (canFinish draft) do
    withDialog finishDialogRef (Dialog.close Nothing)
    saveBoard (FinishedBoard $ finishDraft draft) Nothing
    focusPrimary

  focusPrimary = do
    H.liftEffect (HTML.window >>= Window.scroll 0 0)
    focusRef primaryActionRef

  newDraft names = names <#> \name ->
    { name, notes: [] }

  saveBoard board openNote = do
    H.put (Showing board openNote)
    persist board

  persist board = H.liftEffect (save board) >>= H.raise

  getNoteInput pillarId = do
    element <- H.getHTMLElementRef (noteEntryRef pillarId)
    pure (element >>= Input.fromHTMLElement)

  focusRef ref = do
    element <- H.getHTMLElementRef ref
    for_ element (H.liftEffect <<< HTMLElement.focus)

  withDialog ref use = do
    element <- H.getHTMLElementRef ref
    for_ (element >>= Dialog.fromHTMLElement) (H.liftEffect <<< use)

  changeNote :: NotePosition -> (Note -> Note) -> Draft -> Draft
  changeNote { pillarId, index } transform = Pillars.modify pillarId \pillar -> pillar
    { notes = fromMaybe pillar.notes (Array.modifyAt index transform pillar.notes) }

render :: forall m. MonadAff m => Screen -> H.ComponentHTML Action Slots m
render screen = HH.div_ (Array.cons help content)
  where
  help = HH.slot_ (Proxy :: _ "help") unit Help.component unit
  content = case screen of
    Choosing Nothing -> [ setup Setup.FirstHouse ]
    -- Keep the board mounted so Cancel preserves quick-add text
    Choosing (Just previous) -> renderBoard Nothing previous <> [ setup Setup.ReplacementHouse ]
    Showing board openNote -> renderBoard openNote board
    Reflecting draft -> renderDraft Reviewing draft

  setup mode = HH.slot (Proxy :: Proxy "setup") unit Setup.component mode SetupEvent
  renderBoard openNote = case _ of
    DraftBoard draft -> renderDraft (Writing openNote) draft
    FinishedBoard finished -> [ renderFinishedBoard openNote finished ]

  renderDraft mode draft =
    [ renderHouse (Just { mode, draft }) $
        Pillars.entries draft <#> \{ id, value } -> renderPillar mode id value
    , renderFinishDialog mode
    ]

canAddNote :: Pillar -> Boolean
canAddNote pillar = Array.length pillar.notes < noteLimit
  where
  noteLimit :: Int
  noteLimit = 10

canFinish :: Draft -> Boolean
canFinish = any hasNote

hasNote :: Pillar -> Boolean
hasNote = Array.any hasText <<< _.notes

hasText :: Note -> Boolean
hasText note = trim note.text /= ""

finishDraft :: Draft -> Finished
finishDraft draft = Finished $ draft <#> \pillar ->
  pillar { notes = Array.mapMaybe saveNote pillar.notes }
  where
  saveNote note = case trim note.text of
    "" -> Nothing
    text -> Just (note { text = text })

renderHouse :: forall w. Maybe { mode :: DraftMode, draft :: Draft } -> Array (HH.HTML w Action) -> HH.HTML w Action
renderHouse draft pillars = HH.main
  [ css ("mx-auto grid max-w-[1200px] gap-6" <> printClass <> reflectionClass) ]
  [ HH.div [ css "house-actions flex flex-wrap items-center justify-end gap-1 print:hidden", ARIA.role "group", ARIA.label "House actions" ]
      [ if reflecting then reflectionHint else HH.text ""
      , HH.div [ css "ml-auto flex flex-wrap justify-end gap-1" ]
          [ primaryAction
          , if reflecting then
              toolbarButton Button.Secondary [ HP.title "Back to writing", HE.onClick (const BackClicked) ] Icon.ArrowLeft "Back to writing"
            else
              toolbarButton Button.Secondary [ ARIA.hasPopup "dialog", HE.onClick (const RestartClicked) ] Icon.Restart "New house"
          , toolbarButton Button.Secondary [ ARIA.hasPopup "dialog", HE.onClick (const HelpClicked) ] Icon.Help "Help"
          ]
      ]
  , Illustration.render Illustration.Board
  , HH.div [ css "grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4 compact-board:-mx-3 compact-board:gap-x-3 print:grid-cols-4 print:gap-4" ] pillars
  ]
  where
  printClass = if isNothing draft then "" else " print:hidden"
  reflecting = case draft of
    Just { mode: Reviewing } -> true
    Just { mode: Writing _ } -> false
    Nothing -> false
  reflectionClass = if reflecting then " house-reflecting" else ""

  reflectionHint = HH.p
    [ css "reflection-hint m-0 flex items-center focus:outline-none"
    , HP.ref reflectionRef
    , HP.tabIndex (-1)
    ]
    [ Icon.render Icon.Weight, HH.text "Select what feels heavy" ]

  toolbarButton variant props glyph label =
    Button.render HP.ButtonButton variant
      "board-label grid min-h-13 min-w-14 place-content-center justify-items-center gap-1 rounded-lg border-transparent px-1.5 py-1 whitespace-nowrap disabled:bg-transparent!"
      props
      [ Icon.render glyph, HH.text label ]

  primaryAction = case draft of
    Just { draft: house } -> toolbarButton (if all hasNote house then Button.Tinted else Button.Secondary)
      [ HP.ref primaryActionRef
      , HP.disabled (not $ canFinish house)
      , ARIA.hasPopup "dialog"
      , HE.onClick (const FinishClicked)
      ]
      Icon.BookOpen
      "Finish"
    Nothing -> toolbarButton Button.Primary
      [ HP.ref primaryActionRef, HE.onClick (const PrintClicked) ]
      Icon.Print
      "Save as"

renderFinishDialog :: forall w. DraftMode -> HH.HTML w Action
renderFinishDialog mode = HH.dialog
  [ HP.ref finishDialogRef
  , ARIA.labelledBy "finish-title"
  , ARIA.describedBy "finish-description"
  , css "board-panel m-auto w-[calc(100%-2rem)] max-w-[26rem] p-5"
  ]
  [ HH.h2 [ HP.id "finish-title", css "mb-1 focus:outline-none", HP.tabIndex (-1), HP.attr (HH.AttrName "autofocus") "" ]
      [ HH.text "Finish this house?" ]
  , HH.p [ HP.id "finish-description", css "mt-0 mb-4 text-board-muted" ]
      [ HH.text "You can still read and print your notes. You can’t add, edit, or delete notes." ]
  , case mode of
      Writing _ -> Button.render HP.ButtonButton Button.Secondary
        "mb-4 flex w-full items-center gap-3 rounded-xl border-board-divider p-3 text-start"
        [ HE.onClick (const ReflectionClicked) ]
        [ Icon.render Icon.Weight
        , HH.span [ css "flex-1" ]
            [ HH.text "Reflect first"
            , HH.span [ css "board-support mt-0.5 block text-board-muted" ] [ HH.text "Mark any thoughts that feel heavy." ]
            ]
        , Icon.render Icon.ArrowRight
        ]
      Reviewing -> HH.text ""
  , HH.form [ HP.method HP.Dialog, css "flex flex-wrap justify-end gap-2" ]
      [ Button.submit Button.Secondary [] dismissLabel
      , Button.text Button.Primary [ HE.onClick (const FinishConfirmed) ] "Finish house"
      ]
  ]
  where
  dismissLabel = case mode of
    Writing _ -> "Keep writing"
    Reviewing -> "Keep reflecting"

renderPillarHeading :: forall w action. String -> HH.HTML w action
renderPillarHeading name = HH.h2
  [ css "mb-2 text-center [@media_screen]:truncate print:break-after-avoid", HP.title name ]
  [ HH.text name ]

renderPillar :: forall w. DraftMode -> PillarId -> Pillar -> HH.HTML w Action
renderPillar mode pillarId pillar = HH.section [ css "min-w-0 wrap-anywhere" ]
  [ renderPillarHeading pillar.name
  , HH.div [ css "mb-2 grid gap-2 empty:hidden" ] $
      Array.mapWithIndex renderDraftNote pillar.notes
  , renderEntry
  ]
  where
  renderEntry
    | canAddNote pillar = HH.form
        [ css "house-note-entry flex min-h-[46px] items-center rounded-xl border border-solid border-transparent bg-board-surface px-0.5 has-[:placeholder-shown]:not-focus-within:bg-board-input-empty"
        , HE.onSubmit (NoteSubmitted pillarId)
        ]
        [ HH.input
            [ css "self-stretch border-0 bg-transparent pl-2.5 text-inherit placeholder:text-board-muted"
            , HP.type_ HP.InputText
            , HP.ref (noteEntryRef pillarId)
            , HP.placeholder "Add a note"
            , ARIA.label ("New note for " <> pillar.name)
            ]
        , Button.submitIcon Button.Secondary [] Icon.Plus ("Add note to " <> pillar.name)
        ]
    | otherwise = HH.p
        [ css "board-support m-0 flex min-h-10 items-center rounded-lg px-2.5 py-1.5 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-board-foreground"
        , HP.ref (noteEntryRef pillarId)
        , HP.tabIndex (-1)
        , ARIA.role "status"
        ]
        [ HH.text "This pillar holds ten notes." ]

  renderDraftNote index note = case mode of
    Writing (Just open) | open == position ->
      HH.div
        [ css "house-note-card house-note-editor @container grid min-w-0 grid-cols-[minmax(0,1fr)_auto] items-center gap-1.5 rounded-xl bg-board-surface px-1.5 pt-2.5 pb-[5px] inset-ring inset-ring-board-divider"
        , HE.handler' keydown (closeOnKey "Escape")
        ]
        [ renderWeightToggle position note.weight, renderNoteEditor position pillar.name note ]
    Writing _ -> HH.div [ css "house-note-card flex min-h-11 min-w-0 rounded-xl bg-board-surface" ]
      [ renderWeightToggle position note.weight
      , noteButton "line-clamp-2" [ ARIA.expanded "false", HE.onClick (const (NoteOpened position)) ]
      ]
    Reviewing | hasText note ->
      noteButton "wrap-anywhere whitespace-pre-wrap"
        [ ARIA.pressed (show (note.weight == Heavy))
        , HE.onClick (const (WeightChanged position (opposite note.weight)))
        ]
    Reviewing -> HH.text ""
    where
    position = { pillarId, index }
    noteButton layout props = HH.button
      ( [ css "house-note flex min-h-11 w-full min-w-0 flex-1 items-center gap-2 rounded-xl border-0 bg-board-surface px-3 py-[9px] text-start text-inherit"
        , HP.type_ HP.ButtonButton
        , HP.ref (noteCardRef position)
        ] <> props
      )
      [ renderNoteText layout note
      , if note.weight == Heavy then HH.span [ css "flex text-accent" ] [ Icon.render Icon.Weight ] else HH.text ""
      ]

  opposite = case _ of
    Normal -> Heavy
    Heavy -> Normal

  renderWeightToggle :: NotePosition -> Weight -> HH.HTML w Action
  renderWeightToggle position weight = HH.label
    [ css "house-note-control board-label" ]
    [ HH.input
        [ css "sr-only"
        , HP.type_ HP.InputCheckbox
        , HP.checked (weight == Heavy)
        , ARIA.label (action <> ", note " <> show (position.index + 1) <> " in " <> pillar.name)
        , HE.onChecked (\checked -> WeightChanged position (if checked then Heavy else Normal))
        ]
    , HH.text action
    ]
    where
    action = if weight == Heavy then "Remove weight" else "Feels heavy"

renderNoteText :: forall w action. String -> Note -> HH.HTML w action
renderNoteText layout note = HH.span [ css ("min-w-0 flex-1 " <> layout <> weightClass note.weight) ]
  [ HH.text (if hasText note then note.text else "Empty note") ]

weightClass :: Weight -> String
weightClass = case _ of
  Normal -> ""
  Heavy -> " font-[540]"

renderNoteEditor :: forall w. NotePosition -> String -> Note -> HH.HTML w Action
renderNoteEditor position pillarName note = HH.div [ css "contents" ]
  [ HH.textarea
      [ css ("order-first col-span-full field-sizing-content min-h-[3.3em] max-h-48 border-0 bg-transparent px-1.5 py-1 wrap-anywhere text-inherit placeholder:text-board-muted" <> weightClass note.weight)
      , HP.ref (noteEditorRef position)
      , HP.value note.text
      , HP.rows 1
      , HP.placeholder "Write a note"
      , HP.attr (HH.AttrName "enterkeyhint") "done"
      , ARIA.label ("Edit note " <> show (position.index + 1) <> " in " <> pillarName)
      , HE.onValueInput NoteChanged
      , HE.handler' keydown (closeOnKey "Enter")
      ]
  , HH.div [ css "flex gap-[clamp(6px,1.25vw,16px)] @max-[14rem]:gap-1" ]
      [ Button.icon Button.Danger
          [ HP.title "Delete note", HE.onClick (const NoteRemoved) ]
          Icon.Trash
          "Delete note"
      , Button.icon Button.Secondary
          [ HP.title "Close editor", HE.onClick (const (NoteClosed Nothing)) ]
          Icon.Check
          "Close editor"
      ]
  ]

renderFinishedBoard :: forall w. Maybe NotePosition -> Finished -> HH.HTML w Action
renderFinishedBoard openNote = case _ of
  Finished pillars -> renderHouse Nothing $
    Pillars.entries pillars <#> \{ id, value: pillar } ->
      HH.section [ css "min-w-0 wrap-anywhere" ]
        [ renderPillarHeading pillar.name
        , HH.div [ css "grid gap-2" ] $ Array.mapWithIndex (renderNote id) pillar.notes
        ]
  where
  renderNote pillarId index note = renderFinishedNote mode position note
    where
    position = { pillarId, index }
    mode = if openNote == Just position then Expanded else Collapsed

  renderFinishedNote :: NoteCardMode -> NotePosition -> Note -> HH.HTML w Action
  renderFinishedNote mode position note = case mode of
    Collapsed -> card "h-10 items-center py-0" "truncate"
      [ ARIA.expanded "false", HE.onClick (const (NoteOpened position)) ]
    Expanded -> card "h-auto min-h-10 items-start py-2" "overflow-hidden whitespace-pre-wrap wrap-anywhere"
      [ ARIA.expanded "true"
      , HE.onClick (const (NoteClosed Nothing))
      , HE.handler' keydown (closeOnKey "Escape")
      ]
    where
    card cardLayout previewLayout interactions = HH.div [ css "contents print:block" ]
      [ HH.button
          ( [ css ("house-note flex w-full min-w-0 gap-2 rounded-xl border border-solid border-transparent bg-board-surface px-2.5 text-start text-inherit hover:border-board-border-hover print:contents " <> cardLayout)
            , HP.type_ HP.ButtonButton
            , HP.ref (noteCardRef position)
            ] <> interactions
          )
          [ if note.weight == Heavy then
              HH.span [ css "flex h-[1lh] flex-none items-center text-accent print:inline" ]
                [ Icon.render Icon.Weight
                , HH.span [ css "sr-only print:hidden" ] [ HH.text "Marked as heavy. " ]
                , HH.span [ css "hidden print:inline", ARIA.hidden "true" ] [ HH.text "[Feels heavy] " ]
                ]
            else HH.text ""
          , renderNoteText (previewLayout <> " print:inline print:overflow-visible print:whitespace-pre-wrap print:wrap-anywhere print:text-clip") note
          ]
      ]

closeOnKey :: String -> Event -> Maybe Action
closeOnKey shortcut event = do
  key <- Keyboard.fromEvent event
  if Keyboard.key key == shortcut && not (Keyboard.isComposing key) then Just (NoteClosed (Just event))
  else Nothing

noteEntryRef :: PillarId -> H.RefLabel
noteEntryRef pillarId = H.RefLabel ("note-entry-" <> show (Pillars.number pillarId))

noteCardRef :: NotePosition -> H.RefLabel
noteCardRef { pillarId, index } = H.RefLabel ("note-" <> show (Pillars.number pillarId) <> "-" <> show index)

noteEditorRef :: NotePosition -> H.RefLabel
noteEditorRef { pillarId, index } = H.RefLabel ("note-editor-" <> show (Pillars.number pillarId) <> "-" <> show index)

reflectionRef :: H.RefLabel
reflectionRef = H.RefLabel "reflection-hint"

primaryActionRef :: H.RefLabel
primaryActionRef = H.RefLabel "primary-action"

finishDialogRef :: H.RefLabel
finishDialogRef = H.RefLabel "finish-dialog"
