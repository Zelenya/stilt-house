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

import App.Pillars (PillarId, Pillars)
import App.Pillars as Pillars
import App.SetupPillars as Setup
import App.UI.CSS (css)
import App.UI.Icon as Icon
import Data.Array as Array
import Data.Foldable (any, for_)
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
  | SetupFinished Setup.Output
  | NoteSubmitted PillarId Event
  | NoteOpened NotePosition
  | NoteClosed (Maybe Event)
  | NoteChanged String
  | WeightChanged NotePosition Weight
  | NoteRemoved
  | FinishClicked
  | FinishConfirmed
  | RestartClicked
  | PrintClicked
  | HelpClicked

type NotePosition = { pillarId :: PillarId, index :: Int }

data NoteCardMode = Collapsed | Expanded

type Slots = (setup :: H.Slot Setup.Query Setup.Output Unit)

data Screen = Choosing (Maybe Board) | Showing Board (Maybe NotePosition)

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
    PageClicked { document, clicked }, Showing board (Just _) -> do
      -- Opening a draft note replaces the clicked card before this event reaches the document.
      attached <- H.liftEffect (Node.contains document $ Element.toNode clicked)
      when attached do
        note <- H.liftEffect (Element.closest (QuerySelector ".house-note, .house-note-editor") clicked)
        when (isNothing note) (H.put $ Showing board Nothing)
    SetupFinished (Setup.Confirmed names), Choosing _ -> do
      for_ (Pillars.entries names) \{ id } -> do
        field <- getNoteInput id
        for_ field (H.liftEffect <<< Input.setValue "")
      saveBoard (DraftBoard $ newDraft names) Nothing
    SetupFinished Setup.Cancelled, Choosing previous ->
      for_ previous \board -> H.put (Showing board Nothing)
    RestartClicked, Showing board _ ->
      H.put (Choosing $ Just board)
    PrintClicked, Showing (FinishedBoard _) _ ->
      H.liftEffect (HTML.window >>= Window.print)
    HelpClicked, Showing _ _ ->
      withDialog helpDialogRef Dialog.showModal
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
    NoteRemoved, Showing (DraftBoard draft) (Just { pillarId, index }) -> do
      let removeNote pillar = pillar { notes = fromMaybe pillar.notes (Array.deleteAt index pillar.notes) }
      saveBoard (DraftBoard $ Pillars.modify pillarId removeNote draft) Nothing
      focusRef (noteEntryRef pillarId)
    FinishClicked, Showing (DraftBoard draft) _ ->
      when (canFinish draft) (withDialog finishDialogRef Dialog.showModal)
    FinishConfirmed, Showing (DraftBoard draft) _ ->
      when (canFinish draft) do
        withDialog finishDialogRef (Dialog.close Nothing)
        saveBoard (FinishedBoard $ finishDraft draft) Nothing
        focusRef printActionRef
    _, _ -> pure unit
  where
  newDraft names = names <#> \name ->
    { name, notes: [] }

  saveBoard board openNote = do
    result <- H.liftEffect (save board)
    H.put (Showing board openNote)
    H.raise result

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
render = case _ of
  Choosing Nothing -> setup Setup.FirstHouse
  -- Keep the board mounted so Cancel preserves quick-add text
  Choosing (Just previous) -> HH.div_ (renderBoard Nothing previous <> [ setup Setup.ReplacementHouse ])
  Showing board openNote -> HH.div_ (renderBoard openNote board)
  where
  setup mode = HH.slot (Proxy :: Proxy "setup") unit Setup.component mode SetupFinished
  renderBoard openNote = case _ of
    DraftBoard draft -> [ renderDraft openNote draft, renderHelpDialog, renderFinishDialog ]
    FinishedBoard finished -> [ renderFinishedBoard openNote finished, renderHelpDialog ]

  renderDraft :: forall w. Maybe NotePosition -> Draft -> HH.HTML w Action
  renderDraft openNote house = renderHouse (Just house) $
    Pillars.entries house <#> \{ id, value } -> renderPillar openNote id value

canAddNote :: Pillar -> Boolean
canAddNote pillar = Array.length pillar.notes < noteLimit
  where
  noteLimit :: Int
  noteLimit = 10

canFinish :: Draft -> Boolean
canFinish = any (Array.any hasText <<< _.notes)

hasText :: Note -> Boolean
hasText note = trim note.text /= ""

finishDraft :: Draft -> Finished
finishDraft draft = Finished $ draft <#> \pillar ->
  pillar { notes = Array.mapMaybe saveNote pillar.notes }
  where
  saveNote note = do
    let text = trim note.text
    if text == "" then Nothing else Just (note { text = text })

renderHouse :: forall w. Maybe Draft -> Array (HH.HTML w Action) -> HH.HTML w Action
renderHouse draft pillars = HH.main [ css ("mx-auto grid max-w-[1200px] gap-6 " <> boardClass) ]
  [ HH.div [ css "flex flex-wrap justify-end gap-1 justify-self-end print:hidden", ARIA.role "group", ARIA.label "House actions" ] $
      maybe [] finishButton draft
        <> printButton
        <> [ dockButton false Icon.Restart "Restart" RestartClicked [ ARIA.hasPopup "dialog" ] ]
        <> [ dockButton false Icon.Help "Help" HelpClicked [ ARIA.hasPopup "dialog" ] ]
  , HH.img
      [ css "house-illustration mx-auto block h-auto w-full max-w-5xl"
      , HP.src "./stilt-house.webp"
      , HP.alt "Watercolor of a wooden house on four stilts above blue waves"
      , HP.width 756
      , HP.height 384
      ]
  , HH.div [ css "grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4 print:grid-cols-4 print:gap-4" ] pillars
  ]
  where
  boardClass = if isNothing draft then "house-finished" else "print:hidden"

  finishButton house =
    [ dockButton true Icon.Check "Finish" FinishClicked
        [ HP.disabled (not $ canFinish house), ARIA.hasPopup "dialog" ]
    ]

  printButton =
    if isNothing draft then [ dockButton true Icon.Print "Save as" PrintClicked [ HP.ref printActionRef ] ]
    else []

  dockButton primary icon label action props = HH.button
    ( [ css ("grid min-h-13 min-w-14 cursor-pointer place-content-center justify-items-center gap-1 rounded-xl border-0 px-1.5 py-1 text-xs whitespace-nowrap focus-visible:focus-ring disabled:cursor-default disabled:opacity-50 " <> color)
      , HP.type_ HP.ButtonButton
      , HE.onClick (const action)
      ] <> props
    )
    [ Icon.render icon, HH.text label ]
    where
    color =
      if primary then "bg-primary text-primary-foreground enabled:hover:bg-primary-hover"
      else "bg-transparent text-board-control hover:bg-board-subtle"

renderFinishDialog :: forall w. HH.HTML w Action
renderFinishDialog = renderHouseDialog finishDialogRef "Done?" "The pillars will become read-only" "Cancel"
  [ HH.button
      [ css (dialogButton true), HP.type_ HP.ButtonButton, HE.onClick (const FinishConfirmed) ]
      [ HH.text "Complete" ]
  ]

renderHelpDialog :: forall w. HH.HTML w Action
renderHelpDialog = renderHouseDialog helpDialogRef "TODO (maybe take this out of modal)"
  "Use the four pillars for areas of your life."
  "Back"
  []

renderHouseDialog :: forall w. H.RefLabel -> String -> String -> String -> Array (HH.HTML w Action) -> HH.HTML w Action
renderHouseDialog ref@(H.RefLabel descriptionId) heading description closeLabel buttons = HH.dialog
  [ HP.ref ref
  , ARIA.label heading
  , ARIA.describedBy descriptionId
  , css "m-auto w-[calc(100%-2rem)] max-w-96 rounded-2xl border border-solid border-board-border bg-board-surface p-4 text-inherit shadow-xl shadow-board-control/15 backdrop:bg-board-control/30"
  ]
  [ HH.h2 [ css "mb-1 focus:outline-none", HP.tabIndex (-1), HP.attr (HH.AttrName "autofocus") "" ] [ HH.text heading ]
  , HH.p [ HP.id descriptionId, css "mt-0 mb-4 text-board-muted" ] [ HH.text description ]
  , HH.form [ HP.method HP.Dialog, css "flex flex-wrap justify-end gap-2" ] $ Array.cons closeButton buttons
  ]
  where
  closeButton = HH.button
    [ css (dialogButton false)
    , HP.type_ HP.ButtonSubmit
    ]
    [ HH.text closeLabel ]

dialogButton :: Boolean -> String
dialogButton primary = "rounded-lg border border-solid border-transparent px-3 py-2 focus-visible:focus-ring " <>
  if primary then "bg-primary font-medium text-primary-foreground hover:bg-primary-hover active:bg-primary-active forced-colors:border-[ButtonText]"
  else "bg-transparent text-board-control hover:bg-board-subtle"

renderPillarHeading :: forall w action. String -> HH.HTML w action
renderPillarHeading name = HH.h2
  [ css "mb-2 text-center [@media_screen]:truncate print:break-after-avoid", HP.title name ]
  [ HH.text name ]

renderPillar :: forall w. Maybe NotePosition -> PillarId -> Pillar -> HH.HTML w Action
renderPillar openNote pillarId pillar = HH.section [ css "min-w-0 wrap-anywhere" ]
  [ renderPillarHeading pillar.name
  , HH.div [ css "mb-2 grid gap-2 empty:hidden" ] $
      Array.mapWithIndex renderDraftNote pillar.notes
  , renderEntry
  ]
  where
  renderEntry
    | canAddNote pillar = HH.form
        [ css (noteBorder <> " house-note-entry flex bg-board-subtle")
        , HE.onSubmit (NoteSubmitted pillarId)
        ]
        [ HH.input
            [ css "border-0 bg-transparent text-inherit placeholder:text-board-muted"
            , HP.type_ HP.InputText
            , HP.ref (noteEntryRef pillarId)
            , HP.placeholder "Write a note…"
            , ARIA.label ("New note for " <> pillar.name)
            ]
        , HH.button
            [ css "min-w-9 rounded-md border-0 bg-transparent text-[18px] text-inherit"
            , HP.type_ HP.ButtonSubmit
            , ARIA.label ("Add note to " <> pillar.name)
            ]
            [ HH.text "+" ]
        ]
    | otherwise = HH.p
        [ css "m-0 flex min-h-10 items-center rounded-lg text-board-muted focus-visible:focus-ring"
        , HP.ref (noteEntryRef pillarId)
        , HP.tabIndex (-1)
        , ARIA.role "status"
        ]
        [ HH.text ("Hint: Focus on bite-sized chunks for now. Come back and reassess. Or something like that") ]

  renderDraftNote index note = do
    let position = { pillarId, index }
    let editing = openNote == Just position
    let layout = if editing then "house-note-editor items-start py-[5px]" else "h-10 items-center hover:border-board-border-hover"
    let escapeHandler = if editing then [ HE.handler' keydown (closeOnKey "Escape") ] else []
    HH.div
      ([ css (noteBorder <> " house-note-card flex min-w-0 gap-1 bg-board-surface px-1.5 " <> layout) ] <> escapeHandler)
      [ renderWeightToggle position pillar.name note.weight
      , if editing then renderNoteEditor position pillar.name note else renderDraftPreview position note
      ]

  renderDraftPreview :: NotePosition -> Note -> HH.HTML w Action
  renderDraftPreview position note = HH.button
    [ css "house-note flex h-full min-w-0 flex-1 items-center rounded-md border-0 bg-transparent py-0 pr-0 pl-1 text-start text-inherit"
    , HP.type_ HP.ButtonButton
    , HP.ref (noteCardRef position)
    , ARIA.expanded "false"
    , HE.onClick (const (NoteOpened position))
    ]
    [ renderNoteText "truncate" note ]

  renderWeightToggle :: NotePosition -> String -> Weight -> HH.HTML w Action
  renderWeightToggle position pillarName weight = HH.label
    [ css "house-note-control relative grid size-6 shrink-0 cursor-pointer place-items-center rounded-md border border-solid border-board-border bg-transparent text-board-control hover:border-board-border-hover hover:bg-board-subtle has-checked:border-accent has-checked:bg-accent-surface has-checked:text-primary-foreground"
    , HP.title "Heavy"
    ]
    [ HH.input
        [ css "sr-only"
        , HP.type_ HP.InputCheckbox
        , HP.checked (weight == Heavy)
        , ARIA.label ("Heavy, note " <> show (position.index + 1) <> " in " <> pillarName)
        , HE.onChecked (\checked -> WeightChanged position (if checked then Heavy else Normal))
        ]
    , if weight == Heavy then Icon.render Icon.Weight else HH.text ""
    ]

renderNoteText :: forall w action. String -> Note -> HH.HTML w action
renderNoteText layout note = HH.span [ css ("min-w-0 flex-1 " <> layout) ]
  [ HH.text (if hasText note then note.text else "Empty note") ]

renderNoteEditor :: forall w. NotePosition -> String -> Note -> HH.HTML w Action
renderNoteEditor position pillarName note = HH.div [ css "min-w-0 flex-1" ]
  [ HH.textarea
      [ css "field-sizing-content min-h-[1.5em] max-h-48 border-0 bg-transparent px-1 py-0.75 wrap-anywhere text-inherit"
      , HP.ref (noteEditorRef position)
      , HP.value note.text
      , HP.rows 1
      , HP.placeholder "Note"
      , HP.attr (HH.AttrName "enterkeyhint") "done"
      , ARIA.label ("Note in " <> pillarName)
      , HE.onValueInput NoteChanged
      , HE.handler' keydown (closeOnKey "Enter")
      ]
  , HH.div [ css "mt-1 flex justify-end gap-1" ]
      [ HH.button
          [ css (noteControl <> " hover:bg-board-danger-surface hover:text-board-danger")
          , HP.type_ HP.ButtonButton
          , HP.title "Remove note"
          , ARIA.label "Remove note"
          , HE.onClick (const NoteRemoved)
          ]
          [ Icon.render Icon.Trash ]
      , HH.button
          [ css (noteControl <> " hover:bg-board-subtle")
          , HP.type_ HP.ButtonButton
          , HP.title "Done"
          , ARIA.label "Done"
          , HE.onClick (const (NoteClosed Nothing))
          ]
          [ Icon.render Icon.Check ]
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
  renderNote pillarId index note = do
    let position = { pillarId, index }
    let mode = if openNote == Just position then Expanded else Collapsed
    renderFinishedNote mode position note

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
          ( [ css (noteBorder <> " house-note flex w-full min-w-0 gap-2 bg-board-surface px-2.5 text-start text-inherit hover:border-board-border-hover print:contents " <> cardLayout)
            , HP.type_ HP.ButtonButton
            , HP.ref (noteCardRef position)
            ] <> interactions
          )
          [ if note.weight == Heavy then
              HH.span [ css "flex h-[1lh] flex-none items-center text-board-control print:inline" ]
                [ Icon.render Icon.Weight, HH.span [ css "sr-only print:not-sr-only" ] [ HH.text "Heavy " ] ]
            else HH.text ""
          , renderNoteText (previewLayout <> " print:inline print:overflow-visible print:whitespace-pre-wrap print:wrap-anywhere print:text-clip") note
          ]
      ]

noteBorder :: String
noteBorder = "rounded-lg border border-solid border-board-border"

noteControl :: String
noteControl = "house-note-control inline-grid size-8 cursor-pointer place-items-center rounded-md border border-solid border-transparent bg-transparent p-0 text-board-control"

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

finishDialogRef :: H.RefLabel
finishDialogRef = H.RefLabel "finish-dialog"

helpDialogRef :: H.RefLabel
helpDialogRef = H.RefLabel "help-dialog"

printActionRef :: H.RefLabel
printActionRef = H.RefLabel "print-action"
