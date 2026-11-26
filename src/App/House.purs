module App.House
  ( Weight(..)
  , Note
  , Pillar
  , Draft
  , Snapshot(..)
  , Board(..)
  , Query(..)
  , Output(..)
  , component
  ) where

import Prelude

import App.Pillars (PillarId, Pillars)
import App.Pillars as Pillars
import App.SetupPillars as Setup
import App.UI.Button as Button
import App.UI.CSS (css)
import Data.Array as Array
import Data.Foldable (any, for_)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.Common (toLower, trim)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import Web.HTML.HTMLElement as HTMLElement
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

newtype Snapshot = Snapshot (Pillars Pillar)

data Board = DraftBoard Draft | FinishedBoard Snapshot

data Action
  = NoteChanged PillarId Int String
  | WeightChanged PillarId Int Weight
  | NoteAdded PillarId
  | NoteRemoved PillarId Int

type Slots = (setup :: H.Slot Setup.Query Setup.Output Unit)

data Screen = Choosing (Maybe Board) | Showing Board

data Query a = Focus a

data Output = Saved | SaveFailed

data ComponentAction
  = SetupFinished Setup.Output
  | DraftChanged Action
  | FinishClicked
  | RestartClicked

component :: forall m. MonadAff m => (Board -> Effect Output) -> H.Component Query (Maybe Board) Output m
component save = H.mkComponent
  { initialState: maybe (Choosing Nothing) Showing
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction save, handleQuery = handleQuery }
  }

handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM Screen ComponentAction Slots Output m (Maybe a)
handleQuery = case _ of
  Focus reply -> do
    screen <- H.get
    case screen of
      Choosing _ -> H.tell (Proxy :: _ "setup") unit Setup.Focus
      Showing _ -> do
        heading <- H.getHTMLElementRef headingRef
        for_ heading (H.liftEffect <<< HTMLElement.focus)
    pure (Just reply)

handleAction
  :: forall m
   . MonadAff m
  => (Board -> Effect Output)
  -> ComponentAction
  -> H.HalogenM Screen ComponentAction Slots Output m Unit
handleAction save action = do
  screen <- H.get
  case action, screen of
    SetupFinished (Setup.Confirmed names), Choosing _ -> saveBoard (DraftBoard (newDraft names))
    SetupFinished Setup.Cancelled, Choosing previous -> for_ previous (H.put <<< Showing)
    RestartClicked, Showing board -> H.put (Choosing (Just board))
    DraftChanged change, Showing (DraftBoard draft) -> saveBoard (DraftBoard (update change draft))
    FinishClicked, Showing (DraftBoard draft) ->
      when (canFinish draft) (saveBoard (FinishedBoard (freeze draft)))
    _, _ -> pure unit
  where
  saveBoard board = do
    result <- H.liftEffect (save board)
    H.put (Showing board)
    H.raise result

render :: forall m. MonadAff m => Screen -> H.ComponentHTML ComponentAction Slots m
render = case _ of
  Choosing Nothing -> setup false
  Choosing (Just previous) -> HH.div_ [ renderBoard previous, setup true ]
  Showing board -> renderBoard board
  where
  setup replacing = HH.slot (Proxy :: Proxy "setup") unit Setup.component replacing SetupFinished
  renderBoard = case _ of
    DraftBoard draft -> renderDraft draft
    FinishedBoard snapshot -> renderSnapshot snapshot

weightOptions :: Array Weight
weightOptions = [ Normal, Heavy ]

weightLabel :: Weight -> String
weightLabel = case _ of
  Normal -> "Normal"
  Heavy -> "Heavy"

newDraft :: Pillars String -> Draft
newDraft names = names <#> \name ->
  { name, notes: [ blankNote ] }

blankNote :: Note
blankNote = { text: "", weight: Normal }

update :: Action -> Draft -> Draft
update = case _ of
  NoteChanged pillarId index text -> changeNote pillarId index $ \note -> note { text = text }
  WeightChanged pillarId index weight -> changeNote pillarId index $ \note -> note { weight = weight }
  NoteAdded pillarId -> Pillars.modify pillarId \pillar -> pillar
    { notes = Array.snoc pillar.notes blankNote }
  NoteRemoved pillarId index -> Pillars.modify pillarId \pillar -> pillar
    { notes = fromMaybe pillar.notes (Array.deleteAt index pillar.notes) }

changeNote :: PillarId -> Int -> (Note -> Note) -> Draft -> Draft
changeNote pillarId index transform = Pillars.modify pillarId \pillar -> pillar
  { notes = fromMaybe pillar.notes (Array.modifyAt index transform pillar.notes) }

canFinish :: Draft -> Boolean
canFinish = any (Array.any hasText <<< _.notes)
  where
  hasText note = trim note.text /= ""

freeze :: Draft -> Snapshot
freeze house = Snapshot $ house <#> \pillar ->
  pillar { notes = Array.mapMaybe saveNote pillar.notes }
  where
  saveNote note =
    let
      text = trim note.text
    in
      if text == "" then Nothing else Just (note { text = text })

renderDraft :: forall w. Draft -> HH.HTML w ComponentAction
renderDraft house = HH.main [ css "max-w-[1200px]" ]
  [ HH.div [ css "flex flex-wrap items-center gap-2" ]
      [ renderHeading "house"
      , HH.button
          [ HP.type_ HP.ButtonButton
          , HP.disabled (not $ canFinish house)
          , HE.onClick (const FinishClicked)
          ]
          [ HH.text "Finish" ]
      , Button.render "Restart" RestartClicked
      ]
  , HH.div [ css "mt-6 grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4" ]
      $ Pillars.entries house <#> \{ id, value } -> DraftChanged <$> renderPillar id value
  ]

renderPillar :: forall w. PillarId -> Pillar -> HH.HTML w Action
renderPillar pillarId pillar = HH.section [ css "min-w-0 wrap-anywhere" ]
  [ HH.h2_ [ HH.text pillar.name ]
  , HH.div_ $ Array.mapWithIndex (renderNote pillarId pillar.name) pillar.notes
  , Button.render "Add note" (NoteAdded pillarId)
  ]

renderNote :: forall w. PillarId -> String -> Int -> Note -> HH.HTML w Action
renderNote pillarId pillarName index note = HH.div [ css "my-4" ]
  [ HH.textarea
      [ HP.value note.text
      , HP.rows 3
      , HP.placeholder "Note"
      , HP.attr (HH.AttrName "aria-label") (pillarName <> " note")
      , HE.onValueInput (NoteChanged pillarId index)
      ]
  , HH.div [ css "mt-2 flex flex-wrap items-end gap-2" ]
      [ HH.div [ css "grid min-w-[110px] flex-1 gap-1" ]
          [ HH.label [ HP.for weightId ] [ HH.text "Weight" ]
          , HH.select
              [ HP.id weightId
              , HE.onValueChange (WeightChanged pillarId index <<< selectedWeight)
              ]
              $ weightOptions <#> \weight -> HH.option
                  [ HP.value (weightLabel weight), HP.selected (note.weight == weight) ]
                  [ HH.text (weightLabel weight) ]
          ]
      , Button.render "Remove" (NoteRemoved pillarId index)
      ]
  ]
  where
  weightId = "weight-" <> show (Pillars.number pillarId) <> "-" <> show index
  selectedWeight value = fromMaybe note.weight (Array.find (\weight -> weightLabel weight == value) weightOptions)

renderSnapshot :: forall w. Snapshot -> HH.HTML w ComponentAction
renderSnapshot = case _ of
  Snapshot pillars -> HH.main [ css "max-w-[1200px]" ]
    [ HH.div [ css "flex flex-wrap items-center gap-2" ]
        [ renderHeading "Finished house"
        , Button.render "Restart" RestartClicked
        ]
    , HH.div [ css "mt-6 grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4" ]
        $ Pillars.entries pillars <#> \{ value: pillar } ->
            HH.section [ css "min-w-0 wrap-anywhere" ]
              [ HH.h2_ [ HH.text pillar.name ]
              , HH.div_ $ pillar.notes <#> \note -> HH.div [ css "my-4" ]
                  [ HH.p [ css "whitespace-pre-wrap" ] [ HH.text note.text ]
                  , HH.small_ [ HH.text ("Weight: " <> weightLabel note.weight) ]
                  ]
              ]
    ]

renderHeading :: forall w. String -> HH.HTML w ComponentAction
renderHeading title = HH.h1 [ css "m-0 focus:outline-none", HP.ref headingRef, HP.tabIndex (-1) ] [ HH.text title ]

headingRef :: H.RefLabel
headingRef = H.RefLabel "house-heading"
