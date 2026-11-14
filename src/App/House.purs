module App.House
  ( NoteId(..)
  , Weight(..)
  , Note
  , Pillar
  , Draft
  , Snapshot
  , Action(..)
  , newDraft
  , update
  , canFinish
  , freeze
  , renderDraft
  , renderSnapshot
  ) where

import Prelude

import App.Pillars (PillarId, Pillars)
import App.Pillars as Pillars
import App.UI.Button as Button
import App.UI.Choice (Choice)
import App.UI.Choice as Choice
import Data.Array as Array
import Data.Foldable (any)
import Data.Maybe (fromMaybe)
import Data.String.Common (trim)
import Data.Tuple (Tuple(..))
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

newtype NoteId = NoteId Int
  derive (Eq)

data Weight = Normal | Heavy
  derive (Eq)

type Note = { id :: NoteId, text :: String, weight :: Weight }
type Pillar = { name :: Choice, notes :: Array Note, nextNoteId :: Int }
type Draft = { pillars :: Pillars Pillar }
type SavedNote = { text :: String, weight :: Weight }
type SavedPillar = { name :: String, notes :: Array SavedNote }

newtype Snapshot = Snapshot (Pillars SavedPillar)

data Action
  = NoteChanged PillarId NoteId String
  | WeightChanged PillarId NoteId Weight
  | NoteAdded PillarId
  | NoteRemoved PillarId NoteId

weightOptions :: Array Weight
weightOptions = [ Normal, Heavy ]

weightLabel :: Weight -> String
weightLabel = case _ of
  Normal -> "Normal"
  Heavy -> "Heavy"

newDraft :: Pillars Choice -> Draft
newDraft names =
  { pillars: names <#> \name ->
      { name
      , notes: [ { id: NoteId 0, text: "", weight: Normal } ]
      , nextNoteId: 1
      }
  }

update :: Action -> Draft -> Draft
update = case _ of
  NoteChanged pillarId noteId text -> changeNote pillarId noteId $ \note -> note { text = text }
  WeightChanged pillarId noteId weight -> changeNote pillarId noteId $ \note -> note { weight = weight }
  NoteAdded pillarId -> changePillar pillarId \pillar -> pillar
    { notes = Array.snoc pillar.notes
        { id: NoteId pillar.nextNoteId, text: "", weight: Normal }
    , nextNoteId = pillar.nextNoteId + 1
    }
  NoteRemoved pillarId noteId -> changePillar pillarId \pillar -> pillar
    { notes = Array.filter (\note -> note.id /= noteId) pillar.notes }

changePillar :: PillarId -> (Pillar -> Pillar) -> Draft -> Draft
changePillar target transform house = house
  { pillars = Pillars.modify target transform house.pillars }

changeNote :: PillarId -> NoteId -> (Note -> Note) -> Draft -> Draft
changeNote pillarId noteId transform = changePillar pillarId \pillar -> pillar
  { notes = pillar.notes <#> \note -> if note.id == noteId then transform note else note }

canFinish :: Draft -> Boolean
canFinish house =
  any (Array.any hasText <<< _.notes) house.pillars
  where
  hasText note = trim note.text /= ""

freeze :: Draft -> Snapshot
freeze house = Snapshot $ savePillar <$> house.pillars
  where
  savePillar pillar =
    { name: Choice.text pillar.name
    , notes: saveNote <$> Array.filter (\note -> trim note.text /= "") pillar.notes
    }
  saveNote note = { text: trim note.text, weight: note.weight }

renderDraft
  :: forall w action
   . { change :: Action -> action, finish :: action }
  -> Draft
  -> HH.HTML w action
renderDraft events house = HH.main [ HP.class_ (HH.ClassName "max-w-[1200px]") ]
  [ HH.div [ HP.class_ (HH.ClassName "flex flex-wrap items-center gap-2") ]
      [ HH.h1 [ HP.class_ (HH.ClassName "m-0") ] [ HH.text "house" ]
      , HH.button
          [ HP.type_ HP.ButtonButton
          , HP.disabled (not $ canFinish house)
          , HE.onClick (const events.finish)
          ]
          [ HH.text "Finish" ]
      ]
  , HH.div [ HP.class_ (HH.ClassName "mt-6 grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4") ]
      $ Pillars.entries house.pillars <#> \{ id, value } -> events.change <$> renderPillar id value
  ]

renderPillar :: forall w. PillarId -> Pillar -> HH.HTML w Action
renderPillar pillarId pillar = HH.section [ HP.class_ (HH.ClassName "min-w-0 wrap-anywhere") ]
  [ HH.h2_ [ HH.text (Choice.text pillar.name) ]
  , HK.div [] $ pillar.notes <#> \note -> Tuple (noteKey pillarId note.id) (renderNote pillarId pillar note)
  , Button.render "Add note" (NoteAdded pillarId)
  ]

renderNote :: forall w. PillarId -> Pillar -> Note -> HH.HTML w Action
renderNote pillarId pillar note = HH.div [ HP.class_ (HH.ClassName "my-4") ]
  [ HH.textarea
      [ HP.value note.text
      , HP.rows 3
      , HP.placeholder "Note"
      , HP.attr (HH.AttrName "aria-label") (name <> " note")
      , HE.onValueInput (NoteChanged pillarId note.id)
      ]
  , HH.div [ HP.class_ (HH.ClassName "mt-2 flex flex-wrap items-end gap-2") ]
      [ HH.div [ HP.class_ (HH.ClassName "grid min-w-[110px] flex-1 gap-1") ]
          [ HH.label [ HP.for weightId ] [ HH.text "Weight" ]
          , HH.select
              [ HP.id weightId
              , HE.onValueChange (WeightChanged pillarId note.id <<< selectedWeight)
              ]
              $ weightOptions <#> \weight -> HH.option
                  [ HP.value (weightLabel weight), HP.selected (note.weight == weight) ]
                  [ HH.text (weightLabel weight) ]
          ]
      , Button.render "Remove" (NoteRemoved pillarId note.id)
      ]
  ]
  where
  name = Choice.text pillar.name
  weightId = "weight-" <> noteKey pillarId note.id
  selectedWeight value = fromMaybe note.weight (Array.find (\weight -> weightLabel weight == value) weightOptions)

noteKey :: PillarId -> NoteId -> String
noteKey pillarId = case _ of
  NoteId value -> "pillar-" <> show (Pillars.number pillarId) <> "-note-" <> show value

renderSnapshot :: forall w action. action -> Snapshot -> HH.HTML w action
renderSnapshot newhouse = case _ of
  Snapshot pillars -> HH.main [ HP.class_ (HH.ClassName "max-w-[1200px]") ]
    [ HH.div [ HP.class_ (HH.ClassName "flex flex-wrap items-center gap-2") ]
        [ HH.h1 [ HP.class_ (HH.ClassName "m-0") ] [ HH.text "Finished house" ]
        , Button.render "New house" newhouse
        ]
    , HH.div [ HP.class_ (HH.ClassName "mt-6 grid grid-cols-1 gap-6 min-[501px]:grid-cols-2 min-[901px]:grid-cols-4") ]
        $ Pillars.entries pillars <#> \{ value: pillar } ->
            HH.section [ HP.class_ (HH.ClassName "min-w-0 wrap-anywhere") ]
              [ HH.h2_ [ HH.text pillar.name ]
              , HH.div_ $ pillar.notes <#> \note -> HH.div [ HP.class_ (HH.ClassName "my-4") ]
                  [ HH.p [ HP.class_ (HH.ClassName "whitespace-pre-wrap") ] [ HH.text note.text ]
                  , HH.small_ [ HH.text ("Weight: " <> weightLabel note.weight) ]
                  ]
              ]
    ]
