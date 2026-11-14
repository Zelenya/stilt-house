module App.Onboarding (Step(..), Action(..), update, render) where

import Prelude

import App.UI.Button as Button
import Data.Bounded.Generic (genericBottom, genericTop)
import Data.Enum (class Enum, pred, succ)
import Data.Enum.Generic (genericPred, genericSucc)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

data Step = First | PillarsIntro | NotesIntro | FinishIntro
  derive (Eq, Ord)

derive instance Generic Step _

instance Bounded Step where
  bottom = genericBottom
  top = genericTop

instance Enum Step where
  pred = genericPred
  succ = genericSucc

data Action = NextClicked | BackClicked

-- Completing the last card leaves onboarding (returns control to root)
update :: Action -> Step -> Maybe Step
update = case _ of
  NextClicked -> succ
  BackClicked -> Just <<< fromMaybe bottom <<< pred

render :: forall w. Step -> HH.HTML w Action
render step = HH.main [ HP.class_ (HH.ClassName "max-w-[440px]") ]
  [ HH.h1_ [ HH.text "Stilt House" ]
  , HH.article
      [ HP.class_ (HH.ClassName "mb-4 border border-solid border-[#ccc] p-4")
      , HP.attr (HH.AttrName "aria-live") "polite"
      ]
      [ HH.h2_ [ HH.text content.title ]
      , HH.p [ HP.class_ (HH.ClassName "m-0") ] [ HH.text content.body ]
      ]
  , HH.div [ HP.class_ (HH.ClassName "flex flex-wrap items-center gap-2") ]
      [ HH.button
          [ HP.type_ HP.ButtonButton
          , HP.disabled (step == bottom)
          , HE.onClick (const BackClicked)
          ]
          [ HH.text "Back" ]
      , Button.render (if step == top then "Choose pillars" else "Next") NextClicked
      ]
  ]
  where
  content = case step of
    First ->
      { title: "This is not a TODO app"
      , body: "Something about awareness and balance ..."
      }
    PillarsIntro ->
      { title: "Choose four pillars"
      , body: "..."
      }
    NotesIntro ->
      { title: "Populate and weight ..."
      , body: "Put ... under each pillar ..."
      }
    FinishIntro ->
      { title: "... come back ..."
      , body: "..."
      }
