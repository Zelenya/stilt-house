module App.UI.HouseIllustration (Placement(..), render) where

import Prelude

import App.UI.CSS (css)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

data Placement = Board | Help | Onboarding

render :: forall w action. Placement -> HH.HTML w action
render placement = HH.img
  [ css ("house-illustration " <> layout)
  , HP.src "./stilt-house.webp"
  , HP.alt alt
  , HP.width 756
  , HP.height 384
  ]
  where
  description = "Watercolor of a wooden house on four stilts above blue waves"
  { layout, alt } = case placement of
    Board -> { layout: "mx-auto block h-auto max-w-5xl print:w-full", alt: description }
    Help -> { layout: "my-auto h-auto w-full shrink-0", alt: description }
    Onboarding -> { layout: "onboarding-art", alt: "" }
