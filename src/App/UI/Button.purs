module App.UI.Button (render) where

import Prelude

import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

render :: forall w action. String -> action -> HH.HTML w action
render label action =
  HH.button [ HP.type_ HP.ButtonButton, HE.onClick (const action) ] [ HH.text label ]
