module App.UI.CSS (css) where

import Prelude

import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

css :: forall r i. String -> HP.IProp (class :: String | r) i
css = HP.class_ <<< HH.ClassName
