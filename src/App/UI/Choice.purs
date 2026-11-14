module App.UI.Choice (Choice(..), text, valid) where

import Prelude

import Data.Array as Array
import Data.String.Common (trim)

data Choice = Preset String | Custom String
  derive (Eq)

text :: Choice -> String
text = case _ of
  Preset value -> value
  Custom value -> trim value

valid :: Array String -> Choice -> Boolean
valid options = case _ of
  Preset value -> Array.elem value options
  Custom value -> trim value /= ""
