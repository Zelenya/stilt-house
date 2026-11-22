module App.UI.ChoiceField (render) where

import Prelude

import App.UI.CSS (css)
import App.UI.Choice (Choice(..))
import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event (EventType(..))
import Web.UIEvent.KeyboardEvent as Keyboard

-- Native controls own transient interaction; the caller owns the chosen value.
render
  :: forall w action
   . { id :: String
     , label :: String
     , options :: Array String
     , value :: Maybe Choice
     , onChange :: Choice -> action
     , onCommit :: Choice -> action
     }
  -> HH.HTML w action
render config = HH.div [ css "grid gap-1" ]
  [ HH.label [ HP.for config.id ] [ HH.text config.label ]
  , HH.select
      [ HP.id config.id, HP.required true, HE.onValueChange (config.onCommit <<< selectedChoice) ]
      ( [ HH.option [ HP.value "", HP.disabled true, HP.selected (config.value == Nothing) ]
            [ HH.text "Choose…" ]
        ]
          <>
            ( config.options <#> \option ->
                HH.option [ HP.value option, HP.selected (config.value == Just (Preset option)) ]
                  [ HH.text option ]
            )
          <> [ HH.option [ HP.value "custom", HP.selected customSelected ] [ HH.text "Custom…" ] ]
      )
  , case config.value of
      Nothing -> HH.text ""
      Just (Preset _) -> HH.text ""
      Just (Custom text) -> HH.input
        [ HP.value text
        , HP.required true
        , HP.placeholder "Custom value"
        , HP.attr (HH.AttrName "aria-label") (config.label <> " custom value")
        , HE.onValueInput (config.onChange <<< Custom)
        , HE.onValueChange (config.onCommit <<< Custom)
        , HE.handler' (EventType "keydown") \event -> do
            keyboard <- Keyboard.fromEvent event
            if Keyboard.key keyboard == "Enter" && not (Keyboard.isComposing keyboard) then
              Just (config.onCommit (Custom text))
            else Nothing
        ]
  ]
  where
  customSelected = case config.value of
    Nothing -> false
    Just (Preset _) -> false
    Just (Custom _) -> true
  selectedChoice value = if value == "custom" then Custom "" else Preset value
