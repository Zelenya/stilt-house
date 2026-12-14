module App.Main (main) where

import Prelude

import App.Component as App
import App.Storage as Storage
import Effect (Effect)
import Effect.Class (liftEffect)
import Halogen.Aff as HA
import Halogen.VDom.Driver (runUI)

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  loaded <- liftEffect Storage.load
  void $ runUI App.component loaded body
