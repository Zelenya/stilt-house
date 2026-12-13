module App.UI.Icon (Icon(..), render) where

import Prelude

import App.UI.CSS (css)
import Halogen.HTML as HH
import Halogen.HTML.Properties.ARIA as ARIA

data Icon = Alert | Check | Close | Help | Print | Restart | Trash | Weight

render :: forall w action. Icon -> HH.HTML w action
render icon = HH.span
  [ css ("inline-block size-4 shrink-0 bg-current mask-contain mask-center mask-no-repeat forced-colors:forced-color-adjust-none forced-colors:bg-[ButtonText] " <> iconClass)
  , ARIA.hidden "true"
  ]
  []
  where
  iconClass = case icon of
    Alert -> "lucide-alert"
    Check -> "lucide-check"
    Close -> "lucide-close"
    Help -> "lucide-help"
    Print -> "lucide-print"
    Restart -> "lucide-restart"
    Trash -> "lucide-trash"
    Weight -> "lucide-weight print:hidden"
