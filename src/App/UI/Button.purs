module App.UI.Button (Variant(..), text, submit, icon, submitIcon, render) where

import Prelude

import App.UI.CSS (css)
import App.UI.Icon as Icon
import DOM.HTML.Indexed (HTMLbutton)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA

data Variant = Primary | Secondary | Tinted | Danger

type Props action = Array (HH.IProp HTMLbutton action)

text :: forall w action. Variant -> Props action -> String -> HH.HTML w action
text = renderText HP.ButtonButton

submit :: forall w action. Variant -> Props action -> String -> HH.HTML w action
submit = renderText HP.ButtonSubmit

icon :: forall w action. Variant -> Props action -> Icon.Icon -> String -> HH.HTML w action
icon = renderIcon HP.ButtonButton

submitIcon :: forall w action. Variant -> Props action -> Icon.Icon -> String -> HH.HTML w action
submitIcon = renderIcon HP.ButtonSubmit

renderText :: forall w action. HP.ButtonType -> Variant -> Props action -> String -> HH.HTML w action
renderText buttonType variant props label =
  render buttonType variant "min-h-10 rounded-lg border-transparent px-3 py-2" props [ HH.text label ]

renderIcon :: forall w action. HP.ButtonType -> Variant -> Props action -> Icon.Icon -> String -> HH.HTML w action
renderIcon buttonType variant props glyph label =
  render buttonType variant "grid size-8 shrink-0 place-items-center rounded-md border-transparent p-0"
    ([ ARIA.label label ] <> props)
    [ Icon.render glyph ]

render :: forall w action. HP.ButtonType -> Variant -> String -> HH.Node HTMLbutton w action
render buttonType variant layout props =
  HH.button ([ HP.type_ buttonType, css (base <> " " <> colors <> " " <> layout) ] <> props)
  where
  base = "border border-solid focus-visible:focus-ring button-disabled:bg-board-disabled button-disabled:text-board-disabled-label forced-colors:border-[ButtonText] motion-safe:transition-colors"

  colors = case variant of
    Primary -> "bg-primary text-primary-foreground focus-visible:outline-offset-2 button-enabled:hover:bg-primary-hover button-enabled:active:bg-primary-active"
    Secondary -> "bg-transparent text-board-control button-enabled:hover:bg-board-subtle button-enabled:active:bg-accent-surface"
    Tinted -> "bg-accent/12 text-board-control button-enabled:hover:bg-accent/20 button-enabled:active:bg-accent/28"
    Danger -> "bg-transparent text-board-control button-enabled:hover:bg-board-danger-surface button-enabled:hover:text-board-danger button-enabled:active:border-board-danger button-enabled:active:bg-board-danger-surface button-enabled:active:text-board-danger"
