module App.Help (Tab(..), Query(..), component) where

import Prelude

import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.HouseIllustration as Illustration
import App.UI.Icon as Icon
import Data.Enum.Generic (genericFromEnum, genericPred, genericSucc)
import Data.Foldable (for_)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Web.Event.Event (Event, preventDefault)
import Web.HTML.HTMLDialogElement as Dialog
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)

data Tab = About | PickingPillars | Reflection | Example
  derive (Eq, Generic)

data Query a = Open Tab a

data Action = TabClicked Tab | TabKeyPressed Event Tab

component :: forall m. MonadEffect m => H.Component Query Unit Void m
component = H.mkComponent
  { initialState: const About
  , render
  , eval: H.mkEval H.defaultEval
      { handleQuery = handleQuery
      , handleAction = handleAction
      }
  }

handleQuery :: forall m a. MonadEffect m => Query a -> H.HalogenM Tab Action () Void m (Maybe a)
handleQuery = case _ of
  Open tab reply -> do
    H.put tab
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) (H.liftEffect <<< Dialog.showModal)
    pure (Just reply)

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM Tab Action () Void m Unit
handleAction = case _ of
  TabClicked tab -> select tab
  TabKeyPressed event tab -> do
    H.liftEffect (preventDefault event)
    select tab
  where
  select tab = do
    H.put tab
    element <- H.getHTMLElementRef (H.RefLabel (tabId tab))
    for_ element (H.liftEffect <<< HTMLElement.focus)

render :: forall w. Tab -> HH.HTML w Action
render selected = HH.dialog
  [ HP.ref dialogRef
  , ARIA.label "Help"
  , css "board-panel m-auto w-[calc(100%-1.5rem)] max-w-[34rem] max-h-[calc(100dvh-2rem)] grid-rows-[auto_minmax(0,1fr)] overflow-hidden p-0 [@media_screen]:open:grid"
  ]
  [ HH.header [ css "flex flex-row-reverse items-center justify-between px-3 pt-1 pb-px max-[371px]:px-1 sm:px-5" ]
      [ HH.form [ HP.method HP.Dialog ]
          [ Button.submitIcon Button.Secondary [] Icon.Close "Close help" ]
      , HH.div [ css "flex flex-wrap gap-x-1 max-[371px]:gap-x-0 sm:gap-x-4", ARIA.role "tablist", ARIA.label "Help topics" ] (renderTab <$> tabs)
      ]
  , HH.div [ css "grid min-h-0" ] (renderPanel <$> tabs)
  ]
  where
  tabs = [ About, PickingPillars, Reflection, Example ]

  renderTab tab = HH.button
    [ css "board-label border-0 border-b-2 border-solid border-transparent bg-transparent px-1 py-3 text-board-muted hover:bg-board-subtle hover:text-accent focus-visible:focus-ring focus-visible:outline-offset-1 aria-selected:border-accent aria-selected:bg-board-subtle aria-selected:text-accent max-[371px]:text-[0.8125rem]"
    , HP.id (tabId tab)
    , HP.ref (H.RefLabel (tabId tab))
    , HP.type_ HP.ButtonButton
    , HP.tabIndex (if tab == selected then 0 else -1)
    , HP.autofocus (tab == selected)
    , ARIA.role "tab"
    , ARIA.selected (show (tab == selected))
    , ARIA.controls (tabId tab <> "-panel")
    , HE.onClick (const (TabClicked tab))
    , HE.handler' keydown (keyAction tab)
    ]
    [ HH.text (label tab) ]

  renderPanel tab = HH.div
    [ css "col-start-1 row-start-1 flex flex-col overflow-auto overscroll-contain p-4 text-board-control focus-visible:focus-ring aria-hidden:invisible sm:px-6 sm:py-5"
    , HP.id (tabId tab <> "-panel")
    , HP.tabIndex 0
    , ARIA.role "tabpanel"
    , ARIA.labelledBy (tabId tab)
    , ARIA.hidden (show (tab /= selected))
    ]
    (content tab)

  keyAction :: Tab -> Event -> Maybe Action
  keyAction tab event = do
    key <- Keyboard.fromEvent event
    case Keyboard.key key of
      _ | Keyboard.isComposing key || Keyboard.altKey key || Keyboard.ctrlKey key || Keyboard.metaKey key || Keyboard.shiftKey key -> Nothing
      "ArrowLeft" -> Just (TabKeyPressed event (fromMaybe Example (genericPred tab)))
      "ArrowRight" -> Just (TabKeyPressed event (fromMaybe About (genericSucc tab)))
      "Home" -> Just (TabKeyPressed event About)
      "End" -> Just (TabKeyPressed event Example)
      _ -> Nothing

label :: Tab -> String
label = case _ of
  About -> "About"
  PickingPillars -> "Pillars"
  Reflection -> "Reflect"
  Example -> "Example"

content :: forall w action. Tab -> Array (HH.HTML w action)
content = case _ of
  About ->
    [ heading "What is Stilt House?"
    , paragraph "Stilt House is a way to see what’s taking up space in your life..."
    , paragraph "Each House pillar is area you want to pay attention to over the next few days or weeks..."
    , paragraph "Look at the House..."
    ]
  PickingPillars ->
    [ heading "Pick one pillar at a time"
    , paragraph "What's occupying your mind lately? What’s draining you energy? What have you been neglecting?"
    , paragraph "Start with the answer you keep coming back to. If you are frastrated by being tired, 'Rest' might be your first pillar"

    , heading "Add a note to a pillar"
    , paragraph "Expand..."
    , paragraph "Don't write down tasks"
    ]
  Reflection ->
    [ heading "What feels heavy?"
    , paragraph "You can mark notes that feel heavy or leave them all as they are."
    , heading "Adding or removing weight"
    , paragraph "Choose Finish, then Reflect first. Select a note to give it weight. Select it again to remove the weight."
    , paragraph "With a keyboard, use Tab to reach a note and Space or Enter to select it."
    , heading "When you’re ready"
    , paragraph "Back to writing or Escape returns you to writing and keeps your choices. Choose Finish, then Finish house to make the board read-only."
    ]
  Example -> [ Illustration.render Illustration.Help ]
  where
  heading text = HH.h2 [ css "mb-1" ] [ HH.text text ]
  paragraph text = HH.p [ css "mt-0 mb-3 last:mb-0" ] [ HH.text text ]

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "help"

tabId :: Tab -> String
tabId tab = "help-tab-" <> show (genericFromEnum tab)
