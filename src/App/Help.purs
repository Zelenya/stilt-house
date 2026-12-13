module App.Help (Tab(..), Query(..), component) where

import Prelude

import App.UI.CSS (css)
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

data Tab = About | PickingPillars | Example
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
  , css "help m-auto w-[calc(100%-1.5rem)] max-w-[34rem] max-h-[calc(100dvh-2rem)] grid-rows-[auto_minmax(0,1fr)] overflow-hidden rounded-2xl border border-solid border-board-border bg-board-surface p-0 text-inherit shadow-xl shadow-board-control/15 backdrop:bg-board-control/30 [@media_screen]:open:grid"
  ]
  [ HH.header [ css "flex flex-row-reverse items-center justify-between border-0 border-b border-solid border-board-subtle px-3 pt-1 sm:px-5" ]
      [ HH.form [ HP.method HP.Dialog ]
          [ HH.button
              [ HP.type_ HP.ButtonSubmit
              , ARIA.label "Close help"
              , css "grid size-8 place-items-center rounded-lg border-0 bg-transparent text-board-muted hover:bg-board-subtle focus-visible:focus-ring"
              ]
              [ Icon.render Icon.Close ]
          ]
      , HH.div [ css "flex gap-2 sm:gap-4", ARIA.role "tablist", ARIA.label "Help topics" ] (renderTab <$> tabs)
      ]
  , HH.div [ css "grid min-h-0" ] (renderPanel <$> tabs)
  ]
  where
  tabs = [ About, PickingPillars, Example ]

  renderTab tab = HH.button
    [ css "border-0 border-b-2 border-solid border-transparent bg-transparent px-1 py-3 text-sm font-medium text-board-muted hover:text-accent focus-visible:focus-ring aria-selected:border-accent aria-selected:text-accent max-[360px]:text-xs"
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
    [ css "col-start-1 row-start-1 flex flex-col overflow-auto overscroll-contain p-4 text-[0.9375rem] leading-relaxed text-board-control focus-visible:focus-ring aria-hidden:invisible sm:px-6 sm:py-5"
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
  PickingPillars -> "Picking pillars"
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
  Example ->
    [ HH.img
        [ css "house-illustration my-auto h-auto w-full shrink-0"
        , HP.src "./stilt-house.webp"
        , HP.alt "Watercolor of a wooden house on four stilts above blue waves"
        , HP.width 756
        , HP.height 384
        ]
    ]
  where
  heading text = HH.h2 [ css "mb-1 text-base text-board-control" ] [ HH.text text ]
  paragraph text = HH.p [ css "mt-0 mb-3 last:mb-0" ] [ HH.text text ]

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "help"

tabId :: Tab -> String
tabId tab = "help-tab-" <> show (genericFromEnum tab)
