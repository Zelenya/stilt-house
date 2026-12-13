module App.Onboarding (component) where

import Prelude

import App.UI.Button as Button
import App.UI.CSS (css)
import App.UI.Icon as Icon
import Data.Array as Array
import Data.Bounded.Generic (genericBottom, genericTop)
import Data.Enum (class Enum, enumFromTo, pred, succ)
import Data.Enum.Generic (genericFromEnum, genericPred, genericSucc)
import Data.Foldable (for_)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as ARIA
import Web.Event.Event (Event, EventType(..), preventDefault, target)
import Web.HTML.HTMLDialogElement as Dialog
import Web.HTML.HTMLDivElement as Div
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent.EventTypes (click)

data Step = Welcome | Pillars | Notes | Finishing
  derive (Eq, Ord, Generic)

instance Bounded Step where
  bottom = genericBottom
  top = genericTop

instance Enum Step where
  pred = genericPred
  succ = genericSucc

steps :: Array Step
steps = enumFromTo bottom top

type State = { storageNotice :: Maybe String, step :: Step }

data Destination = GoTo Step | Finish

data Action = Initialized | Navigated Destination | KeyHandled Event (Maybe Destination)

component :: forall query m. MonadEffect m => H.Component query (Maybe String) Unit m
component = H.mkComponent
  { initialState: \storageNotice -> { storageNotice, step: bottom }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialized
      }
  }

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM State Action () Unit m Unit
handleAction = case _ of
  Initialized -> do
    element <- H.getHTMLElementRef dialogRef
    for_ (element >>= Dialog.fromHTMLElement) \dialog -> H.liftEffect (Dialog.showModal dialog)
  Navigated destination -> navigate destination
  KeyHandled event destination -> do
    H.liftEffect (preventDefault event)
    for_ destination navigate
  where
  navigate = case _ of
    GoTo step -> H.modify_ _ { step = step }
    Finish -> H.raise unit

dialogRef :: H.RefLabel
dialogRef = H.RefLabel "onboarding"

render :: forall w. State -> HH.HTML w Action
render { storageNotice, step } = HH.dialog
  [ HP.ref dialogRef
  , css "onboarding shadow-xl shadow-board-control/15"
  , ARIA.label "Onboarding"
  , HE.handler (EventType "cancel") (const (Navigated Finish))
  , HE.handler' keydown keyAction
  ]
  [ HH.div
      [ css "onboarding-viewport"
      , HP.tabIndex (-1)
      , HP.attr (HH.AttrName "autofocus") ""
      ]
      [ HH.div
          [ css "onboarding-track"
          , HP.style ("--step: " <> show index)
          ]
          (renderStep <$> steps)
      ]
  , HH.p [ css "sr-only", ARIA.role "status", ARIA.atomic "true" ]
      [ HH.text announcement ]
  , HH.footer [ css "onboarding-footer" ]
      [ Button.render HP.ButtonButton Button.Secondary (circle <> " border-board-border")
          [ ARIA.label "Back"
          , ARIA.disabled (show (isNothing previous))
          , HP.tabIndex (if isNothing previous then -1 else 0)
          , HE.handler' click (const (Navigated <<< GoTo <$> previous))
          ]
          [ Icon.render Icon.ArrowLeft ]
      , HH.div [ css "onboarding-dots", ARIA.hidden "true" ] $ steps <#> \item ->
          HH.span [ css (if item == step then "onboarding-dot onboarding-dot-current" else "onboarding-dot") ] []
      , Button.render HP.ButtonButton Button.Primary (circle <> " border-transparent")
          [ ARIA.label forward.label
          , HE.onClick (const (Navigated forward.destination))
          ]
          [ Icon.render forward.icon ]
      ]
  , maybe (HH.text "") (\notice -> HH.p [ css "onboarding-notice", ARIA.role "status" ] [ HH.text notice ]) storageNotice
  ]
  where
  circle = "grid size-11 shrink-0 place-items-center rounded-full p-0"
  previous = pred step
  forward = case succ step of
    Just next -> { destination: GoTo next, label: "Next", icon: Icon.ArrowRight }
    Nothing -> { destination: Finish, label: "Finish onboarding", icon: Icon.Check }
  index = genericFromEnum step
  announcement = "Step " <> show (index + 1) <> " of " <> show (Array.length steps) <> ". "
    <> stepText step

  keyAction :: Event -> Maybe Action
  keyAction event = do
    key <- Keyboard.fromEvent event
    case Keyboard.key key of
      _ | Keyboard.isComposing key -> Nothing
      "Enter" | Keyboard.repeat key -> Just (KeyHandled event Nothing)
      _ | Keyboard.altKey key || Keyboard.ctrlKey key || Keyboard.metaKey key || Keyboard.shiftKey key -> Nothing
      "ArrowLeft" -> (navigate <<< GoTo) <$> previous
      "ArrowRight" -> case forward.destination of
        GoTo _ -> Just (navigate forward.destination)
        Finish -> Nothing
      "Enter" | onDialogSurface -> Just (navigate forward.destination)
      _ -> Nothing
    where
    navigate = KeyHandled event <<< Just
    onDialogSurface = isJust (target event >>= Dialog.fromEventTarget)
      || isJust (target event >>= Div.fromEventTarget)

  renderStep :: Step -> HH.HTML w Action
  renderStep item = HH.article [ css "onboarding-slide", ARIA.hidden (show (step /= item)) ]
    [ HH.div
        [ css "onboarding-art bg-accent-surface"
        , ARIA.hidden "true"
        ]
        []
    , HH.p_ [ HH.text (stepText item) ]
    ]

stepText :: Step -> String
stepText = case _ of
  Welcome -> "This is not a TODO app. See what’s taking up space in your life and where you want to find more balance"
  Pillars -> "Pick four areas of your life to focus on for the next couple of days or weeks"
  Notes -> "Write down what’s on your mind under each pillar"
  Finishing -> "Finish ... When you’re ready, start again with a fresh set of pillars."
