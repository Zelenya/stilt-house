module Landing.Main (main) where

import Prelude

import App.UI.CSS (css)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.Aff as HA
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.VDom.Driver (runUI)
import Web.DOM.Element as Element
import Web.Event.Event (EventType(..))
import Web.HTML as HTML
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window as Window

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  void $ runUI page unit body

data Action = Initialized | ViewportChanged

page :: forall query output m. MonadAff m => H.Component query Unit output m
page = H.mkComponent
  { initialState: const 0.0
  , render
  , eval: H.mkEval H.defaultEval
      { initialize = Just Initialized
      , handleAction = handleAction
      }
  }

cover :: H.RefLabel
cover = H.RefLabel "cover"

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM Number Action () output m Unit
handleAction = case _ of
  Initialized -> do
    window <- H.liftEffect HTML.window
    for_ [ EventType "scroll", EventType "resize" ] \event ->
      void $ H.subscribe $ eventListener event (Window.toEventTarget window) (const (Just ViewportChanged))
    measure
  ViewportChanged -> measure
  where
  measure = do
    element <- H.getHTMLElementRef cover
    for_ element \hero -> do
      { top, height } <- H.liftEffect $ Element.getBoundingClientRect (HTMLElement.toElement hero)
      let progress = clamp 0.0 1.5 (-top / height)
      previous <- H.get
      when (previous /= progress) (H.put progress)

render :: forall w action. Number -> HH.HTML w action
render progress = HH.main [ css "landing", HP.style ("--progress: " <> show progress) ]
  [ HH.header [ css "fixed inset-x-0 top-0 z-10 flex justify-end bg-board-surface px-[5%] py-[clamp(0.75rem,3svh,2rem)]" ]
      [ openApp ]
  , HH.section [ HP.ref cover, css "cover" ]
      [ HH.h1 [ css "m-0 leading-[1.2] font-normal text-balance" ]
          [ HH.text "Shore up a balanced life"
          , HH.br_
          , HH.text "through "
          , HH.span [ css "text-accent" ] [ HH.text "awareness" ]
          ]
      , HH.a
          [ HP.href "#how-it-works"
          , HP.style (if opacity <= 0.0 then "visibility: hidden" else "--link-opacity: " <> show opacity)
          , css "px-3 py-3 font-medium text-board-muted decoration-board-border underline-offset-5 hover:text-accent focus-visible:focus-ring"
          ]
          [ HH.text "How it works" ]
      ]
  , HH.section [ HP.id "how-it-works" ] ([ exampleHouse ] <> (chapter <$> chapters))
  , HH.footer [ css "flex justify-center pb-[6svh]" ] [ openApp ]
  ]
  where
  opacity = 1.0 - 7.5 * progress

exampleHouse :: forall w action. HH.HTML w action
exampleHouse = HH.figure [ css "example-house" ]
  [ HH.img
      [ css "watercolor"
      , HP.src "./app/stilt-house.webp"
      , HP.alt "Watercolor of a wooden house on four stilts above blue waves"
      , HP.width 756
      , HP.height 384
      ]
  , HH.figcaption [ css "example-pillars" ]
      [ pillar "Admin" [ "Backlog" ]
      , pillar "Finances"
          [ "Reassess this month’s budget", "Discuss a loan with a friend", "More meals at home" ]
      , pillar "Leisure" [ "Don’t overwork", "Prioritize sleep" ]
      , pillar "Cold recovery"
          [ "Restock supplements", "Visit the acupuncturist", "Nutrient-rich food", "Light workouts (10 min)", "Groceries" ]
      ]
  ]
  where
  pillar name notes = HH.section_
    [ HH.h2_ [ HH.text name ]
    , HH.ul_ (notes <#> \note -> HH.li_ [ HH.text note ])
    ]

chapters :: Array String
chapters =
  [ "The stilt house at the edge of the sea shore can only be as stable as its pillars. This is a symbol of our own personal stability and how we manage to care for ourselves and set priorities."
  , "I created this because people often set reactive priorities or ones prescribed by the media or society (think new-year resolutions) and don’t take the time to reflect on what they personally need to stay stable."
  , "The idea with the stilt house is to have a tool we can use weekly, monthly, or even daily to get a clear visual understanding of how we are balancing our lives and setting priorities. This, in turn, can help us set boundaries and make clear choices about how we spend our time."
  , "We live in a society that asks a lot of us on any given day: to be good at everything and productive all the time. Most humans can only juggle a few things at a time. The point of this house is to help us choose four main areas that need attention (rather than maintenance) and bring balance into our lives."
  ]

chapter :: forall w action. String -> HH.HTML w action
chapter text = HH.p [ css "chapter m-0 leading-relaxed text-pretty" ] [ HH.text text ]

openApp :: forall w action. HH.HTML w action
openApp = HH.a
  [ HP.href "./app/"
  , css "rounded-lg bg-primary px-7 py-2.5 text-base font-medium text-primary-foreground no-underline hover:bg-primary-hover focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent active:bg-primary-active"
  ]
  [ HH.text "open" ]
