-- | Top-level Miso 1.15 MVU application acting as the sole browser state
-- manager for @slidenotes@.
module Slidenotes.Runtime.App
  ( Action (..)
  , slidenotesApp
  , updateModel
  , viewApp
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Miso (App, Effect, View, component, io_, text)
import Miso.CSS (styleInline_)
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.State (get, put)
import Miso.String (ms)
import Miso.Types (Component (..))
import Numeric (showFFloat)

import Slidenotes.Core.Manifest (DeckManifest (..), SlideMeta (..))
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , DeckConfig (..)
  , ShortcutAction (..)
  , SlideIndex (..)
  , SlideTransition
  )
import Slidenotes.FRP.Widgets (WidgetRegistry)
import Slidenotes.Runtime.Bridge
  ( renderAllPrintSlides
  , subscribeKeyboard
  , subscribeResize
  , syncSlideDom
  , syncUrlHash
  , updateSlideStepDom
  )
import Slidenotes.Runtime.Model
import Slidenotes.Runtime.Widgets (WidgetHostPool)

-- | Miso actions driving the presentation runtime.
data Action
  = MsgInit
  | MsgShortcut !ShortcutAction
  | MsgJump !SlideIndex !ClickIndex
  | MsgResize !Double !Double
  | MsgToggleOverview
  deriving (Show, Eq)

-- | Construct the top-level Miso 'App' for a hydrated 'DeckManifest'.
slidenotesApp
  :: WidgetHostPool
  -> WidgetRegistry
  -> DeckManifest
  -> ViewMode
  -> RuntimeState
  -> App RuntimeState Action
slidenotesApp pool registry manifest mode initState =
  (component initState (updateModel pool registry) viewApp)
    { mount = Just MsgInit
    , mountPoint = Just "sn-app"
    , subs =
        case mode of
          ModePrint _ -> []
          _ ->
            [ subscribeKeyboard manifest.config.shortcuts MsgShortcut
            , subscribeResize MsgResize
            ]
    }

-- | Pure state transition + scheduled browser DOM effects.
updateModel
  :: WidgetHostPool
  -> WidgetRegistry
  -> Action
  -> Effect () () RuntimeState Action
updateModel pool registry = \case
  MsgInit -> do
    st <- get
    let (lw, lh, _) =
          computeStageScale
            st.manifest.config
            st.viewportWidth
            st.viewportHeight
    case st.mode of
      ModePrint pm ->
        io_ (renderAllPrintSlides lw lh st.manifest pm)
      _ ->
        io_ $ do
          let tr = resolveSlideTransition st
          syncSlideDom
            pool
            registry
            st.manifest.config.theme
            lw
            lh
            st.slide
            st.click
            st.direction
            tr
            st.manifest.macros
          syncUrlHash st.slide st.click
  MsgShortcut scAct -> do
    prev <- get
    let next = applyShortcutAction scAct prev
    put next
    scheduleDomSync pool registry prev next
  MsgJump sIdx cIdx -> do
    prev <- get
    let next = jumpTo sIdx cIdx prev
    put next
    scheduleDomSync pool registry prev next
  MsgResize w h -> do
    prev <- get
    let next = setViewport w h prev
    put next
    case next.mode of
      ModeNormal -> do
        let (lw, lh, _) = computeStageScale next.manifest.config w h
        io_
          ( updateSlideStepDom
              pool
              next.manifest.config.theme
              next.manifest.macros
              lw
              lh
              next.click
              next.direction
          )
      _ -> pure ()
  MsgToggleOverview -> do
    prev <- get
    let next = toggleOverview prev
    put next
    case next.mode of
      ModeNormal -> do
        let (lw, lh, _) =
              computeStageScale
                next.manifest.config
                next.viewportWidth
                next.viewportHeight
            tr = resolveSlideTransition next
        io_
          ( syncSlideDom
              pool
              registry
              next.manifest.config.theme
              lw
              lh
              next.slide
              next.click
              next.direction
              tr
              next.manifest.macros
          )
      _ -> pure ()

scheduleDomSync
  :: WidgetHostPool
  -> WidgetRegistry
  -> RuntimeState
  -> RuntimeState
  -> Effect () () RuntimeState Action
scheduleDomSync pool registry prev next =
  let (lw, lh, _) =
        computeStageScale
          next.manifest.config
          next.viewportWidth
          next.viewportHeight
   in case next.mode of
        ModeNormal
          | prev.mode /= ModeNormal || prev.slide /= next.slide ->
              io_ $ do
                let tr = resolveSlideTransition next
                syncSlideDom
                  pool
                  registry
                  next.manifest.config.theme
                  lw
                  lh
                  next.slide
                  next.click
                  next.direction
                  tr
                  next.manifest.macros
                syncUrlHash next.slide next.click
          | prev.click /= next.click ->
              io_ $ do
                updateSlideStepDom
                  pool
                  next.manifest.config.theme
                  next.manifest.macros
                  lw
                  lh
                  next.click
                  next.direction
                syncUrlHash next.slide next.click
          | otherwise -> pure ()
        _ -> pure ()

resolveSlideTransition :: RuntimeState -> Maybe SlideTransition
resolveSlideTransition st =
  case currentSlideMeta st of
    Just meta -> case meta.transition of
      Just tr -> Just tr
      Nothing -> Just st.manifest.config.transition
    Nothing -> Just st.manifest.config.transition

-- | Render the Miso virtual DOM container.
viewApp :: RuntimeState -> View () () RuntimeState Action
viewApp st = case st.mode of
  ModePrint _ ->
    H.div_ [HP.id_ "sn-print-root", HP.class_ "sn-print-root"] []
  ModeOverview ->
    viewOverview st
  ModeNormal ->
    let (lw, lh, scale) =
          computeStageScale
            st.manifest.config
            st.viewportWidth
            st.viewportHeight
        stageStyle =
          "width:"
            <> fmtPx lw
            <> ";height:"
            <> fmtPx lh
            <> ";transform:scale("
            <> fmtNum scale
            <> ");"
        slideNum = T.pack (show (st.slide.unSlideIndex + 1))
        totalNum = T.pack (show (max 1 st.slideCount))
        clicksTot = currentSlideClicks st
        hudText =
          slideNum
            <> " / "
            <> totalNum
            <> if clicksTot > 0
              then
                " · "
                  <> T.pack (show st.click.unClickIndex)
                  <> "/"
                  <> T.pack (show clicksTot)
              else ""
     in H.div_
          [HP.class_ "sn-viewport"]
          [ H.div_
              [ HP.id_ "sn-canvas-frame"
              , HP.class_ "sn-canvas-frame"
              , styleInline_ (ms stageStyle)
              ]
              [ H.div_ [HP.id_ "sn-slide-host", HP.class_ "sn-slide-host"] []
              , H.div_ [HP.id_ "sn-overlay-host", HP.class_ "sn-overlay-host"] []
              ]
          , H.div_
              [HP.class_ "sn-hud"]
              [ H.button_
                  [ HP.class_ "sn-hud-btn"
                  , HP.title_ "Previous step"
                  , HE.onClick (MsgShortcut ActPrevStep)
                  ]
                  [text "‹"]
              , H.button_
                  [ HP.class_ "sn-hud-counter"
                  , HP.title_ "Toggle overview (o)"
                  , HE.onClick MsgToggleOverview
                  ]
                  [text (ms hudText)]
              , H.button_
                  [ HP.class_ "sn-hud-btn"
                  , HP.title_ "Next step"
                  , HE.onClick (MsgShortcut ActNextStep)
                  ]
                  [text "›"]
              ]
          ]

viewOverview :: RuntimeState -> View () () RuntimeState Action
viewOverview st =
  H.div_
    [HP.class_ "sn-overview"]
    [ H.div_
        [HP.class_ "sn-overview-header"]
        [ H.h2_ [] [text (ms st.manifest.config.title)]
        , H.button_
            [HP.class_ "sn-hud-btn", HE.onClick MsgToggleOverview]
            [text "Close (o)"]
        ]
    , H.div_
        [HP.class_ "sn-overview-grid"]
        (map (viewOverviewCard st.slide) st.manifest.slides)
    ]

viewOverviewCard :: SlideIndex -> SlideMeta -> View () () RuntimeState Action
viewOverviewCard activeIdx meta =
  let isActive = meta.index == activeIdx
      cls =
        if isActive
          then "sn-overview-card sn-overview-active"
          else "sn-overview-card"
      label =
        fromMaybe
          ("Slide " <> T.pack (show (meta.index.unSlideIndex + 1)))
          meta.title
   in H.button_
        [ HP.class_ cls
        , HE.onClick (MsgJump meta.index (ClickIndex 0))
        ]
        [ H.span_
            [HP.class_ "sn-overview-num"]
            [text (ms (T.pack (show (meta.index.unSlideIndex + 1))))]
        , H.span_ [HP.class_ "sn-overview-title"] [text (ms label)]
        , H.span_ [HP.class_ "sn-overview-meta"] [text (ms meta.layout)]
        ]

fmtPx :: Double -> Text
fmtPx v = fmtNum v <> "px"

fmtNum :: Double -> Text
fmtNum v = T.pack (showFFloat (Just 4) v "")
