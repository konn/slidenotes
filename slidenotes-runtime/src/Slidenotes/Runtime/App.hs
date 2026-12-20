-- | Top-level Miso 1.15 MVU application acting as the sole browser state
-- manager for @slidenotes@ (Normal, Overview, Presenter, Remote, and Print modes).
module Slidenotes.Runtime.App
  ( Action (..)
  , slidenotesApp
  , updateModel
  , viewApp
  )
where

import Data.IORef (IORef, readIORef)
import Data.Map.Strict qualified as Map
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
import Slidenotes.Core.Protocol (SyncMessage (..), SyncNavPayload (..))
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , DeckConfig (..)
  , ShortcutAction (..)
  , SlideIndex (..)
  , SlideTransition
  , StepDirection (..)
  )
import Slidenotes.FRP.Types (WidgetEvent)
import Slidenotes.FRP.Widgets (WidgetRegistry)
import Slidenotes.Runtime.Bridge
  ( applyRemoteInkStroke
  , applyRemoteLaser
  , clearDevErrorOverlay
  , clearSlideInk
  , hotReloadCss
  , hotReloadDeckHtml
  , mountPresenterNotes
  , openPresenterWindow
  , reloadWindow
  , renderAllPrintSlides
  , sendSyncMessage
  , setToolFlags
  , showDevErrorOverlay
  , subscribeGestures
  , subscribeHotReload
  , subscribeKeyboard
  , subscribeResize
  , subscribeSyncTransport
  , subscribeWidgetEvents
  , syncSlideDom
  , syncUrlHash
  , toggleFullscreen
  , updateSlideStepDom
  )
import Slidenotes.Runtime.Model
import Slidenotes.Runtime.Widgets (WidgetHostPool, dispatchWidgetEvents)

-- | Miso actions driving the presentation runtime.
data Action
  = MsgInit
  | MsgShortcut !ShortcutAction
  | MsgJump !SlideIndex !ClickIndex
  | MsgResize !Double !Double
  | MsgToggleOverview
  | MsgSync !SyncMessage
  | MsgWidgetEvents !Int ![WidgetEvent]
  | MsgHotManifest !DeckManifest
  | MsgHotWidgets
  deriving (Show, Eq)

-- | Construct the top-level Miso 'App' for a hydrated 'DeckManifest'.
slidenotesApp
  :: WidgetHostPool
  -> IORef WidgetRegistry
  -> DeckManifest
  -> ViewMode
  -> RuntimeState
  -> App RuntimeState Action
slidenotesApp pool registryRef manifest mode initState =
  (component initState (updateModel pool registryRef) viewApp)
    { mount = Just MsgInit
    , mountPoint = Just "sn-app"
    , subs =
        case mode of
          ModePrint _ -> []
          _ ->
            [ subscribeKeyboard manifest.config.shortcuts MsgShortcut
            , subscribeGestures manifest.config.shortcuts MsgShortcut
            , subscribeResize MsgResize
            , subscribeSyncTransport MsgSync
            , subscribeWidgetEvents MsgWidgetEvents
            , subscribeHotReload MsgHotManifest MsgHotWidgets
            ]
    }

-- | Pure state transition + scheduled browser DOM & sync effects.
updateModel
  :: WidgetHostPool
  -> IORef WidgetRegistry
  -> Action
  -> Effect () () RuntimeState Action
updateModel pool registryRef = \case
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
      ModePresenter ->
        io_ $ do
          registry <- readIORef registryRef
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
          mountPresenterNotes st.slide st.manifest.macros
          setToolFlags st.laserActive st.inkActive
      ModeRemote ->
        io_ (mountPresenterNotes st.slide st.manifest.macros)
      _ ->
        io_ $ do
          registry <- readIORef registryRef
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
          setToolFlags st.laserActive st.inkActive
  MsgShortcut scAct -> do
    prev <- get
    case scAct of
      ActOpenPresenter -> io_ openPresenterWindow
      ActToggleFullscreen -> io_ toggleFullscreen
      ActClearInk ->
        io_ $ do
          clearSlideInk prev.slide
          sendSyncMessage (MsgInkClear prev.slide)
      _ -> do
        let next = applyShortcutAction scAct prev
        put next
        scheduleDomSync True pool registryRef prev next
        if prev.laserActive /= next.laserActive
          || prev.inkActive /= next.inkActive
          then io_ (setToolFlags next.laserActive next.inkActive)
          else pure ()
  MsgJump sIdx cIdx -> do
    prev <- get
    let next = jumpTo sIdx cIdx prev
    put next
    scheduleDomSync True pool registryRef prev next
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
              StepJump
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
        io_ $ do
          registry <- readIORef registryRef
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
      _ -> pure ()
  MsgSync syncMsg -> do
    prev <- get
    case syncMsg of
      MsgSyncNav nav -> do
        let next = jumpTo nav.slide nav.click prev
        put next
        scheduleDomSync False pool registryRef prev next
      MsgLaserMove lp -> io_ (applyRemoteLaser lp)
      MsgInkStroke st -> io_ (applyRemoteInkStroke st)
      MsgInkClear sIdx -> io_ (clearSlideInk sIdx)
      MsgReloadDeck _ -> io_ reloadWindow
      MsgHotCss rev -> io_ (hotReloadCss rev)
      MsgHotDeck rev -> io_ (hotReloadDeckHtml rev)
      MsgDevError errMsg -> io_ (showDevErrorOverlay errMsg)
      MsgDevClearError -> io_ clearDevErrorOverlay
      _ -> pure ()
  MsgHotManifest newManifest -> do
    prev <- get
    let next = reloadManifest newManifest prev
    put next
    let (lw, lh, _) =
          computeStageScale
            next.manifest.config
            next.viewportWidth
            next.viewportHeight
    case next.mode of
      ModePrint _ -> pure ()
      ModeRemote -> io_ (mountPresenterNotes next.slide next.manifest.macros)
      ModePresenter ->
        io_ $ do
          registry <- readIORef registryRef
          syncSlideDom
            pool
            registry
            next.manifest.config.theme
            lw
            lh
            next.slide
            next.click
            next.direction
            Nothing
            next.manifest.macros
          mountPresenterNotes next.slide next.manifest.macros
      _ ->
        io_ $ do
          registry <- readIORef registryRef
          syncSlideDom
            pool
            registry
            next.manifest.config.theme
            lw
            lh
            next.slide
            next.click
            next.direction
            Nothing
            next.manifest.macros
          syncUrlHash next.slide next.click
  MsgHotWidgets -> do
    st <- get
    let (lw, lh, _) =
          computeStageScale
            st.manifest.config
            st.viewportWidth
            st.viewportHeight
    case st.mode of
      ModePrint _ -> pure ()
      ModeRemote -> pure ()
      _ ->
        io_ $ do
          registry <- readIORef registryRef
          syncSlideDom
            pool
            registry
            st.manifest.config.theme
            lw
            lh
            st.slide
            st.click
            StepJump
            Nothing
            st.manifest.macros
  MsgWidgetEvents wIdx evs -> do
    st <- get
    io_
      ( dispatchWidgetEvents
          pool
          st.manifest.config.theme
          st.manifest.macros
          Map.empty
          st.click.unClickIndex
          st.direction
          wIdx
          evs
      )

scheduleDomSync
  :: Bool
  -> WidgetHostPool
  -> IORef WidgetRegistry
  -> RuntimeState
  -> RuntimeState
  -> Effect () () RuntimeState Action
scheduleDomSync shouldBroadcast pool registryRef prev next =
  let (lw, lh, _) =
        computeStageScale
          next.manifest.config
          next.viewportWidth
          next.viewportHeight
      navMsg =
        MsgSyncNav
          SyncNavPayload
            { slide = next.slide
            , click = next.click
            , direction = next.direction
            }
      maybeBroadcast =
        if shouldBroadcast
          && (prev.slide /= next.slide || prev.click /= next.click)
          then sendSyncMessage navMsg
          else pure ()
   in case next.mode of
        ModeNormal
          | prev.mode /= ModeNormal || prev.slide /= next.slide ->
              io_ $ do
                registry <- readIORef registryRef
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
                maybeBroadcast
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
                maybeBroadcast
          | otherwise -> pure ()
        ModePresenter ->
          io_ $ do
            let tr = resolveSlideTransition next
            if prev.slide /= next.slide
              then do
                registry <- readIORef registryRef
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
              else
                updateSlideStepDom
                  pool
                  next.manifest.config.theme
                  next.manifest.macros
                  lw
                  lh
                  next.click
                  next.direction
            mountPresenterNotes next.slide next.manifest.macros
            maybeBroadcast
        ModeRemote ->
          io_ $ do
            mountPresenterNotes next.slide next.manifest.macros
            maybeBroadcast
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
  ModePresenter ->
    viewPresenter st
  ModeRemote ->
    viewRemote st
  ModeOverview ->
    viewNormalStage st (Just (viewOverview st))
  ModeNormal ->
    viewNormalStage st Nothing

viewNormalStage
  :: RuntimeState
  -> Maybe (View () () RuntimeState Action)
  -> View () () RuntimeState Action
viewNormalStage st mOverlay =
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
      hudText = formatHudCounter st
   in H.div_
        [HP.class_ "sn-viewport"]
        ( [ H.div_
              [HP.class_ "sn-viewport-inner"]
              [ H.div_
                  [ HP.id_ "sn-canvas-frame"
                  , HP.class_ "sn-canvas-frame"
                  , styleInline_ (ms stageStyle)
                  ]
                  [ H.div_ [HP.id_ "sn-slide-host", HP.class_ "sn-slide-host"] []
                  , H.div_ [HP.id_ "sn-overlay-host", HP.class_ "sn-overlay-host"] []
                  , H.div_ [HP.id_ "sn-ink-layer", HP.class_ "sn-ink-layer"] []
                  , H.div_ [HP.id_ "sn-laser-dot", HP.class_ "sn-laser-dot"] []
                  , H.div_ [HP.id_ "sn-pen-dot", HP.class_ "sn-pen-dot"] []
                  ]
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
              , H.button_
                  [ HP.class_ (if st.laserActive then "sn-hud-btn sn-active" else "sn-hud-btn")
                  , HP.title_ "Laser pointer (l)"
                  , HE.onClick (MsgShortcut ActToggleLaser)
                  ]
                  [text "●"]
              , H.button_
                  [ HP.class_ (if st.inkActive then "sn-hud-btn sn-active" else "sn-hud-btn")
                  , HP.title_ "Draw pen (p)"
                  , HE.onClick (MsgShortcut ActToggleInk)
                  ]
                  [text "✎"]
              , H.button_
                  [ HP.class_ "sn-hud-btn"
                  , HP.title_ "Presenter view (s)"
                  , HE.onClick (MsgShortcut ActOpenPresenter)
                  ]
                  [text "⊞"]
              , H.button_
                  [ HP.class_ "sn-hud-btn"
                  , HP.title_ "Fullscreen (f)"
                  , HE.onClick (MsgShortcut ActToggleFullscreen)
                  ]
                  [text "⛶"]
              ]
          ]
            <> maybe [] (: []) mOverlay
        )

viewPresenter :: RuntimeState -> View () () RuntimeState Action
viewPresenter st =
  let (lw, lh, scale) =
        computeStageScale
          st.manifest.config
          (st.viewportWidth * 0.52)
          (st.viewportHeight * 0.72)
      stageStyle =
        "width:"
          <> fmtPx lw
          <> ";height:"
          <> fmtPx lh
          <> ";transform:scale("
          <> fmtNum scale
          <> ");"
   in H.div_
        [HP.class_ "sn-presenter"]
        [ H.div_
            [HP.class_ "sn-presenter-bar"]
            [ H.strong_ [] [text (ms ("Presenter · " <> st.manifest.config.title))]
            , H.span_ [] [text (ms (formatHudCounter st))]
            ]
        , H.div_
            [HP.class_ "sn-presenter-stage"]
            [ H.div_
                [ HP.id_ "sn-canvas-frame"
                , HP.class_ "sn-canvas-frame"
                , styleInline_ (ms stageStyle)
                ]
                [ H.div_ [HP.id_ "sn-slide-host", HP.class_ "sn-slide-host"] []
                , H.div_ [HP.id_ "sn-overlay-host", HP.class_ "sn-overlay-host"] []
                , H.div_ [HP.id_ "sn-ink-layer", HP.class_ "sn-ink-layer"] []
                , H.div_ [HP.id_ "sn-laser-dot", HP.class_ "sn-laser-dot"] []
                ]
            ]
        , H.div_
            [HP.class_ "sn-presenter-side"]
            [ H.div_
                [HP.class_ "sn-presenter-controls"]
                [ H.button_ [HE.onClick (MsgShortcut ActPrevStep)] [text "‹ Prev"]
                , H.button_ [HE.onClick (MsgShortcut ActNextStep)] [text "Next ›"]
                , H.button_
                    [ HP.class_ (if st.laserActive then "sn-active" else "")
                    , HE.onClick (MsgShortcut ActToggleLaser)
                    ]
                    [text "Laser (l)"]
                , H.button_
                    [ HP.class_ (if st.inkActive then "sn-active" else "")
                    , HE.onClick (MsgShortcut ActToggleInk)
                    ]
                    [text "Pen (p)"]
                , H.button_ [HE.onClick (MsgShortcut ActClearInk)] [text "Clear Ink"]
                ]
            , H.div_ [HP.id_ "sn-presenter-notes", HP.class_ "sn-presenter-notes"] []
            ]
        ]

viewRemote :: RuntimeState -> View () () RuntimeState Action
viewRemote st =
  H.div_
    [HP.class_ "sn-overview"]
    [ H.div_
        [HP.class_ "sn-overview-header"]
        [ H.h2_ [] [text (ms ("Remote · " <> formatHudCounter st))]
        ]
    , H.div_
        [HP.class_ "sn-presenter-controls"]
        [ H.button_ [HE.onClick (MsgShortcut ActPrevStep)] [text "‹ Prev"]
        , H.button_ [HE.onClick (MsgShortcut ActNextStep)] [text "Next ›"]
        , H.button_ [HE.onClick (MsgShortcut ActClearInk)] [text "Clear Ink"]
        ]
    , H.div_ [HP.id_ "sn-presenter-notes", HP.class_ "sn-presenter-notes"] []
    ]

formatHudCounter :: RuntimeState -> Text
formatHudCounter st =
  let slideNum = T.pack (show (st.slide.unSlideIndex + 1))
      totalNum = T.pack (show (max 1 st.slideCount))
      clicksTot = currentSlideClicks st
   in slideNum
        <> " / "
        <> totalNum
        <> if clicksTot > 0
          then
            " · "
              <> T.pack (show st.click.unClickIndex)
              <> "/"
              <> T.pack (show clicksTot)
          else ""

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
