-- | Browser DOM / KaTeX / Magic Move / SVG overlay / Dunai FRP widget /
-- Presenter Sync / Laser / Ink JSFFI bridge built on 'Miso.DSL'.
module Slidenotes.Runtime.Bridge
  ( readEmbeddedManifest
  , readWindowContext
  , syncSlideDom
  , updateSlideStepDom
  , renderAllPrintSlides
  , syncUrlHash
  , subscribeKeyboard
  , subscribeGestures
  , subscribeResize
  , subscribeSyncTransport
  , subscribeWidgetEvents
  , subscribeHotReload
  , sendSyncMessage
  , openPresenterWindow
  , toggleFullscreen
  , mountPresenterNotes
  , setToolFlags
  , applyRemoteLaser
  , applyRemoteInkStroke
  , clearSlideInk
  , reloadWindow
  , hotReloadCss
  , hotReloadDeckHtml
  , triggerHotWidgets
  , showDevErrorOverlay
  , clearDevErrorOverlay
  )
where

import Control.Monad (void, when)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Miso.DSL
  ( FromJSVal (..)
  , Function (..)
  , JSVal
  , freeFunction
  , isNull
  , isUndefined
  , jsg
  , syncCallback1
  , syncCallback2
  , (!)
  , (#)
  )
import Miso.Effect (Sub)
import Miso.String (MisoString, fromMisoString, ms)
import Miso.Subscription.Util (createSub)

import Slidenotes.Core.Geometry (Rect)
import Slidenotes.Core.Manifest (DeckManifest (..), SlideMeta (..))
import Slidenotes.Core.Protocol
  ( InkStroke
  , LaserMovePayload (..)
  , SyncMessage
  , normalizedX
  , normalizedY
  )
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , ShortcutAction
  , ShortcutConfig (..)
  , SlideIndex (..)
  , SlideTransition
  , StepDirection (..)
  , renderSlideTransition
  )
import Slidenotes.FRP.Types (WidgetEvent)
import Slidenotes.FRP.Widgets (WidgetRegistry)
import Slidenotes.Runtime.Model
  ( PrintMode (..)
  , decodeGestureEvent
  , hasDoubleClickBinding
  , hasDoubleTapBinding
  , normalizeKeyCombo
  , resolveGesture
  , resolveShortcut
  )
import Slidenotes.Runtime.Overlay (MeasuredOverlay (..), buildOverlaySvg)
import Slidenotes.Runtime.Widgets
  ( WidgetHostPool
  , animateSlideWidgets
  , mountSlideWidgets
  )

-- | Read and decode the inline @\<script id="sn-manifest"\>@ JSON manifest.
readEmbeddedManifest :: IO (Either Text DeckManifest)
readEmbeddedManifest = do
  bridge <- jsg "__snBridge"
  rawVal <- bridge # "readManifestText" $ ()
  mText <- fmap (fromMisoString @Text) <$> fromJSVal rawVal
  case mText of
    Nothing -> pure (Left "Missing #sn-manifest element in document")
    Just txt ->
      case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 txt)) of
        Left err ->
          pure (Left ("Failed to decode DeckManifest: " <> T.pack err))
        Right manifest -> pure (Right manifest)

-- | Read @(viewportWidth, viewportHeight, pathname, search, hash)@.
readWindowContext :: IO (Double, Double, Text, Text, Text)
readWindowContext = do
  bridge <- jsg "__snBridge"
  wVal <- bridge # "readViewportWidth" $ ()
  hVal <- bridge # "readViewportHeight" $ ()
  win <- jsg "window"
  loc <- win ! "location"
  pathVal <- loc ! "pathname"
  searchVal <- loc ! "search"
  hashVal <- loc ! "hash"
  w <- fromMaybe 1024 <$> fromJSVal wVal
  h <- fromMaybe 576 <$> fromJSVal hVal
  p <- maybe "" (fromMisoString @Text) <$> fromJSVal pathVal
  s <- maybe "" (fromMisoString @Text) <$> fromJSVal searchVal
  ha <- maybe "" (fromMisoString @Text) <$> fromJSVal hashVal
  pure (w, h, p, s, ha)

-- | Swap the active slide DOM, run KaTeX, trigger transitions & Magic Move,
-- apply click state, synthesize SVG overlays, and mount Dunai FRP widgets.
syncSlideDom
  :: WidgetHostPool
  -> WidgetRegistry
  -> Text
  -> Double
  -> Double
  -> SlideIndex
  -> ClickIndex
  -> StepDirection
  -> Maybe SlideTransition
  -> Map Text Text
  -> IO ()
syncSlideDom
  pool
  registry
  themeName
  logicalW
  logicalH
  (SlideIndex sIdx)
  (ClickIndex cIdx)
  dir
  mTr
  macros = do
    bridge <- jsg "__snBridge"
    let trName :: MisoString
        trName = ms (maybe "" renderSlideTransition mTr)
        dirName :: MisoString
        dirName = ms (renderDir dir)
        macrosJson :: MisoString
        macrosJson = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
    void
      $ bridge # "swapSlide"
      $ (sIdx, cIdx, dirName, trName, macrosJson)
    anchors0 <- measureOverlayAnchors logicalW logicalH
    mountSlideWidgets pool registry themeName macros anchors0 cIdx dir
    void $ refreshSvgOverlay logicalW logicalH cIdx dir

-- | Fast path when stepping clicks within the same slide.
updateSlideStepDom
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Double
  -> Double
  -> ClickIndex
  -> StepDirection
  -> IO ()
updateSlideStepDom pool themeName macros logicalW logicalH (ClickIndex cIdx) dir = do
  bridge <- jsg "__snBridge"
  let dirName :: MisoString
      dirName = ms (renderDir dir)
  void $ bridge # "applyClickStep" $ (cIdx, dirName)
  anchors <- refreshSvgOverlay logicalW logicalH cIdx dir
  animateSlideWidgets pool themeName macros anchors cIdx dir

-- | Measure all slide anchors without mounting an intermediate SVG overlay.
measureOverlayAnchors :: Double -> Double -> IO (Map Text Rect)
measureOverlayAnchors logicalW logicalH = do
  bridge <- jsg "__snBridge"
  jsonVal <- bridge # "measureOverlayJson" $ (logicalW, logicalH)
  mJson <- fmap (fromMisoString @Text) <$> fromJSVal jsonVal
  case mJson of
    Nothing -> pure Map.empty
    Just rawJson ->
      case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 rawJson)) of
        Left _ -> pure Map.empty
        Right (measured :: MeasuredOverlay) -> pure measured.anchors

-- | Measure all slide anchors, render SVG overlay in pure Haskell, return anchors.
refreshSvgOverlay
  :: Double -> Double -> Int -> StepDirection -> IO (Map Text Rect)
refreshSvgOverlay logicalW logicalH cIdx dir = do
  bridge <- jsg "__snBridge"
  jsonVal <- bridge # "measureOverlayJson" $ (logicalW, logicalH)
  mJson <- fmap (fromMisoString @Text) <$> fromJSVal jsonVal
  case mJson of
    Nothing -> pure Map.empty
    Just rawJson ->
      case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 rawJson)) of
        Left _ -> pure Map.empty
        Right (measured :: MeasuredOverlay) -> do
          let svgHtml :: MisoString
              svgHtml = ms (buildOverlaySvg logicalW logicalH cIdx dir measured)
          void $ bridge # "mountOverlaySvg" $ [svgHtml]
          pure measured.anchors

-- | Expand all slides into @#sn-print-root@ for @?print@ PDF export.
renderAllPrintSlides :: Double -> Double -> DeckManifest -> PrintMode -> IO ()
renderAllPrintSlides logicalW logicalH manifest printMode = do
  bridge <- jsg "__snBridge"
  let macrosJson :: MisoString
      macrosJson =
        ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode manifest.macros)))
      isSteps = printMode == PrintSteps
      pages =
        [ (meta.index.unSlideIndex, c)
        | meta <- manifest.slides
        , c <-
            if isSteps
              then [0 .. meta.clicksTotal]
              else [meta.clicksTotal]
        ]
  void $ bridge # "clearPrintRoot" $ ()
  mapM_
    ( \(sIdx, cIdx) -> do
        jsonVal <-
          bridge # "appendPrintPage" $
            (sIdx, cIdx, macrosJson, logicalW, logicalH)
        mJson <- fmap (fromMisoString @Text) <$> fromJSVal jsonVal
        case mJson of
          Nothing -> pure ()
          Just rawJson ->
            case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 rawJson)) of
              Left _ -> pure ()
              Right (measured :: MeasuredOverlay) -> do
                let svgHtml :: MisoString
                    svgHtml =
                      ms
                        ( buildOverlaySvg
                            logicalW
                            logicalH
                            cIdx
                            StepJump
                            measured
                        )
                void $ bridge # "mountLastPrintOverlaySvg" $ [svgHtml]
    )
    pages
  void $ bridge # "markReady" $ ()

-- | Update @window.location.hash@ via @history.replaceState@.
syncUrlHash :: SlideIndex -> ClickIndex -> IO ()
syncUrlHash (SlideIndex sIdx) (ClickIndex cIdx) = do
  bridge <- jsg "__snBridge"
  let hashStr :: MisoString
      hashStr =
        ms
          ( "#s="
              <> T.pack (show (sIdx + 1))
              <> if cIdx > 0 then "&c=" <> T.pack (show cIdx) else ""
          )
  void $ bridge # "syncHash" $ [hashStr]

-- | Broadcast a 'SyncMessage' over BroadcastChannel and WebSocket (if connected).
sendSyncMessage :: SyncMessage -> IO ()
sendSyncMessage msg = do
  bridge <- jsg "__snBridge"
  let raw :: MisoString
      raw = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode msg)))
  void $ bridge # "sendSyncJson" $ [raw]

-- | Open the synchronized Presenter View window (@?presenter=1@).
openPresenterWindow :: IO ()
openPresenterWindow = do
  bridge <- jsg "__snBridge"
  void $ bridge # "openPresenterWindow" $ ()

-- | Toggle browser Fullscreen API on the document root.
toggleFullscreen :: IO ()
toggleFullscreen = do
  bridge <- jsg "__snBridge"
  void $ bridge # "toggleFullscreen" $ ()

-- | Populate @#sn-presenter-notes@ from the active slide's notes template and
-- render any KaTeX math using the deck's macro dictionary.
mountPresenterNotes :: SlideIndex -> Map Text Text -> IO ()
mountPresenterNotes (SlideIndex sIdx) macros = do
  bridge <- jsg "__snBridge"
  let macrosJson :: MisoString
      macrosJson = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
  void $ bridge # "mountPresenterNotes" $ (sIdx, macrosJson)

-- | Toggle interactive browser laser pointer and ink drawing cursors/handlers.
setToolFlags :: Bool -> Bool -> IO ()
setToolFlags laserOn inkOn = do
  bridge <- jsg "__snBridge"
  void $ bridge # "setToolFlags" $ (laserOn, inkOn)

-- | Update the virtual laser dot from a remote 'LaserMovePayload'.
applyRemoteLaser :: LaserMovePayload -> IO ()
applyRemoteLaser payload = do
  bridge <- jsg "__snBridge"
  void
    $ bridge # "applyRemoteLaser"
    $ ( payload.active
      , normalizedX payload.position
      , normalizedY payload.position
      )

-- | Draw an incoming synced 'InkStroke' onto the active slide's ink layer.
applyRemoteInkStroke :: InkStroke -> IO ()
applyRemoteInkStroke stroke = do
  bridge <- jsg "__snBridge"
  let raw :: MisoString
      raw = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode stroke)))
  void $ bridge # "applyInkStrokeJson" $ [raw]

-- | Clear vector ink strokes for a given slide.
clearSlideInk :: SlideIndex -> IO ()
clearSlideInk (SlideIndex sIdx) = do
  bridge <- jsg "__snBridge"
  void $ bridge # "clearInkForSlide" $ [sIdx]

-- | Reload the browser page on live-reload notification.
reloadWindow :: IO ()
reloadWindow = do
  bridge <- jsg "__snBridge"
  void $ bridge # "reloadWindow" $ ()

-- | Refresh stylesheets in-place without reloading the page or Wasm runtime.
hotReloadCss :: Text -> IO ()
hotReloadCss rev = do
  bridge <- jsg "__snBridge"
  void $ bridge # "hotReloadCss" $ [ms rev]

-- | Fetch updated prerendered slide templates & manifest HTML in-place without
-- reloading the Wasm runtime, then emit a manifest hot-reload event.
hotReloadDeckHtml :: Text -> IO ()
hotReloadDeckHtml rev = do
  bridge <- jsg "__snBridge"
  void $ bridge # "hotReloadDeckHtml" $ [ms rev]

-- | Signal the active Miso runtime to re-mount widgets on the current slide
-- using the freshly hot-swapped 'WidgetRegistry'.
triggerHotWidgets :: IO ()
triggerHotWidgets = do
  bridge <- jsg "__snBridge"
  void $ bridge # "triggerHotWidgets" $ ()

-- | Display a non-destructive floating compiler error overlay in dev mode.
showDevErrorOverlay :: Text -> IO ()
showDevErrorOverlay errMsg = do
  bridge <- jsg "__snBridge"
  void $ bridge # "showDevErrorOverlay" $ [ms errMsg]

-- | Dismiss the dev-mode compiler error overlay.
clearDevErrorOverlay :: IO ()
clearDevErrorOverlay = do
  bridge <- jsg "__snBridge"
  void $ bridge # "clearDevErrorOverlay" $ ()

-- | Miso 'Sub' listening to live-dev hot-reload triggers (@"manifest"@ after
-- in-place HTML template swap, and @"widgets"@ after GHCi widget hot-swap).
-- SAFETY: The JS callback allocated by 'syncCallback1' is released by
-- 'freeFunction' inside 'createSub'\'s bracket cleanup on unmount.
subscribeHotReload
  :: (DeckManifest -> action)
  -> action
  -> Sub model action
subscribeHotReload onManifest onWidgets sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback1 $ \kindVal -> do
        mKind <- fmap (fromMisoString @Text) <$> fromJSVal kindVal
        case mKind of
          Just "manifest" -> do
            mRes <- readEmbeddedManifest
            case mRes of
              Right newManifest -> sink (onManifest newManifest)
              Left _ -> pure ()
          Just "widgets" -> sink onWidgets
          _ -> pure ()
      void $ bridge # "addHotReloadListener" $ [cb]
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeHotReloadListener" $ [cb]
      freeFunction (Function cb)

-- | Miso 'Sub' listening to incoming 'SyncMessage's from BroadcastChannel or WebSocket.
-- SAFETY: The JS callback allocated by 'syncCallback1' is released by
-- 'freeFunction' inside 'createSub'\'s bracket cleanup on unmount.
subscribeSyncTransport :: (SyncMessage -> action) -> Sub model action
subscribeSyncTransport toAction sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback1 $ \strVal -> do
        mTxt <- fmap (fromMisoString @Text) <$> fromJSVal strVal
        case mTxt of
          Nothing -> pure ()
          Just txt ->
            case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 txt)) of
              Right msg -> sink (toAction msg)
              Left _ -> pure ()
      void $ bridge # "addSyncListener" $ [cb]
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeSyncListener" $ [cb]
      freeFunction (Function cb)

-- | Miso 'Sub' listening to global keyboard shortcuts with fast repeat throttling.
-- SAFETY: The JS callback allocated by 'syncCallback1' is released on unmount.
subscribeKeyboard
  :: ShortcutConfig
  -> (ShortcutAction -> action)
  -> Sub model action
subscribeKeyboard cfg toAction sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback1 $ \evVal -> do
        mCombo <- decodeKeyEvent evVal
        case mCombo >>= resolveShortcut cfg of
          Nothing -> pure ()
          Just act -> do
            void $ evVal # "preventDefault" $ ()
            sink (toAction act)
      void
        $ bridge # "addKeyListener"
        $ (cfg.repeatInitialMs, cfg.repeatIntervalMs, cb)
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeKeyListener" $ [cb]
      freeFunction (Function cb)

    decodeKeyEvent :: JSVal -> IO (Maybe Text)
    decodeKeyEvent ev = do
      keyVal <- ev ! "key"
      nullOrUndef <- (||) <$> isNull keyVal <*> isUndefined keyVal
      if nullOrUndef
        then pure Nothing
        else do
          mKey <- fmap (fromMisoString @Text) <$> fromJSVal keyVal
          ctrl <- fromMaybe False <$> (fromJSVal =<< (ev ! "ctrlKey"))
          alt <- fromMaybe False <$> (fromJSVal =<< (ev ! "altKey"))
          meta <- fromMaybe False <$> (fromJSVal =<< (ev ! "metaKey"))
          shift <- fromMaybe False <$> (fromJSVal =<< (ev ! "shiftKey"))
          pure (normalizeKeyCombo ctrl alt meta shift <$> mKey)

-- | Miso 'Sub' reporting interactive pointer, hover, and button events from
-- mounted @.sn-widget@ containers. Accepts either a single JSON 'WidgetEvent'
-- or a rAF-coalesced JSON array of 'WidgetEvent's.
-- SAFETY: The JS callback allocated by 'syncCallback2' is freed on unmount.
subscribeWidgetEvents :: (Int -> [WidgetEvent] -> action) -> Sub model action
subscribeWidgetEvents toAction sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback2 $ \idxVal jsonVal -> do
        mIdx <- fromJSVal idxVal
        mTxt <- fmap (fromMisoString @Text) <$> fromJSVal jsonVal
        case (mIdx, mTxt) of
          (Just wIdx, Just txt) ->
            let raw = BSL.fromStrict (TE.encodeUtf8 txt)
             in case Aeson.eitherDecode @[WidgetEvent] raw of
                  Right evs | not (null evs) -> sink (toAction wIdx evs)
                  _ ->
                    case Aeson.eitherDecode @WidgetEvent raw of
                      Right ev -> sink (toAction wIdx [ev])
                      Left _ -> pure ()
          _ -> pure ()
      void $ bridge # "addWidgetEventListener" $ [cb]
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeWidgetEventListener" $ [cb]
      freeFunction (Function cb)

-- | Miso 'Sub' reporting unified pointer\/touch gestures (tap, double-tap,
-- click, double-click, and 4-way swipes) resolved through 'ShortcutConfig'.
-- SAFETY: The JS callback allocated by 'syncCallback2' is released by
-- 'freeFunction' inside 'createSub'\'s bracket cleanup on unmount.
subscribeGestures
  :: ShortcutConfig
  -> (ShortcutAction -> action)
  -> Sub model action
subscribeGestures cfg toAction sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback2 $ \kindVal argVal -> do
        mKind <- fmap (fromMisoString @Text) <$> fromJSVal kindVal
        mArg <- fmap (fromMisoString @Text) <$> fromJSVal argVal
        case (mKind, mArg) of
          (Just kindTxt, Just argTxt) ->
            case decodeGestureEvent kindTxt argTxt >>= resolveGesture cfg of
              Just act -> sink (toAction act)
              Nothing -> pure ()
          _ -> pure ()
      void
        $ bridge # "addGestureListener"
        $ (hasDoubleTapBinding cfg, hasDoubleClickBinding cfg, cb)
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeGestureListener" $ [cb]
      freeFunction (Function cb)

-- | Miso 'Sub' reporting browser viewport resize events.
-- SAFETY: The JS callback allocated by 'syncCallback2' is freed on unmount.
subscribeResize :: (Double -> Double -> action) -> Sub model action
subscribeResize toAction sink _getModel =
  createSub acquire release sink _getModel
  where
    acquire = do
      bridge <- jsg "__snBridge"
      cb <- syncCallback2 $ \wVal hVal -> do
        mw <- fromJSVal wVal
        mh <- fromJSVal hVal
        case (mw, mh) of
          (Just w, Just h) -> when (w > 0 && h > 0) (sink (toAction w h))
          _ -> pure ()
      void $ bridge # "addResizeListener" $ [cb]
      pure (bridge, cb)

    release (bridge, cb) = do
      void $ bridge # "removeResizeListener" $ [cb]
      freeFunction (Function cb)

renderDir :: StepDirection -> Text
renderDir = \case
  StepForward -> "forward"
  StepBackward -> "backward"
  StepJump -> "jump"
