-- | Browser DOM / KaTeX / Magic Move / SVG overlay / Dunai FRP widget JSFFI
-- bridge built on 'Miso.DSL'. Compiles on both native GHC and GHC Wasm.
module Slidenotes.Runtime.Bridge
  ( readEmbeddedManifest
  , readWindowContext
  , syncSlideDom
  , updateSlideStepDom
  , renderAllPrintSlides
  , syncUrlHash
  , subscribeKeyboard
  , subscribeResize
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
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , ShortcutAction
  , ShortcutConfig (..)
  , SlideIndex (..)
  , SlideTransition
  , StepDirection (..)
  , renderSlideTransition
  )
import Slidenotes.FRP.Widgets (WidgetRegistry)
import Slidenotes.Runtime.Model
  ( PrintMode (..)
  , normalizeKeyCombo
  , resolveShortcut
  )
import Slidenotes.Runtime.Overlay (MeasuredOverlay (..), buildOverlaySvg)
import Slidenotes.Runtime.Widgets
  ( WidgetHostPool
  , mountSlideWidgets
  , stepSlideWidgets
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

-- | Read @(window.innerWidth, window.innerHeight, location.search, location.hash)@.
readWindowContext :: IO (Double, Double, Text, Text)
readWindowContext = do
  win <- jsg "window"
  wVal <- win ! "innerWidth"
  hVal <- win ! "innerHeight"
  loc <- win ! "location"
  searchVal <- loc ! "search"
  hashVal <- loc ! "hash"
  w <- fromMaybe 1024 <$> fromJSVal wVal
  h <- fromMaybe 576 <$> fromJSVal hVal
  s <- maybe "" (fromMisoString @Text) <$> fromJSVal searchVal
  ha <- maybe "" (fromMisoString @Text) <$> fromJSVal hashVal
  pure (w, h, s, ha)

-- | Swap the active slide DOM from @\<template id="sn-slide-N"\>@, run KaTeX
-- rendering, trigger Magic Move FLIP / slide transitions, apply click state,
-- synthesize the TikZ-style SVG overlay, and mount Dunai FRP widgets.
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
    anchors <- refreshSvgOverlay logicalW logicalH cIdx dir
    mountSlideWidgets pool registry themeName macros anchors cIdx dir

-- | Fast path when stepping clicks within the same slide: updates click
-- visibility, build animations, @data-class-at@, stepped code highlights,
-- Dunai FRP widgets, and SVG overlays without re-cloning the slide template.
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
  stepSlideWidgets pool themeName macros anchors cIdx dir 0.5

-- | Measure all slide anchors via JSFFI, compute connector & ring SVG paths in
-- pure Haskell ('buildOverlaySvg'), mount the SVG, and return measured anchors.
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

-- | Miso 'Sub' listening to global keyboard shortcuts with fast repeat throttling.
-- SAFETY: The JS callback allocated by 'syncCallback1' is released by
-- 'freeFunction' inside 'createSub'\'s bracket cleanup on unmount.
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
