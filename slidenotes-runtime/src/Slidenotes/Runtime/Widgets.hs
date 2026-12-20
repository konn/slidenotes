-- | Browser-side Dunai FRP widget host runner for @slidenotes-runtime@.
-- Discovers @.sn-widget@ elements on the active slide, instantiates matching
-- stateful Dunai 'WidgetMSF's from a 'WidgetRegistry', steps them with the
-- active click, direction, theme palette, measured anchors, and interactive
-- 'WidgetEvent's, and mounts the resulting HTML/SVG into each widget container.
module Slidenotes.Runtime.Widgets
  ( WidgetDescriptor (..)
  , ActiveWidget
  , WidgetHostPool
  , newWidgetHostPool
  , cancelWidgetAnimation
  , mountSlideWidgets
  , stepSlideWidgets
  , animateSlideWidgets
  , dispatchWidgetEvent
  , dispatchWidgetEvents
  )
where

import Control.Monad (void, when)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Miso.DSL
  ( FromJSVal (..)
  , Function (..)
  , freeFunction
  , jsg
  , syncCallback2
  , (#)
  )
import Miso.String (MisoString, fromMisoString, ms)

import Slidenotes.Core.Geometry (Rect)
import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.StepCanvas (newWidgetRunner)
import Slidenotes.FRP.Types
  ( WidgetEvent
  , WidgetFrame (..)
  , WidgetProps (..)
  , paletteForTheme
  )
import Slidenotes.FRP.Widgets (WidgetRegistry, lookupWidget)
import Slidenotes.Runtime.Canvas (paintWidgetCanvases)

-- | JSON descriptor read from @window.__snBridge.discoverWidgetsJson()@.
data WidgetDescriptor = WidgetDescriptor
  { idx :: !Int
  , name :: !Text
  , props :: !(Map Text Text)
  , slots :: !(Map Text Text)
  , width :: !Double
  , height :: !Double
  }
  deriving (Show, Eq)

instance FromJSON WidgetDescriptor where
  parseJSON = withObject "WidgetDescriptor" $ \o ->
    WidgetDescriptor
      <$> o .: "idx"
      <*> o .: "name"
      <*> o .:? "props" Aeson..!= Map.empty
      <*> o .:? "slots" Aeson..!= Map.empty
      <*> o .:? "width" Aeson..!= 640
      <*> o .:? "height" Aeson..!= 260

-- | A live stateful widget instance bound to its DOM slot index on the current slide.
data ActiveWidget = ActiveWidget
  { desc :: !WidgetDescriptor
  , stepIO :: !(WidgetFrame -> IO Text)
  , lastHtml :: !(IORef Text)
  }

-- | Mutable pool holding the active slide's instantiated Dunai widgets and
-- the cancellation handle for any in-flight @requestAnimationFrame@ loop.
data WidgetHostPool = WidgetHostPool
  { widgetsRef :: !(IORef [ActiveWidget])
  , stopRafRef :: !(IORef (IO ()))
  }

-- | Create an empty 'WidgetHostPool'.
newWidgetHostPool :: IO WidgetHostPool
newWidgetHostPool = do
  widgetsRef <- newIORef []
  stopRafRef <- newIORef (pure ())
  pure WidgetHostPool{widgetsRef, stopRafRef}

-- | Cancel any active @requestAnimationFrame@ widget animation loop and release
-- its JSFFI callback handle.
cancelWidgetAnimation :: WidgetHostPool -> IO ()
cancelWidgetAnimation pool = do
  stopAction <- readIORef pool.stopRafRef
  writeIORef pool.stopRafRef (pure ())
  stopAction

-- | Discover all @.sn-widget@ containers on the newly hydrated slide,
-- instantiate matching stateful Dunai widgets from @registry@, and render the
-- initial frame.
mountSlideWidgets
  :: WidgetHostPool
  -> WidgetRegistry
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> IO ()
mountSlideWidgets
  pool
  registry
  themeName
  macros
  anchors
  clickIdx
  dir = do
    cancelWidgetAnimation pool
    bridge <- jsg "__snBridge"
    rawVal <- bridge # "discoverWidgetsJson" $ ()
    mJson <- fmap (fromMisoString @Text) <$> fromJSVal rawVal
    let descs = case mJson of
          Nothing -> []
          Just txt ->
            case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 txt)) of
              Left _ -> []
              Right xs -> xs
    active <-
      mapM
        ( \(d, factory) -> do
            runner <-
              newWidgetRunner
                ""
                (factory WidgetProps{props = d.props, slots = d.slots})
            lastRef <- newIORef ""
            pure ActiveWidget{desc = d, stepIO = runner, lastHtml = lastRef}
        )
        [ (d, factory)
        | d <- descs
        , Just factory <- [lookupWidget d.name registry]
        ]
    writeIORef pool.widgetsRef active
    void (stepSlideWidgets pool themeName macros anchors clickIdx dir 1.0)

-- | Advance all mounted widgets on the active slide by @dtSec@ seconds,
-- flushing only changed HTML/SVG into the DOM, and returning 'True' when at
-- least one widget produced new output.
stepSlideWidgets
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> Double
  -> IO Bool
stepSlideWidgets
  pool
  themeName
  macros
  anchors
  clickIdx
  dir
  dtSec = do
    active <- readIORef pool.widgetsRef
    let pal = paletteForTheme themeName
        macrosJson :: MisoString
        macrosJson = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
    bridge <- jsg "__snBridge"
    changedFlags <-
      mapM
        ( \aw -> do
            let frame =
                  WidgetFrame
                    { click = clickIdx
                    , direction = dir
                    , dt = dtSec
                    , elapsed = dtSec
                    , width = aw.desc.width
                    , height = aw.desc.height
                    , palette = pal
                    , anchors
                    , events = []
                    }
            html <- aw.stepIO frame
            prev <- readIORef aw.lastHtml
            if html == prev
              then pure False
              else do
                writeIORef aw.lastHtml html
                let htmlMs :: MisoString
                    htmlMs = ms html
                void
                  $ bridge # "mountWidgetHtml"
                  $ (aw.desc.idx, htmlMs, macrosJson)
                paintWidgetCanvases aw.desc.idx
                pure True
        )
        active
    pure (or changedFlags)

-- | Drive mounted Dunai FRP widgets according to the @StepCanvas@ invariant:
--
-- * On 'StepForward', latches the new click at @dt = 0@ and runs a smooth
--   60/120fps @requestAnimationFrame@ loop until every widget settles (zero
--   idle CPU once finished) or the 2.2s safety cap elapses.
-- * On 'StepBackward' or 'StepJump', cancels any running animation and snaps
--   immediately to the target state.
--
-- SAFETY: The JS callback allocated by 'syncCallback2' is released at most once
-- by 'freeFunction' when the animation settles, times out, or is cancelled by
-- a subsequent step or slide change.
animateSlideWidgets
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> IO ()
animateSlideWidgets pool themeName macros anchors clickIdx dir = do
  cancelWidgetAnimation pool
  active <- readIORef pool.widgetsRef
  case (active, dir) of
    ([], _) -> pure ()
    (_, StepForward) -> do
      -- Latch start state for the new click before the first RAF tick
      void
        ( stepSlideWidgets
            pool
            themeName
            macros
            anchors
            clickIdx
            StepForward
            0.0
        )
      freedRef <- newIORef False
      idleRef <- newIORef (0 :: Int)
      bridge <- jsg "__snBridge"
      cbRef <- newIORef Nothing
      let cleanup = do
            already <- readIORef freedRef
            when (not already) $ do
              writeIORef freedRef True
              void $ bridge # "stopWidgetAnimation" $ ()
              mCb <- readIORef cbRef
              case mCb of
                Nothing -> pure ()
                Just fn -> do
                  writeIORef cbRef Nothing
                  freeFunction fn
      cb <- syncCallback2 $ \dtVal doneVal -> do
        dtSec <- fromMaybe 0.016 <$> fromJSVal dtVal
        isFinal <- fromMaybe False <$> fromJSVal doneVal
        changed <-
          stepSlideWidgets
            pool
            themeName
            macros
            anchors
            clickIdx
            StepForward
            dtSec
        idleCount <-
          if changed
            then do
              writeIORef idleRef 0
              pure 0
            else do
              n <- (+ 1) <$> readIORef idleRef
              writeIORef idleRef n
              pure n
        when (isFinal || idleCount >= 4) $ do
          writeIORef pool.stopRafRef (pure ())
          cleanup
      writeIORef cbRef (Just (Function cb))
      writeIORef pool.stopRafRef cleanup
      void $ bridge # "startWidgetAnimation" $ (2200 :: Double, cb)
    (_, snapDir) ->
      void (stepSlideWidgets pool themeName macros anchors clickIdx snapDir 1.0)

-- | Deliver a single interactive 'WidgetEvent' to a mounted widget by index.
dispatchWidgetEvent
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> Int
  -> WidgetEvent
  -> IO ()
dispatchWidgetEvent pool themeName macros anchors clickIdx dir targetIdx ev =
  dispatchWidgetEvents pool themeName macros anchors clickIdx dir targetIdx [ev]

-- | Deliver a batch of interactive 'WidgetEvent's (e.g. rAF-coalesced drag
-- points) to a single mounted widget by index and flush its re-rendered
-- HTML/SVG into the DOM only if the rendered output actually changed.
dispatchWidgetEvents
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> Int
  -> [WidgetEvent]
  -> IO ()
dispatchWidgetEvents
  pool
  themeName
  macros
  anchors
  clickIdx
  dir
  targetIdx
  evs = do
    active <- readIORef pool.widgetsRef
    let pal = paletteForTheme themeName
        macrosJson :: MisoString
        macrosJson =
          if Map.null macros
            then "{}"
            else ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
    bridge <- jsg "__snBridge"
    mapM_
      ( \aw ->
          if aw.desc.idx /= targetIdx
            then pure ()
            else do
              let frame =
                    WidgetFrame
                      { click = clickIdx
                      , direction = dir
                      , dt = 0
                      , elapsed = 0
                      , width = aw.desc.width
                      , height = aw.desc.height
                      , palette = pal
                      , anchors
                      , events = evs
                      }
              html <- aw.stepIO frame
              prev <- readIORef aw.lastHtml
              when (html /= prev) $ do
                writeIORef aw.lastHtml html
                let htmlMs :: MisoString
                    htmlMs = ms html
                void
                  $ bridge # "mountWidgetHtml"
                  $ (aw.desc.idx, htmlMs, macrosJson)
                paintWidgetCanvases aw.desc.idx
      )
      active
