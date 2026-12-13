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
  , mountSlideWidgets
  , stepSlideWidgets
  , dispatchWidgetEvent
  )
where

import Control.Monad (void)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Miso.DSL (FromJSVal (..), jsg, (#))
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
  }

-- | Mutable pool holding the active slide's instantiated Dunai widgets.
newtype WidgetHostPool = WidgetHostPool (IORef [ActiveWidget])

-- | Create an empty 'WidgetHostPool'.
newWidgetHostPool :: IO WidgetHostPool
newWidgetHostPool = WidgetHostPool <$> newIORef []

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
  (WidgetHostPool ref)
  registry
  themeName
  macros
  anchors
  clickIdx
  dir = do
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
            pure ActiveWidget{desc = d, stepIO = runner}
        )
        [ (d, factory)
        | d <- descs
        , Just factory <- [lookupWidget d.name registry]
        ]
    writeIORef ref active
    stepSlideWidgets
      (WidgetHostPool ref)
      themeName
      macros
      anchors
      clickIdx
      dir
      1.0

-- | Advance all mounted widgets on the active slide by @dtSec@ seconds and
-- flush their updated HTML/SVG into the DOM.
stepSlideWidgets
  :: WidgetHostPool
  -> Text
  -> Map Text Text
  -> Map Text Rect
  -> Int
  -> StepDirection
  -> Double
  -> IO ()
stepSlideWidgets
  (WidgetHostPool ref)
  themeName
  macros
  anchors
  clickIdx
  dir
  dtSec = do
    active <- readIORef ref
    let pal = paletteForTheme themeName
        macrosJson :: MisoString
        macrosJson = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
    bridge <- jsg "__snBridge"
    mapM_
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
          let htmlMs :: MisoString
              htmlMs = ms html
          void
            $ bridge # "mountWidgetHtml"
            $ (aw.desc.idx, htmlMs, macrosJson)
      )
      active

-- | Deliver an interactive 'WidgetEvent' to a single mounted widget by index
-- and flush its re-rendered HTML/SVG into the DOM.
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
dispatchWidgetEvent
  (WidgetHostPool ref)
  themeName
  macros
  anchors
  clickIdx
  dir
  targetIdx
  ev = do
    active <- readIORef ref
    let pal = paletteForTheme themeName
        macrosJson :: MisoString
        macrosJson = ms (TE.decodeUtf8 (BSL.toStrict (Aeson.encode macros)))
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
                      , events = [ev]
                      }
              html <- aw.stepIO frame
              let htmlMs :: MisoString
                  htmlMs = ms html
              void
                $ bridge # "mountWidgetHtml"
                $ (aw.desc.idx, htmlMs, macrosJson)
      )
      active
