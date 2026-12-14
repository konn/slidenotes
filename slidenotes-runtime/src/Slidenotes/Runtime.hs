-- | Entry point for booting the Miso 1.15 @slidenotes@ presentation runtime in
-- the browser (with built-in or user-supplied Dunai FRP widget registries),
-- plus live-dev hot-swap support for GHC Wasm browser GHCi sessions.
module Slidenotes.Runtime
  ( startSlidenotes
  , startSlidenotesWith
  , hotSwapWidgetRegistry
  , module Slidenotes.Runtime.Model
  , module Slidenotes.Runtime.Overlay
  , module Slidenotes.Runtime.Widgets
  , module Slidenotes.Runtime.App
  )
where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Miso (defaultEvents, startApp)
import Miso.FFI (consoleError)
import Miso.String (ms)
import System.IO.Unsafe (unsafePerformIO)

import Slidenotes.Core.Types (ClickIndex (..), SlideIndex (..))
import Slidenotes.FRP.Widgets (WidgetRegistry, defaultWidgetRegistry)
import Slidenotes.Runtime.App
import Slidenotes.Runtime.Bridge
  ( clearDevErrorOverlay
  , readEmbeddedManifest
  , readWindowContext
  , triggerHotWidgets
  )
import Slidenotes.Runtime.Model
import Slidenotes.Runtime.Overlay
import Slidenotes.Runtime.Widgets

-- | Process-wide slot holding the active runtime's mutable 'WidgetRegistry'
-- reference so repeated 'startSlidenotesWith' or 'hotSwapWidgetRegistry' calls
-- inside a @GHCI_BROWSER=1@ session swap widgets in-place without re-mounting
-- the Miso application.
--
-- SAFETY: Single-threaded browser Wasm/GHCi runtime singleton initialized once
-- via 'NOINLINE' 'unsafePerformIO' (standard GHC global IORef pattern).
{-# NOINLINE activeRegistrySlot #-}
activeRegistrySlot :: IORef (Maybe (IORef WidgetRegistry))
activeRegistrySlot = unsafePerformIO (newIORef Nothing)

-- | Boot the presentation runtime with all built-in widgets.
startSlidenotes :: IO ()
startSlidenotes = startSlidenotesWith defaultWidgetRegistry

-- | Hot-swap the active 'WidgetRegistry' in-place (preserving current slide,
-- click, and browser state) if the runtime is already running, or boot the
-- runtime with the given registry otherwise.
hotSwapWidgetRegistry :: WidgetRegistry -> IO ()
hotSwapWidgetRegistry = startSlidenotesWith

-- | Boot the presentation runtime with a custom 'WidgetRegistry'. If already
-- booted in the same browser session (e.g. after @:reload@ in GHC Wasm GHCi),
-- atomically swaps the registry and re-mounts the active slide's widgets.
startSlidenotesWith :: WidgetRegistry -> IO ()
startSlidenotesWith registry = do
  existing <- readIORef activeRegistrySlot
  case existing of
    Just regRef -> do
      writeIORef regRef registry
      clearDevErrorOverlay
      triggerHotWidgets
    Nothing -> do
      mRes <- readEmbeddedManifest
      case mRes of
        Left err -> consoleError (ms ("slidenotes-runtime: " <> err))
        Right manifest -> do
          pool <- newWidgetHostPool
          regRef <- newIORef registry
          writeIORef activeRegistrySlot (Just regRef)
          (vw, vh, pathStr, searchStr, hashStr) <- readWindowContext
          let (qMode, mSlide, mClick) = parseQueryAndHash searchStr hashStr
              mode
                | "/presenter" `T.isSuffixOf` pathStr = ModePresenter
                | "/remote" `T.isSuffixOf` pathStr = ModeRemote
                | otherwise = qMode
              st0 = setViewport vw vh (initialRuntimeState manifest mode)
              st1 = case (mode, mSlide, mClick) of
                (ModePrint _, _, _) -> st0
                (_, Nothing, Nothing) -> st0
                (_, msIdx, mcIdx) ->
                  jumpTo
                    (fromMaybe (SlideIndex 0) msIdx)
                    (fromMaybe (ClickIndex 0) mcIdx)
                    st0
          clearDevErrorOverlay
          startApp defaultEvents (slidenotesApp pool regRef manifest mode st1)
