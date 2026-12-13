-- | Entry point for booting the Miso 1.15 @slidenotes@ presentation runtime in
-- the browser (with built-in or user-supplied Dunai FRP widget registries).
module Slidenotes.Runtime
  ( startSlidenotes
  , startSlidenotesWith
  , module Slidenotes.Runtime.Model
  , module Slidenotes.Runtime.Overlay
  , module Slidenotes.Runtime.Widgets
  , module Slidenotes.Runtime.App
  )
where

import Data.Maybe (fromMaybe)
import Miso (defaultEvents, startApp)
import Miso.FFI (consoleError)
import Miso.String (ms)

import Slidenotes.Core.Types (ClickIndex (..), SlideIndex (..))
import Slidenotes.FRP.Widgets (WidgetRegistry, defaultWidgetRegistry)
import Slidenotes.Runtime.App
import Slidenotes.Runtime.Bridge (readEmbeddedManifest, readWindowContext)
import Slidenotes.Runtime.Model
import Slidenotes.Runtime.Overlay
import Slidenotes.Runtime.Widgets

-- | Boot the presentation runtime with all built-in widgets.
startSlidenotes :: IO ()
startSlidenotes = startSlidenotesWith defaultWidgetRegistry

-- | Boot the presentation runtime with a custom 'WidgetRegistry' (e.g. from a
-- user-authored @slidenotes-widgets@ Cabal library).
startSlidenotesWith :: WidgetRegistry -> IO ()
startSlidenotesWith registry = do
  mRes <- readEmbeddedManifest
  case mRes of
    Left err -> consoleError (ms ("slidenotes-runtime: " <> err))
    Right manifest -> do
      pool <- newWidgetHostPool
      (vw, vh, searchStr, hashStr) <- readWindowContext
      let (mode, mSlide, mClick) = parseQueryAndHash searchStr hashStr
          st0 = setViewport vw vh (initialRuntimeState manifest mode)
          st1 = case (mode, mSlide, mClick) of
            (ModePrint _, _, _) -> st0
            (_, Nothing, Nothing) -> st0
            (_, msIdx, mcIdx) ->
              jumpTo
                (fromMaybe (SlideIndex 0) msIdx)
                (fromMaybe (ClickIndex 0) mcIdx)
                st0
      startApp defaultEvents (slidenotesApp pool registry manifest mode st1)
