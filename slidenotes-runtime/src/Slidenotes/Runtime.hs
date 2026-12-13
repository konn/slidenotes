-- | Entry point for booting the Miso 1.15 @slidenotes@ presentation runtime in
-- the browser.
module Slidenotes.Runtime
  ( startSlidenotes
  , module Slidenotes.Runtime.Model
  , module Slidenotes.Runtime.Overlay
  , module Slidenotes.Runtime.App
  )
where

import Data.Maybe (fromMaybe)
import Miso (defaultEvents, startApp)
import Miso.FFI (consoleError)
import Miso.String (ms)

import Slidenotes.Core.Types (ClickIndex (..), SlideIndex (..))
import Slidenotes.Runtime.App
import Slidenotes.Runtime.Bridge (readEmbeddedManifest, readWindowContext)
import Slidenotes.Runtime.Model
import Slidenotes.Runtime.Overlay

-- | Hydrate @#sn-manifest@, inspect URL query/hash and viewport size, and mount
-- the Miso presentation application on @#sn-app@.
startSlidenotes :: IO ()
startSlidenotes = do
  mRes <- readEmbeddedManifest
  case mRes of
    Left err -> consoleError (ms ("slidenotes-runtime: " <> err))
    Right manifest -> do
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
      startApp defaultEvents (slidenotesApp manifest mode st1)
