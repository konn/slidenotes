module Main
  ( main
  )
where

import Showcase.Widgets   (showcaseWidgets)
import Slidenotes.Runtime (startSlidenotesWith)

-- SAFETY: Exported GHC Wasm reactor entry point called once by boot.mjs after
-- WASI + ghc_wasm_jsffi initialization. Stripped on native GHC by
-- GHC.Wasm.FFI.Plugin (enabled under !arch(wasm32) in showcase-slides.cabal).
foreign export javascript "hs_start" main :: IO ()

main :: IO ()
main = startSlidenotesWith showcaseWidgets
