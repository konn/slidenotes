{-# LANGUAGE CPP #-}

module Main
  ( main
  )
where

import CDCL.Widgets       (cdclWidgets)
import Slidenotes.Runtime (startSlidenotesWith)

#ifdef wasm32_HOST_ARCH
-- SAFETY: Exported GHC Wasm reactor entry point called once by boot.mjs after
-- WASI + ghc_wasm_jsffi initialization.
foreign export javascript "hs_start" main :: IO ()
#endif

main :: IO ()
main = startSlidenotesWith cdclWidgets
