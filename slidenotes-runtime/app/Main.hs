{-# LANGUAGE CPP #-}

module Main
  ( main
  )
where

import Slidenotes.Runtime (startSlidenotes)

#ifdef wasm32_HOST_ARCH
-- SAFETY: Exported GHC Wasm reactor entry point called once by boot.mjs after
-- WASI + ghc_wasm_jsffi initialization.
foreign export javascript "hs_start" main :: IO ()
#endif

main :: IO ()
main = startSlidenotes
