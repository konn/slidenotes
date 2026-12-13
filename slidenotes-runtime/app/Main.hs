module Main
  ( main
  )
where

import Slidenotes.Runtime (startSlidenotes)

-- SAFETY: Exported GHC Wasm reactor entry point called once by boot.mjs after
-- WASI + ghc_wasm_jsffi initialization. Stripped on native GHC by
-- GHC.Wasm.FFI.Plugin (enabled under !arch(wasm32) in slidenotes-runtime.cabal).
foreign export javascript "hs_start" main :: IO ()

main :: IO ()
main = startSlidenotes
