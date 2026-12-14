{-# LANGUAGE NoOverloadedStrings #-}

module Main
  ( main
  )
where

import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Development.Shake hiding (doesFileExist)
import Development.Shake.FilePath
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getHomeDirectory
  )
import System.Environment (getArgs, withArgs)

import Slidenotes.Compiler
  ( CompileDiagnostic (..)
  , CompileResult (..)
  , DiagSeverity (..)
  , SourceDep (..)
  , compileDeckFile
  )
import Slidenotes.Core.Manifest (DeckManifest (..))
import Slidenotes.Core.Types (DeckConfig (..))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("build-deck" : mdPath : outDir : rest) ->
      withArgs rest $
        shakeArgs shakeOptions{shakeFiles = outDir </> ".shake"} $ do
          want [outDir </> "index.html"]
          (outDir </> "index.html") %> \out -> do
            need [mdPath]
            res <- liftIO (compileDeckFile mdPath [])
            case res of
              Left err -> fail (T.unpack err)
              Right cr -> do
                need (map (.path) cr.sourceDeps)
                mapM_ reportDiag cr.diagnostics
                if any (\d -> d.severity == DiagError) cr.diagnostics
                  then fail "Slide deck compilation failed with errors"
                  else liftIO $ do
                    createDirectoryIfMissing True (takeDirectory out)
                    TIO.writeFile out cr.html
                    bundleAssets cr.manifest.config.theme outDir
    _ ->
      shakeArgs shakeOptions{shakeFiles = "_shake"} $ do
        phony "build-native" $
          runCmd
            "cabal"
            [ "build"
            , "-j5"
            , "slidenotes-core"
            , "slidenotes-compiler"
            , "slidenotes-runtime"
            , "slidenotes"
            ]

        phony "build-wasm" $ do
          runCmd
            "cabal"
            [ "--project-file=cabal-wasm.project"
            , "--builddir=dist-wasm"
            , "build"
            , "-j5"
            , "exe:slidenotes-runtime"
            ]
          Stdout rawPath <-
            cmd
              "cabal"
              [ "--project-file=cabal-wasm.project"
              , "--builddir=dist-wasm"
              , "list-bin"
              , "-v0"
              , "exe:slidenotes-runtime"
              ]
          let wasmSrc = lastNonEmptyLine rawPath
              wasmOutDir = "_build" </> "wasm"
              wasmDst = wasmOutDir </> "slidenotes-runtime.wasm"
              jsffiDst = wasmOutDir </> "ghc_wasm_jsffi.js"
          liftIO (createDirectoryIfMissing True wasmOutDir)
          Stdout rawLibDir <- cmd "wasm32-wasi-ghc-9.12" ["--print-libdir"]
          let postLink = trim rawLibDir </> "post-link.mjs"
          mNode <- liftIO findNodeBin
          case mNode of
            Nothing -> fail "node executable not found for post-link.mjs"
            Just nodeBin ->
              runCmd nodeBin [postLink, "-i", wasmSrc, "-o", jsffiDst]
          mWasmOpt <- liftIO findWasmOptBin
          case mWasmOpt of
            Just wasmOptBin ->
              runCmd
                wasmOptBin
                [ "-Oz"
                , "--enable-bulk-memory"
                , "--enable-nontrapping-float-to-int"
                , "--enable-sign-ext"
                , "--enable-reference-types"
                , "--enable-simd"
                , wasmSrc
                , "-o"
                , wasmDst
                ]
            Nothing ->
              liftIO (copyFile wasmSrc wasmDst)
          putInfo ("Built Wasm runtime -> " <> wasmDst)

        phony "test" $ do
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-core", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-frp", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-compiler", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-runtime", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-server", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes", "--test-show-details=direct"]

        phony "format" $ do
          runCmd "tilia" ["inplace"]
          runCmd
            "bash"
            [ "-euo"
            , "pipefail"
            , "-c"
            , "while IFS= read -r f; do cabal-gild --io \"$f\"; done < <(find . -not -path './dist-newstyle/*' -not -path './dist-wasm/*' -not -path './local-decks/*' -name '*.cabal')"
            ]

        phony "format-check" $ do
          runCmd "tilia" ["check"]
          runCmd
            "bash"
            [ "-euo"
            , "pipefail"
            , "-c"
            , "while IFS= read -r f; do cabal-gild --mode check --input \"$f\"; done < <(find . -not -path './dist-newstyle/*' -not -path './dist-wasm/*' -not -path './local-decks/*' -name '*.cabal')"
            ]

        phony "check" $ do
          need ["format-check", "test"]
          runCmd "bash" ["./ci/scripts/cabal-check-packages.sh"]

bundleAssets :: T.Text -> FilePath -> IO ()
bundleAssets themeName outDir = do
  copyIfPresent ("themes" </> "base.css") (outDir </> "base.css")
  let chosen = "themes" </> (T.unpack themeName <> ".css")
  hasChosen <- doesFileExist chosen
  if hasChosen
    then copyFile chosen (outDir </> "theme.css")
    else copyIfPresent ("themes" </> "default.css") (outDir </> "theme.css")
  let rtDir = outDir </> "runtime"
  createDirectoryIfMissing True rtDir
  copyIfPresent ("assets" </> "runtime" </> "boot.mjs") (rtDir </> "boot.mjs")
  copyIfPresent
    ("assets" </> "runtime" </> "dom-bridge.mjs")
    (rtDir </> "dom-bridge.mjs")
  copyIfPresent
    ("_build" </> "wasm" </> "slidenotes-runtime.wasm")
    (rtDir </> "slidenotes-runtime.wasm")
  copyIfPresent
    ("_build" </> "wasm" </> "ghc_wasm_jsffi.js")
    (rtDir </> "ghc_wasm_jsffi.js")

copyIfPresent :: FilePath -> FilePath -> IO ()
copyIfPresent src dst = do
  exists <- doesFileExist src
  when exists (copyFile src dst)

findNodeBin :: IO (Maybe FilePath)
findNodeBin = do
  m <- findExecutable "node"
  case m of
    Just p -> pure (Just p)
    Nothing -> do
      home <- getHomeDirectory
      let fallback = home </> ".ghc-wasm" </> "nodejs" </> "bin" </> "node"
      ok <- doesFileExist fallback
      pure (if ok then Just fallback else Nothing)

findWasmOptBin :: IO (Maybe FilePath)
findWasmOptBin = do
  m <- findExecutable "wasm-opt"
  case m of
    Just p -> pure (Just p)
    Nothing -> do
      home <- getHomeDirectory
      let fallback =
            home </> ".ghc-wasm" </> "binaryen" </> "bin" </> "wasm-opt"
      ok <- doesFileExist fallback
      pure (if ok then Just fallback else Nothing)

trim :: String -> String
trim = T.unpack . T.strip . T.pack

lastNonEmptyLine :: String -> String
lastNonEmptyLine raw =
  case reverse (filter (not . T.null) (map T.strip (T.lines (T.pack raw)))) of
    (l : _) -> T.unpack l
    [] -> ""

runCmd :: String -> [String] -> Action ()
runCmd prog args = cmd_ prog args

reportDiag :: CompileDiagnostic -> Action ()
reportDiag d =
  let prefix = case d.severity of
        DiagWarning -> "[WARN]"
        DiagError -> "[ERROR]"
      loc = maybe "" (\n -> " (slide " <> show (n + 1) <> ")") d.slide
   in putInfo (prefix <> loc <> " " <> T.unpack d.message)
