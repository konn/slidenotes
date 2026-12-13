{-# LANGUAGE NoOverloadedStrings #-}

module Main
  ( main
  )
where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Development.Shake
import Development.Shake.FilePath
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs, withArgs)

import Slidenotes.Compiler
  ( CompileDiagnostic (..)
  , CompileResult (..)
  , DiagSeverity (..)
  , SourceDep (..)
  , compileDeckFile
  )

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
    _ ->
      shakeArgs shakeOptions{shakeFiles = "_shake"} $ do
        phony "build-native" $
          runCmd
            "cabal"
            [ "build"
            , "-j5"
            , "slidenotes-core"
            , "slidenotes-compiler"
            , "slidenotes"
            ]

        phony "test" $ do
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-core", "--test-show-details=direct"]
          runCmd
            "cabal"
            ["test", "-j5", "slidenotes-compiler", "--test-show-details=direct"]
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
            , "while IFS= read -r f; do cabal-gild --io \"$f\"; done < <(find . -not -path './dist-newstyle/*' -not -path './local-decks/*' -name '*.cabal')"
            ]

        phony "format-check" $ do
          runCmd "tilia" ["check"]
          runCmd
            "bash"
            [ "-euo"
            , "pipefail"
            , "-c"
            , "while IFS= read -r f; do cabal-gild --mode check --input \"$f\"; done < <(find . -not -path './dist-newstyle/*' -not -path './local-decks/*' -name '*.cabal')"
            ]

        phony "check" $ do
          need ["format-check", "test"]
          runCmd "bash" ["./ci/scripts/cabal-check-packages.sh"]

runCmd :: String -> [String] -> Action ()
runCmd prog args = cmd_ prog args

reportDiag :: CompileDiagnostic -> Action ()
reportDiag d =
  let prefix = case d.severity of
        DiagWarning -> "[WARN]"
        DiagError -> "[ERROR]"
      loc = maybe "" (\n -> " (slide " <> show (n + 1) <> ")") d.slide
   in putInfo (prefix <> loc <> " " <> T.unpack d.message)
