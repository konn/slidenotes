module Slidenotes.Server.WatcherSpec
  ( test_watcher
  )
where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Slidenotes.Server.Ghci
  ( LiveUrlState (..)
  , parseCabalComponents
  , parseGhciMainUrl
  , stepClaimUrl
  )
import Slidenotes.Server.Watcher
  ( FileStamp (..)
  , WatchChange (..)
  , classifyChangedPath
  , classifyChangedPaths
  , diffSnapshots
  )

test_watcher :: TestTree
test_watcher =
  testGroup
    "Slidenotes.Server.Watcher & Ghci"
    [ testCase "classifyChangedPath distinguishes CSS, deck content, Haskell, Cabal, and ignored paths" $ do
        classifyChangedPath "custom.css" @?= ChangeCssOnly
        classifyChangedPath "slides.md" @?= ChangeDeckContent
        classifyChangedPath "macros.yaml" @?= ChangeDeckContent
        classifyChangedPath "src/CDCL/Widgets.hs" @?= ChangeHaskellSource
        classifyChangedPath "cdcl-slides.cabal" @?= ChangeCabalConfig
        classifyChangedPath "cabal-wasm.project" @?= ChangeCabalConfig
        classifyChangedPath "dist-wasm/build/foo.hs" @?= ChangeNone
        classifyChangedPath "_build/wasm/slidenotes-runtime.wasm" @?= ChangeNone
        classifyChangedPath ".#slides.md" @?= ChangeNone
        classifyChangedPath "slides.md~" @?= ChangeNone
    , testCase "classifyChangedPaths coalesces to highest severity" $ do
        classifyChangedPaths ["custom.css", "slides.md"] @?= ChangeDeckContent
        classifyChangedPaths ["custom.css", "src/A.hs"] @?= ChangeHaskellSource
        classifyChangedPaths ["src/A.hs", "demo.cabal"] @?= ChangeCabalConfig
    , testCase "diffSnapshots detects added, modified, and removed files" $ do
        let t0 = UTCTime (fromGregorian 2026 12 14) 0
            t1 = UTCTime (fromGregorian 2026 12 14) 5
            oldSnap =
              Map.fromList
                [ ("a.md", FileStamp t0 100)
                , ("b.css", FileStamp t0 200)
                ]
            newSnap =
              Map.fromList
                [ ("a.md", FileStamp t1 105)
                , ("c.hs", FileStamp t1 300)
                ]
        diffSnapshots oldSnap newSnap @?= ["a.md", "c.hs", "b.css"]
    , testCase "parseCabalComponents extracts library package name and first executable" $ do
        let sample =
              T.unlines
                [ "cabal-version: 3.4"
                , "name: cdcl-slides"
                , "version: 0.1.0.0"
                , ""
                , "library"
                , "  exposed-modules: CDCL.Widgets"
                , ""
                , "executable cdcl-slides-runtime"
                , "  main-is: Main.hs"
                ]
        parseCabalComponents sample @?= (Just "cdcl-slides", Just "cdcl-slides-runtime")
    , testCase "parseGhciMainUrl extracts dynamic dyld.mjs main.js URL" $ do
        parseGhciMainUrl
          "Open http://127.0.0.1:51982/main.html or import(\"http://127.0.0.1:51982/main.js\") to boot ghci"
          @?= Just "http://127.0.0.1:51982/main.js"
        parseGhciMainUrl "unrelated log line" @?= Nothing
    , testCase "stepClaimUrl hands out a fresh URL once and triggers restart on reload" $ do
        stepClaimUrl UrlPending @?= (Left False, UrlPending)
        stepClaimUrl (UrlReady "http://127.0.0.1:51982/main.js")
          @?= (Right "http://127.0.0.1:51982/main.js", UrlClaimed "http://127.0.0.1:51982/main.js")
        stepClaimUrl (UrlClaimed "http://127.0.0.1:51982/main.js")
          @?= (Left True, UrlRestarting)
        stepClaimUrl UrlRestarting @?= (Left False, UrlRestarting)
    ]
