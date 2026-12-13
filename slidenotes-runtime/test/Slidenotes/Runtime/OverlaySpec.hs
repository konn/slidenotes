module Slidenotes.Runtime.OverlaySpec
  ( test_overlay
  )
where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as BSL8
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
  ( assertBool
  , assertFailure
  , testCase
  , (@?=)
  )

import Slidenotes.Core.Geometry (Rect (..))
import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.Runtime.Overlay

test_overlay :: TestTree
test_overlay =
  testGroup
    "Slidenotes.Runtime.Overlay"
    [ testCase "decodes MeasuredOverlay JSON and builds SVG arrows + rings" $ do
        let rawJson =
              BSL8.unlines
                [ "{"
                , "  \"anchors\": {"
                , "    \"lhs\": {\"x\": 100, \"y\": 120, \"w\": 80, \"h\": 32},"
                , "    \"note\": {\"x\": 420, \"y\": 260, \"w\": 180, \"h\": 48}"
                , "  },"
                , "  \"connectors\": ["
                , "    {\"from\": \"#lhs.south\", \"to\": \"#note.west\", \"bend\": 25, \"arrow\": \"end\", \"color\": \"red\", \"click\": \"2\", \"anim\": \"draw\", \"labelHtml\": \"eval\"}"
                , "  ],"
                , "  \"rings\": ["
                , "    {\"target\": \"#lhs\", \"shape\": \"ellipse\", \"pad\": 6, \"click\": \"1\", \"anim\": \"draw\"}"
                , "  ]"
                , "}"
                ]
        case Aeson.eitherDecode rawJson of
          Left err -> assertFailure ("Decode failed: " <> err)
          Right measured -> do
            Map.lookup "lhs" measured.anchors @?= Just Rect{x = 100, y = 120, w = 80, h = 32}
            let svgClick1 = buildOverlaySvg 1024 576 1 StepForward measured
                svgClick2 = buildOverlaySvg 1024 576 2 StepForward measured
                svgBack = buildOverlaySvg 1024 576 2 StepBackward measured
            assertBool "emits svg viewBox" ("viewBox=\"0 0 1024.00 576.00\"" `T.isInfixOf` svgClick1)
            assertBool "ring visible at click 1" ("sn-overlay-ring sn-visible sn-anim-draw" `T.isInfixOf` svgClick1)
            assertBool "connector hidden at click 1" ("sn-overlay-connector sn-hidden sn-anim-draw" `T.isInfixOf` svgClick1)
            assertBool "connector visible at click 2" ("sn-overlay-connector sn-visible sn-anim-draw" `T.isInfixOf` svgClick2)
            assertBool "arrow marker attached" ("marker-end=\"url(#sn-arrow-end)\"" `T.isInfixOf` svgClick2)
            assertBool "backward navigation snaps without animation" ("sn-overlay-connector sn-visible sn-snap" `T.isInfixOf` svgBack)
    ]
