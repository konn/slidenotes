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
            assertBool "ring visible and animates at click 1" ("sn-overlay-ring sn-visible sn-anim-draw" `T.isInfixOf` svgClick1)
            assertBool "connector hidden at click 1" ("sn-overlay-connector sn-hidden sn-anim-draw" `T.isInfixOf` svgClick1)
            assertBool "already-visible ring snaps at click 2 without replaying draw" ("sn-overlay-ring sn-visible sn-snap sn-anim-draw" `T.isInfixOf` svgClick2)
            assertBool "connector newly visible and animates at click 2" ("sn-overlay-connector sn-visible sn-anim-draw" `T.isInfixOf` svgClick2)
            assertBool "arrow marker attached" ("marker-end=\"url(#sn-arrow-end)\"" `T.isInfixOf` svgClick2)
            assertBool "backward navigation snaps without animation" ("sn-overlay-connector sn-visible sn-snap" `T.isInfixOf` svgBack)
    , testCase "always-visible overlay animates on slide entry and snaps on later clicks" $ do
        let rawJson =
              BSL8.unlines
                [ "{"
                , "  \"anchors\": {"
                , "    \"a\": {\"x\": 40, \"y\": 40, \"w\": 60, \"h\": 20},"
                , "    \"b\": {\"x\": 240, \"y\": 40, \"w\": 60, \"h\": 20}"
                , "  },"
                , "  \"connectors\": ["
                , "    {\"from\": \"#a.east\", \"to\": \"#b.west\", \"anim\": \"draw\"}"
                , "  ]"
                , "}"
                ]
        case Aeson.eitherDecode rawJson of
          Left err -> assertFailure ("Decode failed: " <> err)
          Right measured -> do
            let svgClick0 = buildOverlaySvg 1024 576 0 StepForward measured
                svgClick1 = buildOverlaySvg 1024 576 1 StepForward measured
            assertBool "animates on slide entry (click 0)" ("sn-overlay-connector sn-visible sn-anim-draw" `T.isInfixOf` svgClick0)
            assertBool "snaps on subsequent click 1 without replaying" ("sn-overlay-connector sn-visible sn-snap sn-anim-draw" `T.isInfixOf` svgClick1)
    ]
