module Showcase.WidgetsSpec
  ( test_showcase
  )
where

import qualified Data.Map.Strict  as Map
import qualified Data.Text        as T
import           Test.Tasty       (TestTree, testGroup)
import           Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Showcase.Widgets          (StepGraphState (..), showcaseWidgets,
                                  stepGraphTimeline)
import Slidenotes.Core.Types     (StepDirection (..))
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Types      (WidgetFrame (..), defaultPalette,
                                  defaultWidgetFrame, emptyWidgetProps)
import Slidenotes.FRP.Widgets    (lookupWidget)

test_showcase :: TestTree
test_showcase =
  testGroup
    "Showcase.Widgets"
    [ testCase "showcaseWidgets registers EasingCurve, StepGraph, and core built-ins" $ do
        mapM_
          (\name -> assertBool ("registered: " <> T.unpack name) (Map.member name showcaseWidgets))
          ["EasingCurve", "StepGraph", "Box", "Callout", "DerivationTree"]
    , testCase "EasingCurve MSF steps deterministically to SVG with single valid viewBox" $ do
        case lookupWidget "EasingCurve" showcaseWidgets of
          Nothing -> assertBool "EasingCurve registered" False
          Just factory -> do
            let msf = factory emptyWidgetProps
                f0 = defaultWidgetFrame
                f1 = WidgetFrame 1 StepForward 0.25 0.25 400 200 defaultPalette Map.empty []
                outs = runWidgetFrames msf [f0, f1]
            assertBool "2 SVG outputs" (length outs == 2 && all ("<svg " `T.isInfixOf`) outs)
            assertBool
              "viewBox is not duplicated"
              (all (\o -> "viewBox=\"0.0 0.0 " `T.isInfixOf` o && not ("0.000.0" `T.isInfixOf` o)) outs)
    , testCase "StepGraph MSF renders Canvas2D (<canvas data-sn-canvas-2d>) with smooth forward and instant backward snap" $ do
        case lookupWidget "StepGraph" showcaseWidgets of
          Nothing -> assertBool "StepGraph registered" False
          Just factory -> do
            let msf = factory emptyWidgetProps
                mkF c dir dt el = WidgetFrame c dir dt el 600 240 defaultPalette Map.empty []
                f0 = mkF 0 StepJump (1 / 60) 0
                f1Mid = mkF 1 StepForward 0.12 0.12
                f1Done = mkF 1 StepForward 0.45 0.57
                f2Done = mkF 2 StepForward 0.55 1.12
                f1Back = mkF 1 StepBackward (1 / 60) 1.14
                outs = runWidgetFrames msf [f0, f1Mid, f1Done, f2Done, f1Back]
            assertBool
              "all outputs render Canvas2D <canvas> elements"
              ( length outs == 5
                  && all
                    (\o -> "<canvas" `T.isInfixOf` o && "data-sn-canvas-2d=\"1\"" `T.isInfixOf` o)
                    outs
              )
            assertBool
              "all outputs encode pipeline labels MD, IR, and Wasm"
              ( all
                  (\o -> "MD" `T.isInfixOf` o && "IR" `T.isInfixOf` o && "Wasm" `T.isInfixOf` o)
                  outs
              )
            case outs of
              [o0, o1Mid, o1Done, o2Done, o1Back] -> do
                assertBool "click 1 mid-frame differs from initial click 0" (o1Mid /= o0)
                assertBool "click 1 mid-frame differs from settled click 1" (o1Mid /= o1Done)
                assertBool "click 2 settled differs from click 1 settled" (o2Done /= o1Done)
                assertEqual
                  "backward click 2 -> 1 snaps immediately to settled click 1 output"
                  o1Done
                  o1Back
              _ -> assertBool "expected 5 frames" False
    , testCase "stepGraphTimeline choreographs staggered edge-then-node animation and snaps on backward" $ do
        let mkF c dir dt el = WidgetFrame c dir dt el 600 240 defaultPalette Map.empty []
            frames =
              [ mkF 0 StepJump (1 / 60) 0
              , mkF 1 StepForward 0.12 0.12
              , mkF 1 StepForward 0.25 0.37
              , mkF 1 StepForward 0.20 0.57
              , mkF 2 StepForward 0.12 0.69
              , mkF 2 StepForward 0.45 1.14
              , mkF 1 StepBackward (1 / 60) 1.16
              , mkF 0 StepBackward (1 / 60) 1.18
              ]
        case runWidgetFrames stepGraphTimeline frames of
          [s0, s1Early, s1Mid, s1Done, s2Early, s2Done, s1Back, s0Back] -> do
            assertEqual "click 0 starts resting" (StepGraphState 0 0 0 0) s0
            assertBool
              "click 1 early frame draws edge 1 before node IR starts popping"
              (s1Early.edge1 > 0 && s1Early.edge1 < 1 && s1Early.node1 == 0 && s1Early.edge2 == 0 && s1Early.node2 == 0)
            assertBool
              "click 1 mid frame finishes edge 1 while node IR is popping in"
              (s1Mid.edge1 == 1 && s1Mid.node1 > 0 && s1Mid.edge2 == 0 && s1Mid.node2 == 0)
            assertEqual "click 1 settles at (1, 1, 0, 0)" (StepGraphState 1 1 0 0) s1Done
            assertBool
              "click 2 early frame holds stage 1 and draws edge 2 before node Wasm pops"
              (s2Early.edge1 == 1 && s2Early.node1 == 1 && s2Early.edge2 > 0 && s2Early.edge2 < 1 && s2Early.node2 == 0)
            assertEqual "click 2 settles at (1, 1, 1, 1)" (StepGraphState 1 1 1 1) s2Done
            assertEqual "backward 2 -> 1 snaps immediately to (1, 1, 0, 0)" (StepGraphState 1 1 0 0) s1Back
            assertEqual "backward 1 -> 0 snaps immediately to (0, 0, 0, 0)" (StepGraphState 0 0 0 0) s0Back
          _ -> assertBool "expected 8 timeline states" False
    ]
