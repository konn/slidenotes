module Slidenotes.FRP.WidgetsSpec
  ( test_widgets
  )
where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Slidenotes.Core.Geometry (Point (..))
import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Scene
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Types
import Slidenotes.FRP.Widgets

test_widgets :: TestTree
test_widgets =
  testGroup
    "Slidenotes.FRP.Widgets"
    [ testCase "Scene renders both SVG and Canvas 2D operations" $ do
        let sc =
              withStroke "#2563eb" (arrow (Point 10 20) (Point 100 80))
                <> withFill "#e11d48" (circle (Point 100 80) 8)
                <> label (Point 55 40) "step"
            svg = renderSceneSvg 200 120 sc
            ops = sceneToCanvasOps sc
        assertBool "contains svg element" ("<svg " `T.isInfixOf` svg)
        assertBool "contains arrow marker" ("sn-frp-arrow" `T.isInfixOf` svg)
        assertBool "emits 3 canvas ops" (length ops == 3)
    , testCase "defaultWidgetRegistry provides all core widgets" $ do
        let required =
              [ "Box"
              , "Callout"
              , "Agenda"
              , "DerivationTree"
              , "CodeTrace"
              , "StepTable"
              , "EasingCurve"
              , "StepGraph"
              ]
        mapM_
          (\name -> assertBool ("registered: " <> T.unpack name) (Map.member name defaultWidgetRegistry))
          required
    , testCase "DerivationTree renders premises, bar, rule, and conclusion" $ do
        let wp =
              WidgetProps
                { props =
                    Map.fromList
                      [ ("premises", "a_1 \\to n_1 | a_2 \\to n_2")
                      , ("conclusion", "a_1 + a_2 \\to n_1 + n_2")
                      , ("rule", "(R-Add)")
                      ]
                , slots = Map.empty
                }
            html = renderDerivationTreeWidget wp defaultWidgetFrame
        assertBool "premises rendered" ("sn-deriv-premise" `T.isInfixOf` html)
        assertBool "rule rendered" ("(R-Add)" `T.isInfixOf` html)
    , testCase "EasingCurve MSF steps deterministically to SVG with single valid viewBox" $ do
        case lookupWidget "EasingCurve" defaultWidgetRegistry of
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
    ]
