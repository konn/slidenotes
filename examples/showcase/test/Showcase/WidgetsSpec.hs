module Showcase.WidgetsSpec
  ( test_showcase
  )
where

import qualified Data.Map.Strict  as Map
import qualified Data.Text        as T
import           Test.Tasty       (TestTree, testGroup)
import           Test.Tasty.HUnit (assertBool, testCase)

import Showcase.Widgets          (showcaseWidgets)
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
    , testCase "StepGraph MSF renders pipeline nodes across clicks" $ do
        case lookupWidget "StepGraph" showcaseWidgets of
          Nothing -> assertBool "StepGraph registered" False
          Just factory -> do
            let msf = factory emptyWidgetProps
                f0 = defaultWidgetFrame
                f1 = WidgetFrame 1 StepForward 0.55 0.55 600 240 defaultPalette Map.empty []
                f2 = WidgetFrame 2 StepForward 0.55 1.1 600 240 defaultPalette Map.empty []
                outs = runWidgetFrames msf [f0, f1, f2]
            assertBool "3 SVG outputs" (length outs == 3 && all ("<svg " `T.isInfixOf`) outs)
            assertBool
              "contains pipeline labels"
              (all (\o -> "MD" `T.isInfixOf` o && "Wasm" `T.isInfixOf` o) outs)
    ]
