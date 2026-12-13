module Slidenotes.FRP.CDCLSpec (test_cdcl) where

import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))

import Slidenotes.Core.Geometry (Point (..))
import Slidenotes.FRP.CDCL
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Types
  ( WidgetEvent (..)
  , WidgetFrame (..)
  , defaultWidgetFrame
  , emptyWidgetProps
  )

test_cdcl :: TestTree
test_cdcl =
  testGroup
    "Slidenotes.FRP.CDCL"
    [ testCase "Cut A yields (-1, -2, -3, -4), UIP=4, backjump level 3" $ do
        case judgeImplicationCut presetCutA of
          CutValid ca -> do
            ca.learnedClause @?= [-1, -2, -3, -4]
            ca.isAsserting @?= True
            ca.isFirstUIP @?= False
            ca.uipLiteral @?= Just 4
            ca.backjumpLevel @?= Just 3
          other -> fail ("Expected CutValid for Cut A, got: " <> show other)
    , testCase "Cut B yields (-2, -7, -8), non-asserting / non-UIP" $ do
        case judgeImplicationCut presetCutB of
          CutValid ca -> do
            ca.learnedClause @?= [-2, -7, -8]
            ca.isAsserting @?= False
            ca.isFirstUIP @?= False
            ca.uipLiteral @?= Nothing
          other -> fail ("Expected CutValid for Cut B, got: " <> show other)
    , testCase "Cut C yields (-2, -10), 1-UIP=10, backjump level 2" $ do
        case judgeImplicationCut presetCutC of
          CutValid ca -> do
            ca.learnedClause @?= [-2, -10]
            ca.isAsserting @?= True
            ca.isFirstUIP @?= True
            ca.uipLiteral @?= Just 10
            ca.backjumpLevel @?= Just 2
          other -> fail ("Expected CutValid for Cut C, got: " <> show other)
    , testCase "2-UIP cut yields (-2, -7), UIP=7, backjump level 2" $ do
        case judgeImplicationCut presetCut2UIP of
          CutValid ca -> do
            ca.learnedClause @?= [-2, -7]
            ca.isAsserting @?= True
            ca.isFirstUIP @?= False
            ca.uipLiteral @?= Just 7
            ca.backjumpLevel @?= Just 2
          other -> fail ("Expected CutValid for 2-UIP, got: " <> show other)
    , testCase "Reversing stroke direction (bottom-to-top) yields the identical Cut C" $ do
        assertEqual
          "orientation invariant"
          (judgeImplicationCut presetCutC)
          (judgeImplicationCut (reverse presetCutC))
    , testCase "Rejects stroke that splits conflict pair 12 and -12" $ do
        let splitConflict = [Point 510 190, Point 630 190]
        judgeImplicationCut splitConflict @?= CutInvalid CutSplitsConflict
    , testCase "Rejects stroke that leaves decision vertex 4 on conflict side" $ do
        let excludes4 = [Point 118 14, Point 118 296]
        judgeImplicationCut excludes4 @?= CutInvalid (CutExcludesDecision [4])
    , testCase "Rejects stroke creating backward conflict->reason edge" $ do
        -- Curve keeps 11 (554, 72) on reason side while putting 10 (484, 122) on conflict side -> backward edge 10 -> 11
        let backward =
              [ Point 578 14
              , Point 578 96
              , Point 450 96
              , Point 450 296
              ]
        case judgeImplicationCut backward of
          CutInvalid (CutHasBackwardEdge es) ->
            assertBool "detects backward edge 10 -> 11" ((10, 11) `elem` es)
          other -> fail ("Expected CutHasBackwardEdge, got: " <> show other)
    , testCase "CDCLCutDemo responds to pointer drag and preset actions" $ do
        let msf = cdclCutDemoMSF emptyWidgetProps
            outs =
              runWidgetFrames
                msf
                [ defaultWidgetFrame
                , defaultWidgetFrame{events = [WEAction "preset-B"]}
                , defaultWidgetFrame{events = [WEAction "clear"]}
                , defaultWidgetFrame
                    { events =
                        [ WEPointerDown (Point 520 14)
                        , WEPointerMove (Point 520 150)
                        , WEPointerMove (Point 518 296)
                        , WEPointerUp
                        ]
                    }
                ]
        case outs of
          [o0, o1, o2, o3] -> do
            assertBool "initial shows 1-UIP" ("1-UIP" `T.isInfixOf` o0)
            assertBool "preset-B shows non-UIP" ("非 UIP" `T.isInfixOf` o1)
            assertBool "clear shows idle prompt" ("ドラッグして" `T.isInfixOf` o2)
            assertBool "freehand draw recovers 1-UIP" ("1-UIP" `T.isInfixOf` o3)
          _ -> fail "Unexpected frame count"
    , testCase "CDCLResolutionDemo steps through 0..4 via clicks and buttons" $ do
        let msf = cdclResolutionDemoMSF emptyWidgetProps
            outs =
              runWidgetFrames
                msf
                [ defaultWidgetFrame{click = 0}
                , defaultWidgetFrame{click = 1}
                , defaultWidgetFrame{click = 2}
                , defaultWidgetFrame{click = 4}
                , defaultWidgetFrame{click = 4, events = [WEAction "prev"]}
                ]
        case outs of
          [o0, o1, o2, o4, o3] -> do
            assertBool "step 0 mentions conflict" ("矛盾節" `T.isInfixOf` o0)
            assertBool "step 1 shows resolution 1" ("導出①" `T.isInfixOf` o1)
            assertBool "step 2 explains 2 level-4 lits" ("2 個" `T.isInfixOf` o2)
            assertBool "step 4 completes 1-UIP" ("1-UIP 学習節完成" `T.isInfixOf` o4)
            assertBool "prev steps back to 3" ("導出②" `T.isInfixOf` o3)
          _ -> fail "Unexpected frame count"
    , testCase "TseitinCnfDemo highlights clauses on AST node hover and pin" $ do
        let msf = tseitinCnfDemoMSF emptyWidgetProps
            outs =
              runWidgetFrames
                msf
                [ defaultWidgetFrame
                , defaultWidgetFrame{events = [WEHover (Just "n2")]}
                , defaultWidgetFrame{events = [WEHover Nothing, WEAction "pin:n1"]}
                ]
        case outs of
          [o0, o1, o2] -> do
            assertBool "initial has no highlight group" (not ("sn-ts-group-hi" `T.isInfixOf` o0))
            assertBool "hover n2 highlights n2 group" ("sn-ts-group-hi" `T.isInfixOf` o1)
            assertBool "hover n2 explains n2 equiv" ("n₂ ↔ (P ∧ Q)" `T.isInfixOf` o1)
            assertBool "pin n1 highlights n1 equiv" ("n₁ ↔ ¬n₂" `T.isInfixOf` o2)
          _ -> fail "Unexpected frame count"
    ]
