{-# LANGUAGE PatternSynonyms #-}

module CDCL.WidgetsSpec (test_cdcl) where

import           Data.Foldable      (toList)
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text          as T
import           Test.Tasty         (TestTree, testGroup)
import           Test.Tasty.HUnit   (assertBool, assertEqual, testCase, (@?=))

import CDCL.Widgets
import Slidenotes.Core.Geometry  (pattern Point)
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Types      (WidgetEvent (..), WidgetFrame (..),
                                  defaultWidgetFrame, emptyWidgetProps)

test_cdcl :: TestTree
test_cdcl =
  testGroup
    "CDCL.Widgets"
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
    , testCase "Reversing stroke direction yields identical Cut C" $ do
        assertEqual
          "orientation invariant"
          (judgeImplicationCut presetCutC)
          (judgeImplicationCut (reverse presetCutC))
    , testCase "Accepts vertical 2-UIP cut starting in clear exterior space above 7->8 (y=48)" $ do
        -- Starting at (352, 48) is strictly above all edges/vertices at x=352,
        -- even though node 1 sits at y=46 on the far left!
        let natural2UIP = [Point 352 48, Point 358 140, Point 356 296]
        case judgeImplicationCut natural2UIP of
          CutValid ca -> do
            ca.learnedClause @?= [-2, -7]
            ca.uipLiteral @?= Just 7
          other -> fail ("Expected CutValid 2-UIP, got: " <> show other)
    , testCase "Reports CutIncomplete when open stroke stops inside graph interior" $ do
        -- Diagonal partial stroke stopping above edge 2 -> -12 (must NOT extrapolate!)
        let partialDiag = [Point 460 32, Point 390 120, Point 350 198]
        judgeImplicationCut partialDiag @?= CutIncomplete
        -- C-shaped open curve stopping below node 9 (must NOT extrapolate to 10 -> -12!)
        let partialHook = [Point 470 80, Point 390 110, Point 365 180, Point 435 215]
        judgeImplicationCut partialHook @?= CutIncomplete
    , testCase "Accepts closed loop around {11, 12, -12} as valid 1-UIP Cut C" $ do
        let closedLoop =
              [ Point 515 45
              , Point 625 45
              , Point 625 265
              , Point 515 265
              , Point 515 45
              ]
        case judgeImplicationCut closedLoop of
          CutValid ca -> do
            ca.learnedClause @?= [-2, -10]
            ca.isFirstUIP @?= True
          other -> fail ("Expected CutValid 1-UIP for closed loop, got: " <> show other)
    , testCase "Rejects complete stroke splitting conflict pair 12 and -12" $ do
        -- Closed loop enclosing only vertex 12 (excluding -12)
        let splitConflict =
              [ Point 565 110
              , Point 628 110
              , Point 628 182
              , Point 565 182
              , Point 565 110
              ]
        case judgeImplicationCut splitConflict of
          CutInvalid reasons ->
            assertBool "reports CutSplitsConflict" (CutSplitsConflict `elem` toList reasons)
          other -> fail ("Expected CutInvalid containing CutSplitsConflict, got: " <> show other)
    , testCase "Rejects stroke excluding decision vertex 4 from reason side" $ do
        let excludes4 = [Point 118 14, Point 118 296]
        judgeImplicationCut excludes4 @?= CutInvalid (CutExcludesDecision [4] :| [])
    , testCase "Rejects stroke creating backward conflict->reason edge" $ do
        let backward =
              [ Point 578 14
              , Point 578 96
              , Point 450 96
              , Point 450 296
              ]
        case judgeImplicationCut backward of
          CutInvalid (CutHasBackwardEdge es :| []) ->
            assertBool "detects backward edge 10 -> 11" ((10, 11) `elem` es)
          other -> fail ("Expected CutHasBackwardEdge, got: " <> show other)
    , testCase "Accumulates multiple invalid reasons via Validation + DNonEmpty" $ do
        -- Horizontal line at y=195 separates bottom {2, -12} from top {1,3,4,5,-6,7,8,9,10,11,12}:
        -- splits conflict pair (12 vs -12), excludes decisions {1,3,4} on 12's side,
        -- AND creates backward edge (10 -> -12) from 12's side to -12's side!
        let multiViolation = [Point 10 195, Point 630 195]
        case judgeImplicationCut multiViolation of
          CutInvalid reasons -> do
            let rs = toList reasons
            assertBool ("expected >= 2 reasons, got: " <> show rs) (length rs >= 2)
            assertBool "includes CutSplitsConflict" (CutSplitsConflict `elem` rs)
            assertBool
              "includes CutExcludesDecision"
              (any (\case CutExcludesDecision _ -> True; _ -> False) rs)
            assertBool
              "includes CutHasBackwardEdge"
              (any (\case CutHasBackwardEdge _ -> True; _ -> False) rs)
          other -> fail ("Expected multiple CutInvalid reasons, got: " <> show other)
        -- Also check that CDCLCutDemo renders a bulleted error list for multiple violations
        let msf = cdclCutDemoMSF emptyWidgetProps
            outs =
              runWidgetFrames
                msf
                [ defaultWidgetFrame
                    { events =
                        [ WEPointerDown (Point 10 195)
                        , WEPointerMove (Point 630 195)
                        , WEPointerUp
                        ]
                    }
                ]
        case outs of
          [o] -> do
            assertBool "renders multi-error list" ("sn-cdcl-error-list" `T.isInfixOf` o)
            assertBool "shows violation count badge" ("件の違反" `T.isInfixOf` o)
          _ -> fail "Unexpected frame count"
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
            assertBool "renders CNF clauses as KaTeX inline math" ("sn-math sn-math-inline" `T.isInfixOf` o0)
            assertBool "renders TeX clause formula" ("(\\neg n_0 \\lor n_1 \\lor R)" `T.isInfixOf` o0)
            assertBool "hover n2 highlights n2 group" ("sn-ts-group-hi" `T.isInfixOf` o1)
            assertBool "hover n2 explains n2 equiv" ("n_2 \\leftrightarrow (P \\land Q)" `T.isInfixOf` o1)
            assertBool "pin n1 highlights n1 equiv" ("n_1 \\leftrightarrow \\neg n_2" `T.isInfixOf` o2)
          _ -> fail "Unexpected frame count"
    , testCase "CDCLCutDemo and TseitinCnfDemo render Canvas2D and hit-test Tseitin AST via QDiagram" $ do
        let cutOuts = runWidgetFrames (cdclCutDemoMSF emptyWidgetProps) [defaultWidgetFrame]
        case cutOuts of
          [c0] -> do
            assertBool "CDCLCutDemo emits data-sn-canvas-2d" ("data-sn-canvas-2d=\"1\"" `T.isInfixOf` c0)
            assertBool "CDCLCutDemo emits sn-cdcl-canvas class" ("sn-cdcl-canvas" `T.isInfixOf` c0)
          _ -> fail "Unexpected CDCLCutDemo frame count"
        let tsMsf = tseitinCnfDemoMSF emptyWidgetProps
            tsOuts =
              runWidgetFrames
                tsMsf
                [ defaultWidgetFrame
                , defaultWidgetFrame{events = [WEPointerHover (Just (Point 148 50))]}
                , defaultWidgetFrame{events = [WEPointerHover Nothing, WEPointerDown (Point 88 128)]}
                , defaultWidgetFrame{events = [WEPointerDown (Point 88 128)]}
                ]
        case tsOuts of
          [t0, t1, t2, t3] -> do
            assertBool "TseitinCnfDemo emits data-sn-canvas-2d" ("data-sn-canvas-2d=\"1\"" `T.isInfixOf` t0)
            assertBool "TseitinCnfDemo emits data-sn-canvas-hover" ("data-sn-canvas-hover=\"1\"" `T.isInfixOf` t0)
            assertBool "pointer hover (148, 50) hits n0" ("ルート真 + " `T.isInfixOf` t1 && "n_0 \\leftrightarrow (n_1 \\lor R)" `T.isInfixOf` t1)
            assertBool "pointer hover (148, 50) highlights n0 group" ("sn-ts-group-hi" `T.isInfixOf` t1)
            assertBool "pointer down (88, 128) pins n1" ("n_1 \\leftrightarrow \\neg n_2" `T.isInfixOf` t2)
            assertBool "pointer down (88, 128) shows unpin hint" ("クリックで固定解除" `T.isInfixOf` t2)
            assertBool "second pointer down (88, 128) unpins n1" (not ("sn-ts-group-hi" `T.isInfixOf` t3))
          _ -> fail "Unexpected TseitinCnfDemo frame count"
    ]
