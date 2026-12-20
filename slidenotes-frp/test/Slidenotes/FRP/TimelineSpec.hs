module Slidenotes.FRP.TimelineSpec
  ( test_timeline
  )
where

import Test.Falsify (assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (Assertion, assertBool, testCase)

import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Easing (easeLinear, easeOutCubic)
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Timeline
  ( Active
  , activeEnd
  , activeStart
  , clickTimeline
  , delay
  , forSecs
  , stagger
  , stepActive
  , tween
  , (|>>)
  )
import Slidenotes.FRP.Types (WidgetFrame (..), defaultWidgetFrame)

mkFrame :: Int -> StepDirection -> Double -> WidgetFrame
mkFrame c dir dtSec =
  WidgetFrame
    { click = c
    , direction = dir
    , dt = dtSec
    , elapsed = 0
    , width = defaultWidgetFrame.width
    , height = defaultWidgetFrame.height
    , palette = defaultWidgetFrame.palette
    , anchors = defaultWidgetFrame.anchors
    , events = []
    }

assertNear :: String -> Double -> Double -> Assertion
assertNear label expected actual =
  assertBool
    (label <> ": expected " <> show expected <> ", got " <> show actual)
    (abs (actual - expected) < 1e-9)

test_timeline :: TestTree
test_timeline =
  testGroup
    "Slidenotes.FRP.Timeline"
    [ testCase "stepActive holds activeStart before targetClick, eases forward, and snaps on backward/jump" $ do
        let act = tween 1.0 easeLinear 10 110
            msf = stepActive 2 act
            frames =
              [ mkFrame 0 StepJump 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 2 StepForward 0.25
              , mkFrame 2 StepForward 0.25
              , mkFrame 2 StepForward 0.50
              , mkFrame 1 StepBackward 0.25
              , mkFrame 2 StepBackward 0.25
              , mkFrame 0 StepJump 0.25
              , mkFrame 2 StepJump 0.016
              ]
            outs = runWidgetFrames msf frames
            expected =
              [ activeStart act
              , activeStart act
              , 35.0
              , 60.0
              , activeEnd act
              , activeStart act
              , activeEnd act
              , activeStart act
              , activeEnd act
              ]
        assertBool "output length matches frame count" (length outs == length expected)
        sequence_
          [ assertNear ("frame " <> show idx) expVal actVal
          | (idx, (expVal, actVal)) <- zip [0 :: Int ..] (zip expected outs)
          ]
    , testCase "clickTimeline plays choreographed multi-phase Active forward and snaps on backward/jump" $ do
        let phase1 = tween 0.5 easeLinear 0 50
            phase2 = forSecs 0.5 (tween 1.0 easeLinear 50 100)
            seqTrack = phase1 |>> phase2
            cascade =
              sequenceA
                ( stagger
                    0.25
                    [ tween 0.5 easeLinear 0 10
                    , tween 0.5 easeLinear 0 20
                    ]
                )
            delayedBoost = delay 0.5 (tween 0.5 easeLinear 0 10)
            click1Act :: Active (Double, [Double], Double)
            click1Act = (,,) <$> seqTrack <*> cascade <*> delayedBoost
            click2Act :: Active (Double, [Double], Double)
            click2Act =
              (,,)
                <$> tween 1.0 easeLinear 100 200
                <*> pure [10.0, 20.0]
                <*> pure 10.0
            mkAct :: Int -> Active (Double, [Double], Double)
            mkAct 0 = pure (0.0, [0.0, 0.0], 0.0)
            mkAct 1 = click1Act
            mkAct _ = click2Act
            msf = clickTimeline mkAct
            frames =
              [ mkFrame 0 StepJump 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 2 StepForward 0.25
              , mkFrame 1 StepBackward 0.25
              , mkFrame 2 StepJump 0.016
              ]
            outs = runWidgetFrames msf frames
            expected =
              [ (0.0, [0.0, 0.0], 0.0)
              , (25.0, [5.0, 0.0], 0.0)
              , (50.0, [10.0, 10.0], 0.0)
              , (75.0, [10.0, 20.0], 5.0)
              , activeEnd click1Act
              , (125.0, [10.0, 20.0], 10.0)
              , activeEnd click1Act
              , activeEnd click2Act
              ]
        assertBool "output length matches frame count" (length outs == length expected)
        sequence_
          [ do
              assertNear ("frame " <> show idx <> " seq") expSeq actSeq
              assertBool
                ("frame " <> show idx <> " cascade length")
                (length expCasc == length actCasc)
              sequence_
                [ assertNear ("frame " <> show idx <> " cascade[" <> show j <> "]") ec ac
                | (j, (ec, ac)) <- zip [0 :: Int ..] (zip expCasc actCasc)
                ]
              assertNear ("frame " <> show idx <> " boost") expBoost actBoost
          | (idx, ((expSeq, expCasc, expBoost), (actSeq, actCasc, actBoost))) <-
              zip [0 :: Int ..] (zip expected outs)
          ]
    , testProperty "stepActive always snaps immediately on StepBackward and StepJump" $ do
        targetClick <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        c0 <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        c1 <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        c2 <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        startInt <- gen (Gen.inRange (Range.inclusive (-100 :: Int, 100)))
        endInt <- gen (Gen.inRange (Range.inclusive (-100 :: Int, 100)))
        let act = tween 1.0 easeOutCubic (fromIntegral startInt) (fromIntegral endInt)
            expectedAt c = if c >= targetClick then activeEnd act else activeStart act
            msf = stepActive targetClick act
            frames =
              [ mkFrame c0 StepJump 0.016
              , mkFrame targetClick StepForward 0.016
              , mkFrame c1 StepBackward 0.016
              , mkFrame c2 StepJump 0.016
              ]
        case runWidgetFrames msf frames of
          [v0, _vMid, vBack, vJump] -> do
            assert $ P.eq .$ ("initialSnap", v0) .$ ("expected0", expectedAt c0)
            assert $ P.eq .$ ("backwardSnap", vBack) .$ ("expectedBack", expectedAt c1)
            assert $ P.eq .$ ("jumpSnap", vJump) .$ ("expectedJump", expectedAt c2)
          xs -> assert $ P.eq .$ ("len", length xs) .$ ("expectedLen", 4)
    ]
