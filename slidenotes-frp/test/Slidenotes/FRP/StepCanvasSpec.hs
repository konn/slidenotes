module Slidenotes.FRP.StepCanvasSpec
  ( test_step_canvas
  )
where

import Control.Monad.Trans.State.Strict (get, modify')
import Test.Falsify (assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Easing (easeLinear, easeOutCubic)
import Slidenotes.FRP.StepCanvas
  ( runWidgetFrames
  , statefulWidget
  , statefulWidget'
  , stepProgress
  , stepValue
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

test_step_canvas :: TestTree
test_step_canvas =
  testGroup
    "Slidenotes.FRP.StepCanvas"
    [ testCase "forward click eases smoothly; backward and jump snap immediately" $ do
        let msf = stepProgress 1 1.0 easeLinear
            frames =
              [ mkFrame 0 StepJump 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 1 StepForward 0.25
              , mkFrame 1 StepBackward 0.25
              , mkFrame 0 StepBackward 0.25
              , mkFrame 1 StepJump 0.25
              ]
            outs = runWidgetFrames msf frames
        outs @?= [0.0, 0.25, 0.5, 1.0, 0.0, 1.0]
    , testProperty "stepValue always snaps immediately on StepBackward or StepJump" $ do
        c1 <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        c2 <- gen (Gen.inRange (Range.inclusive (0 :: Int, 5)))
        let targetFn c = fromIntegral (c * 10)
            msf = stepValue 1.0 easeOutCubic targetFn
            frames =
              [ mkFrame c1 StepJump 0.016
              , mkFrame c2 StepBackward 0.016
              ]
        case runWidgetFrames msf frames of
          [v1, v2] -> do
            assert $ P.eq .$ ("v1", v1) .$ ("target1", targetFn c1)
            assert $ P.eq .$ ("v2", v2) .$ ("target2", targetFn c2)
          _ -> assert $ P.eq .$ ("len", 0 :: Int) .$ ("expected", 2)
    , testCase "stepValue eases monotonically forward across 10 frames" $ do
        let msf = stepValue 0.5 easeOutCubic (\c -> if c == 0 then 0 else 100)
            frames =
              mkFrame 0 StepJump 0.05
                : replicate 10 (mkFrame 1 StepForward 0.05)
            outs = runWidgetFrames msf frames
        case outs of
          (firstVal : rest) -> do
            assertBool "starts at 0" (abs firstVal < 1e-9)
            assertBool "reaches 100 after 0.5s" (abs (lastDef 0 rest - 100) < 1e-6)
            assertBool "intermediate value strictly between 0 and 100" (any (\v -> v > 1 && v < 99) rest)
          [] -> assertBool "non-empty output" False
    , testCase "statefulWidget (strict State) and statefulWidget' agree across frames" $ do
        let msfState =
              statefulWidget (0 :: Int) $ \frame -> do
                modify' (+ frame.click)
                get
            msfRaw =
              statefulWidget' (0 :: Int) $ \frame acc ->
                let acc' = acc + frame.click in (acc', acc')
            frames =
              [ mkFrame 1 StepForward 0.016
              , mkFrame 2 StepForward 0.016
              , mkFrame 3 StepForward 0.016
              ]
        runWidgetFrames msfState frames @?= [1, 3, 6]
        runWidgetFrames msfRaw frames @?= [1, 3, 6]
    ]
  where
    lastDef d [] = d
    lastDef _ [x] = x
    lastDef d (_ : xs) = lastDef d xs
