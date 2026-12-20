-- | Declarative time-bounded animation timelines built on Brent Yorgey's
-- @active@ package and driven by Dunai 'WidgetMSF' while preserving the
-- @StepCanvas@ presentation invariant (forward clicks play the timeline
-- smoothly over @frame.dt@; backward and jump navigation snap immediately).
module Slidenotes.FRP.Timeline
  ( -- * Ergonomic Second-Based @Active@ Combinators
    secs
  , atSec
  , delay
  , forSecs
  , easeActive
  , tween
  , stagger

    -- * Dunai @StepCanvas@ Drivers for @Active@
  , stepActive
  , clickTimeline

    -- * Re-Exported @Data.Active@ Primitives
  , Active
  , Era
  , Time
  , Duration
  , ui
  , mkActive
  , movie
  , shift
  , stretch
  , stretchTo
  , backwards
  , clamp
  , clampBefore
  , clampAfter
  , trim
  , trimBefore
  , trimAfter
  , during
  , after
  , atTime
  , (->>)
  , (|>>)
  , toTime
  , fromTime
  , toDuration
  , fromDuration
  , activeStart
  , activeEnd
  , activeEra
  , runActive
  )
where

import Data.Active
  ( Active
  , Duration
  , Era
  , Time
  , activeEnd
  , activeEra
  , activeStart
  , after
  , atTime
  , backwards
  , clamp
  , clampAfter
  , clampBefore
  , during
  , end
  , fromDuration
  , fromTime
  , mkActive
  , movie
  , runActive
  , shift
  , start
  , stretch
  , stretchTo
  , toDuration
  , toTime
  , trim
  , trimAfter
  , trimBefore
  , ui
  , (->>)
  , (|>>)
  )
import Data.MonadicStreamFunction (arr, feedback)

import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Easing (Easing, lerp)
import Slidenotes.FRP.Types (WidgetFrame (..), WidgetMSF)

--------------------------------------------------------------------------------
-- Ergonomic Second-Based Active Combinators
--------------------------------------------------------------------------------

-- | Convert a duration in seconds ('Double') to an @active@ 'Duration'.
secs :: Double -> Duration Rational
secs = toDuration . toRational . max 1e-4

-- | Convert a timestamp in seconds ('Double') to an @active@ 'Time'.
atSec :: Double -> Time Rational
atSec = toTime . toRational

-- | Delay an 'Active' animation by @d@ seconds (using 'shift').
delay :: Double -> Active a -> Active a
delay d = shift (toDuration (toRational d))

-- | Rescale an 'Active' animation to last exactly @d@ seconds.
forSecs :: Double -> Active a -> Active a
forSecs d = stretchTo (secs d)

-- | Unit-duration @[0, 1]@ clamped 'Active' ramp shaped by an 'Easing' curve.
easeActive :: Easing -> Active Double
easeActive ease = clamp (fmap ease ui)

-- | Clamped scalar tween from @fromVal@ to @toVal@ over @durSec@ seconds using
-- @ease@. Holds @fromVal@ before its era and @toVal@ after its era.
tween :: Double -> Easing -> Double -> Double -> Active Double
tween durSec ease fromVal toVal =
  clamp (forSecs durSec (fmap (lerp fromVal toVal . ease) ui))

-- | Stagger a list of 'Active' animations by @stepSec@ seconds each. Combine
-- with 'mconcat' to build choreographed parallel cascades.
stagger :: Double -> [Active a] -> [Active a]
stagger stepSec xs =
  [delay (fromIntegral i * stepSec) a | (i, a) <- zip [0 :: Int ..] xs]

--------------------------------------------------------------------------------
-- Dunai StepCanvas Drivers
--------------------------------------------------------------------------------

data ActiveStepState = ActiveStepState
  { initialized :: !Bool
  , localTime :: !Double
  , lastClick :: !Int
  }

eraBounds :: Active a -> (Double, Double)
eraBounds act = case activeEra act of
  Nothing -> (0, 0)
  Just e -> (realToFrac (fromTime (start e)), realToFrac (fromTime (end e)))

evalAtClamped :: Active a -> Double -> a
evalAtClamped act t =
  let (t0, t1) = eraBounds act
      tc = max t0 (min t1 t)
   in runActive act (atSec tc)

-- | Drive a single 'Active' animation when @frame.click >= targetClick@,
-- preserving the @StepCanvas@ presentation invariant:
--
-- * While @click < targetClick@, holds 'activeStart'.
-- * On 'StepForward' crossing into @click >= targetClick@, plays smoothly from
--   era start to era end over @frame.dt@.
-- * On 'StepBackward', 'StepJump', or initial mount at @click >= targetClick@,
--   snaps immediately to 'activeEnd'.
stepActive :: Int -> Active a -> WidgetMSF a
stepActive targetClick act =
  let (t0, t1) = eraBounds act
      initSt =
        ActiveStepState{initialized = False, localTime = t0, lastClick = 0}
      stepFn (frame, st) =
        let active = frame.click >= targetClick
            targetT = if active then t1 else t0
            nextT =
              if not st.initialized
                then targetT
                else case frame.direction of
                  StepBackward -> targetT
                  StepJump -> targetT
                  StepForward ->
                    if not active
                      then t0
                      else
                        let baseT =
                              if st.lastClick < targetClick
                                then t0
                                else st.localTime
                         in min t1 (baseT + max 0 frame.dt)
            out =
              if not active
                then activeStart act
                else
                  if nextT >= t1
                    then activeEnd act
                    else evalAtClamped act nextT
            st' =
              ActiveStepState
                { initialized = True
                , localTime = nextT
                , lastClick = frame.click
                }
         in (out, st')
   in feedback initSt (arr stepFn)

-- | Drive a click-indexed choreography @Int -> Active a@ across an entire slide
-- while preserving the @StepCanvas@ presentation invariant:
--
-- * On 'StepForward' when @frame.click@ changes to @c@, plays @mkAct c@ from
--   its era start to its era end over @frame.dt@.
-- * On 'StepBackward', 'StepJump', or initial mount, snaps immediately to
--   @activeEnd (mkAct c)@.
clickTimeline :: (Int -> Active a) -> WidgetMSF a
clickTimeline mkAct =
  let initSt =
        ActiveStepState{initialized = False, localTime = 0, lastClick = 0}
      stepFn (frame, st) =
        let act = mkAct frame.click
            (t0, t1) = eraBounds act
            nextT =
              if not st.initialized
                then t1
                else case frame.direction of
                  StepBackward -> t1
                  StepJump -> t1
                  StepForward ->
                    let baseT =
                          if frame.click /= st.lastClick
                            then t0
                            else st.localTime
                     in min t1 (baseT + max 0 frame.dt)
            out =
              if nextT >= t1
                then activeEnd act
                else evalAtClamped act nextT
            st' =
              ActiveStepState
                { initialized = True
                , localTime = nextT
                , lastClick = frame.click
                }
         in (out, st')
   in feedback initSt (arr stepFn)
