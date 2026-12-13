-- | Dunai ('MSF') combinators implementing the @StepCanvas@ presentation
-- invariant: advancing clicks forward eases smoothly over time, whereas
-- stepping backward or jumping slides snaps instantaneously to the target state.
module Slidenotes.FRP.StepCanvas
  ( stepProgress
  , stepLerp
  , stepValue
  , holdStep
  , runWidgetFrames
  )
where

import Control.Arrow ((>>>))
import Data.Functor.Identity (Identity, runIdentity)
import Data.MonadicStreamFunction (MSF, arr, embed, feedback)

import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Easing (Easing, clamp01, lerp)
import Slidenotes.FRP.Types (WidgetFrame (..), WidgetMSF)

data ProgressState = ProgressState
  { initialized :: !Bool
  , rawT :: !Double
  , lastClick :: !Int
  }

-- | Track a normalized @[0, 1]@ animation progress triggered at @targetClick@.
stepProgress :: Int -> Double -> Easing -> WidgetMSF Double
stepProgress targetClick durSec ease =
  feedback initSt (arr stepFn)
  where
    initSt = ProgressState{initialized = False, rawT = 0, lastClick = 0}
    safeDur = max 1e-4 durSec

    stepFn (frame, st) =
      let active = frame.click >= targetClick
          targetT = if active then 1 else 0
          nextRawT =
            if not st.initialized
              then targetT
              else case frame.direction of
                StepBackward -> targetT
                StepJump -> targetT
                StepForward ->
                  if not active
                    then 0
                    else clamp01 (st.rawT + max 0 frame.dt / safeDur)
          out = ease nextRawT
          st' =
            ProgressState
              { initialized = True
              , rawT = nextRawT
              , lastClick = frame.click
              }
       in (out, st')

-- | Smoothly interpolate between @fromVal@ and @toVal@ when @click >= targetClick@.
stepLerp :: Int -> Double -> Easing -> Double -> Double -> WidgetMSF Double
stepLerp targetClick durSec ease fromVal toVal =
  stepProgress targetClick durSec ease >>> arr (lerp fromVal toVal)

data ValueState = ValueState
  { initialized :: !Bool
  , startVal :: !Double
  , targetVal :: !Double
  , curVal :: !Double
  , rawT :: !Double
  , lastClick :: !Int
  }

-- | Continuously track a click-indexed value: forward clicks ease smoothly;
-- backward/jump navigation snaps instantaneously.
stepValue :: Double -> Easing -> (Int -> Double) -> WidgetMSF Double
stepValue durSec ease targetAtClick =
  feedback initSt (arr stepFn)
  where
    safeDur = max 1e-4 durSec
    initSt =
      ValueState
        { initialized = False
        , startVal = 0
        , targetVal = 0
        , curVal = 0
        , rawT = 1
        , lastClick = 0
        }

    stepFn (frame, st) =
      let desired = targetAtClick frame.click
       in if not st.initialized
            then
              ( desired
              , ValueState
                  { initialized = True
                  , startVal = desired
                  , targetVal = desired
                  , curVal = desired
                  , rawT = 1
                  , lastClick = frame.click
                  }
              )
            else case frame.direction of
              StepBackward ->
                ( desired
                , ValueState
                    { initialized = True
                    , startVal = desired
                    , targetVal = desired
                    , curVal = desired
                    , rawT = 1
                    , lastClick = frame.click
                    }
                )
              StepJump ->
                ( desired
                , ValueState
                    { initialized = True
                    , startVal = desired
                    , targetVal = desired
                    , curVal = desired
                    , rawT = 1
                    , lastClick = frame.click
                    }
                )
              StepForward ->
                let (sVal, tVal, t0) =
                      if frame.click /= st.lastClick
                        then (st.curVal, desired, 0)
                        else (st.startVal, st.targetVal, st.rawT)
                    t1 = clamp01 (t0 + max 0 frame.dt / safeDur)
                    val = lerp sVal tVal (ease t1)
                 in ( val
                    , ValueState
                        { initialized = True
                        , startVal = sVal
                        , targetVal = tVal
                        , curVal = val
                        , rawT = t1
                        , lastClick = frame.click
                        }
                    )

-- | Pure click-indexed discrete signal.
holdStep :: (Int -> a) -> WidgetMSF a
holdStep f = arr (f . (.click))

-- | Deterministically evaluate a 'WidgetMSF' over a list of 'WidgetFrame's.
runWidgetFrames :: MSF Identity WidgetFrame a -> [WidgetFrame] -> [a]
runWidgetFrames msf fs = runIdentity (embed msf fs)
