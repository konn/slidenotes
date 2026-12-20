{-# LANGUAGE DerivingStrategies #-}

-- | Reusable pure interactive state machines for Dunai FRP presentation
-- widgets: O(1)-append freehand drawing strokes, hover-and-pin selection, and
-- click-synced step counters with button controls.
module Slidenotes.FRP.Interaction
  ( -- * Freehand Drawing Strokes
    FreehandStroke (..)
  , emptyStroke
  , strokeFromPoints
  , strokePoints
  , applyStrokeEvent

    -- * Hover & Click-to-Pin Selection
  , HoverPinState (..)
  , emptyHoverPin
  , activeHoverPin
  , applyHoverPinEvent
  , applyHoverPinWithHitTest
  , hoverPinWidget

    -- * Click-Synced + Button-Controlled Steps
  , InteractiveStep (..)
  , initInteractiveStep
  , applyStepEvent
  , syncInteractiveStep
  , interactiveStepWidget
  )
where

import Control.Applicative ((<|>))
import Control.Monad.Trans.State.Strict (get, modify')
import Data.DList (DList)
import Data.DList qualified as DL
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

import Slidenotes.Core.Geometry (Point, distanceA)
import Slidenotes.FRP.StepCanvas (statefulWidget)
import Slidenotes.FRP.Types
  ( ThemePalette
  , WidgetEvent (..)
  , WidgetFrame (..)
  , WidgetMSF
  )

--------------------------------------------------------------------------------
-- Freehand Drawing Strokes (DList-backed O(1) append + distance thinning)
--------------------------------------------------------------------------------

-- | Pure freehand pointer stroke state backed by a 'DList' for O(1) sample
-- appends at 60fps in WebAssembly.
data FreehandStroke = FreehandStroke
  { points :: !(DList Point)
  , lastPoint :: !(Maybe Point)
  , drawing :: !Bool
  }
  deriving stock (Show, Eq)

-- | Empty idle stroke with no drawn points.
emptyStroke :: FreehandStroke
emptyStroke =
  FreehandStroke
    { points = DL.empty
    , lastPoint = Nothing
    , drawing = False
    }

-- | Initialize a completed (non-drawing) stroke from a list of preset points.
strokeFromPoints :: [Point] -> FreehandStroke
strokeFromPoints pts =
  FreehandStroke
    { points = DL.fromList pts
    , lastPoint = listToMaybe (reverse pts)
    , drawing = False
    }

-- | Materialize the drawn stroke points in drawing order.
strokePoints :: FreehandStroke -> [Point]
strokePoints st = DL.toList st.points

-- | Apply a 'WidgetEvent' to a 'FreehandStroke', ignoring pointer moves closer
-- than @minDist@ canvas pixels to the previous sample.
applyStrokeEvent :: Double -> WidgetEvent -> FreehandStroke -> FreehandStroke
applyStrokeEvent minDist ev st = case ev of
  WEPointerDown p ->
    FreehandStroke
      { points = DL.singleton p
      , lastPoint = Just p
      , drawing = True
      }
  WEPointerMove p
    | st.drawing ->
        case st.lastPoint of
          Just prev | distanceA prev p < minDist -> st
          _ ->
            st
              { points = DL.snoc st.points p
              , lastPoint = Just p
              }
    | otherwise -> st
  WEPointerUp ->
    st{drawing = False}
  _ -> st

--------------------------------------------------------------------------------
-- Hover & Click-to-Pin Selection
--------------------------------------------------------------------------------

-- | Interactive selection state supporting transient mouseover ('WEHover')
-- paired with click-to-pin toggle (@WEAction "pin:<id>"@) and @"clear"@.
data HoverPinState = HoverPinState
  { hovered :: !(Maybe Text)
  , pinned :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

-- | Initial unselected 'HoverPinState'.
emptyHoverPin :: HoverPinState
emptyHoverPin = HoverPinState{hovered = Nothing, pinned = Nothing}

-- | Currently active item identifier (hover takes priority over pinned).
activeHoverPin :: HoverPinState -> Maybe Text
activeHoverPin st = st.hovered <|> st.pinned

-- | Update a 'HoverPinState' with a single 'WidgetEvent'.
applyHoverPinEvent :: WidgetEvent -> HoverPinState -> HoverPinState
applyHoverPinEvent ev st = case ev of
  WEHover mId -> st{hovered = mId}
  WEAction act ->
    case T.stripPrefix "pin:" act of
      Just nid ->
        if st.pinned == Just nid
          then st{pinned = Nothing}
          else st{pinned = Just nid}
      Nothing ->
        if act == "clear" then emptyHoverPin else st
  _ -> st

-- | Update a 'HoverPinState' with a single 'WidgetEvent', resolving canvas
-- pointer hover ('WEPointerHover') and clicks ('WEPointerDown') through a pure
-- hit-test function (e.g. 'Slidenotes.FRP.Canvas2D.hitTestCanvas').
applyHoverPinWithHitTest
  :: (Point -> Maybe Text) -> WidgetEvent -> HoverPinState -> HoverPinState
applyHoverPinWithHitTest hitTest ev st = case ev of
  WEPointerHover mPt -> st{hovered = mPt >>= hitTest}
  WEPointerDown pt -> case hitTest pt of
    Just nid ->
      if st.pinned == Just nid
        then st{pinned = Nothing}
        else st{pinned = Just nid}
    Nothing -> st
  _ -> applyHoverPinEvent ev st

-- | Lift a renderer @(palette -> activeId -> pinnedId -> a)@ into a stateful
-- hover-and-pin 'WidgetMSF'.
hoverPinWidget
  :: (ThemePalette -> Maybe Text -> Maybe Text -> a)
  -> WidgetMSF a
hoverPinWidget render =
  statefulWidget emptyHoverPin $ \frame -> do
    modify' (\st0 -> foldl (flip applyHoverPinEvent) st0 frame.events)
    st1 <- get
    pure (render frame.palette (activeHoverPin st1) st1.pinned)

--------------------------------------------------------------------------------
-- Click-Synced + Button-Controlled Discrete Step
--------------------------------------------------------------------------------

-- | Discrete step state that follows slide clicks while also allowing local
-- @"prev"@, @"next"@, and @"step-<k>"@ widget button actions within bounds.
data InteractiveStep = InteractiveStep
  { step :: !Int
  , lastClick :: !Int
  }
  deriving stock (Show, Eq)

-- | Initial 'InteractiveStep' starting at @initialStep@.
initInteractiveStep :: Int -> InteractiveStep
initInteractiveStep initialStep =
  InteractiveStep{step = initialStep, lastClick = initialStep}

clampBounds :: Int -> Int -> Int -> Int
clampBounds lo hi n = max lo (min hi n)

-- | Apply a @"prev"@, @"next"@, or @"step-<k>"@ 'WidgetEvent' clamped to
-- @[lo, hi]@.
applyStepEvent
  :: Int -> Int -> WidgetEvent -> InteractiveStep -> InteractiveStep
applyStepEvent lo hi ev st = case ev of
  WEAction "prev" -> st{step = clampBounds lo hi (st.step - 1)}
  WEAction "next" -> st{step = clampBounds lo hi (st.step + 1)}
  WEAction act ->
    case T.stripPrefix "step-" act >>= readMaybe . T.unpack of
      Just k -> st{step = clampBounds lo hi k}
      Nothing -> st
  _ -> st

-- | Synchronize an 'InteractiveStep' with both slide click changes and local
-- button events in a 'WidgetFrame'.
syncInteractiveStep
  :: Int -> Int -> WidgetFrame -> InteractiveStep -> InteractiveStep
syncInteractiveStep lo hi frame st0 =
  let stAfterClick =
        if frame.click /= st0.lastClick
          then
            InteractiveStep
              { step = clampBounds lo hi frame.click
              , lastClick = frame.click
              }
          else st0
   in foldl (flip (applyStepEvent lo hi)) stAfterClick frame.events

-- | Lift a step-indexed renderer @(frame -> step -> a)@ into a stateful
-- 'WidgetMSF' synchronized with slide clicks and @"prev"@/@"next"@/@"step-k"@
-- buttons clamped to @[lo, hi]@.
interactiveStepWidget :: Int -> Int -> (WidgetFrame -> Int -> a) -> WidgetMSF a
interactiveStepWidget lo hi render =
  statefulWidget (initInteractiveStep lo) $ \frame -> do
    modify' (syncInteractiveStep lo hi frame)
    st1 <- get
    pure (render frame st1.step)
