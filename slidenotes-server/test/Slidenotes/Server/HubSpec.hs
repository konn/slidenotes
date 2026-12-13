module Slidenotes.Server.HubSpec
  ( test_hub
  )
where

import Data.Map.Strict qualified as Map
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Slidenotes.Core.Protocol
  ( CanvasPoint (..)
  , InkStroke (..)
  , InkTool (..)
  , SyncMessage (..)
  , SyncNavPayload (..)
  )
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , SlideIndex (..)
  , StepDirection (..)
  )
import Slidenotes.Server.Hub (HubState (..), applyHubMessage, emptyHubState)

test_hub :: TestTree
test_hub =
  testGroup
    "Slidenotes.Server.Hub"
    [ testCase "tracks navigation, ink strokes, undo, and clear per slide" $ do
        let nav = SyncNavPayload{slide = SlideIndex 2, click = ClickIndex 1, direction = StepForward}
            s1 = InkStroke "st-1" (SlideIndex 2) InkPen "#e11d48" 3 [CanvasPoint 10 20]
            s2 = InkStroke "st-2" (SlideIndex 2) InkHighlighter "#facc15" 12 [CanvasPoint 30 40]
            h1 = applyHubMessage (MsgSyncNav nav) emptyHubState
            h2 = applyHubMessage (MsgInkStroke s2) (applyHubMessage (MsgInkStroke s1) h1)
            h3 = applyHubMessage (MsgInkUndo (SlideIndex 2)) h2
            h4 = applyHubMessage (MsgInkClear (SlideIndex 2)) h3
        h1.lastNav @?= Just nav
        Map.lookup 2 h2.inkBySlide @?= Just [s1, s2]
        Map.lookup 2 h3.inkBySlide @?= Just [s1]
        Map.lookup 2 h4.inkBySlide @?= Nothing
    ]
