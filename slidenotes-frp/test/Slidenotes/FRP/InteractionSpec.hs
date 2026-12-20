{-# LANGUAGE PatternSynonyms #-}

module Slidenotes.FRP.InteractionSpec
  ( test_interaction
  )
where

import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Slidenotes.Core.Geometry (pattern Point)
import Slidenotes.FRP.Interaction
import Slidenotes.FRP.StepCanvas (runWidgetFrames)
import Slidenotes.FRP.Types
  ( WidgetEvent (..)
  , WidgetFrame (..)
  , defaultWidgetFrame
  )

test_interaction :: TestTree
test_interaction =
  testGroup
    "Slidenotes.FRP.Interaction"
    [ testCase "FreehandStroke records O(1) samples with minDist thinning" $ do
        let st0 = emptyStroke
            st1 = applyStrokeEvent 4 (WEPointerDown (Point 10 10)) st0
            st2 = applyStrokeEvent 4 (WEPointerMove (Point 11 11)) st1
            st3 = applyStrokeEvent 4 (WEPointerMove (Point 20 10)) st2
            st4 = applyStrokeEvent 4 WEPointerUp st3
            st5 = applyStrokeEvent 4 (WEPointerMove (Point 50 50)) st4
        st1.drawing @?= True
        strokePoints st2 @?= [Point 10 10]
        strokePoints st3 @?= [Point 10 10, Point 20 10]
        st4.drawing @?= False
        strokePoints st5 @?= [Point 10 10, Point 20 10]
    , testCase "HoverPinState prioritizes hover over pin and toggles pin on action" $ do
        let f0 = defaultWidgetFrame{events = [WEHover (Just "n1")]}
            f1 = defaultWidgetFrame{events = [WEAction "pin:n2", WEHover Nothing]}
            f2 = defaultWidgetFrame{events = [WEHover (Just "n0")]}
            f3 = defaultWidgetFrame{events = [WEHover Nothing, WEAction "pin:n2"]}
            msf = hoverPinWidget (\_ active pinned -> (active, pinned))
            outs = runWidgetFrames msf [f0, f1, f2, f3]
        outs
          @?= [ (Just "n1", Nothing)
              , (Just "n2", Just "n2")
              , (Just "n0", Just "n2")
              , (Nothing, Nothing)
              ]
    , testCase "InteractiveStep syncs with slide clicks and respects prev/next/step-k bounds" $ do
        let f0 = defaultWidgetFrame{click = 0}
            f1 = defaultWidgetFrame{click = 0, events = [WEAction "next", WEAction "next"]}
            f2 = defaultWidgetFrame{click = 1}
            f3 = defaultWidgetFrame{click = 1, events = [WEAction "step-99"]}
            f4 = defaultWidgetFrame{click = 1, events = [WEAction "prev"]}
            msf = interactiveStepWidget 0 4 (\_ s -> T.pack (show s))
            outs = runWidgetFrames msf [f0, f1, f2, f3, f4]
        outs @?= ["0", "2", "1", "4", "3"]
    ]
