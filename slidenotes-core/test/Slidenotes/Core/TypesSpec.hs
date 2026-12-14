{-# LANGUAGE OverloadedStrings #-}

module Slidenotes.Core.TypesSpec
  ( test_types
  )
where

import Data.Aeson (eitherDecode, encode)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as T
import Test.Falsify (Gen, assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Types

genBuildAnim :: Gen BuildAnim
genBuildAnim =
  Gen.elem
    ( AnimNone
        :| [ AnimFade
           , AnimPop
           , AnimDrop
           , AnimWipeRight
           , AnimWipeLeft
           , AnimWipeDown
           , AnimWipeUp
           , AnimScale
           , AnimDraw
           , AnimCustom "chalk-reveal"
           ]
    )

genSlideTransition :: Gen SlideTransition
genSlideTransition =
  Gen.elem
    ( TransitionNone
        :| [ TransitionFade
           , TransitionDissolve
           , TransitionMagicMove
           , TransitionSwap
           , TransitionWipeLeft
           , TransitionWipeRight
           , TransitionWipeUp
           , TransitionWipeDown
           , TransitionSlideLeft
           , TransitionSlideRight
           , TransitionPush
           , TransitionZoom
           , TransitionCustom "curtain"
           ]
    )

genClickSpec :: Gen ClickSpec
genClickSpec =
  Gen.choose
    (pure ClickAlways)
    ( Gen.choose
        (ClickFrom <$> Gen.int (Range.inclusive (1, 20)))
        ( do
            lo <- Gen.int (Range.inclusive (0, 15))
            delta <- Gen.int (Range.inclusive (0, 10))
            pure (ClickRange lo (lo + delta))
        )
    )

test_types :: TestTree
test_types =
  testGroup
    "Slidenotes.Core.Types"
    [ testProperty "BuildAnim: parse . render == id" $ do
        anim <- gen genBuildAnim
        assert (P.eq .$ ("expected", anim) .$ ("actual", parseBuildAnim (renderBuildAnim anim)))
    , testProperty "SlideTransition: parse . render == id" $ do
        tr <- gen genSlideTransition
        assert (P.eq .$ ("expected", tr) .$ ("actual", parseSlideTransition (renderSlideTransition tr)))
    , testProperty "ClickSpec: parse . render == Right" $ do
        spec <- gen genClickSpec
        assert (P.eq .$ ("expected", Right spec) .$ ("actual", parseClickSpec (renderClickSpec spec)))
    , testProperty "ClickSpec: JSON decode . encode == Right" $ do
        spec <- gen genClickSpec
        assert (P.eq .$ ("expected", Right spec) .$ ("actual", eitherDecode (encode spec)))
    , testProperty "ClickFrom visibility is monotonic (c1 <= c2 ==> visible c1 ==> visible c2)" $ do
        k <- gen (Gen.int (Range.inclusive (1, 20)))
        c1 <- gen (Gen.int (Range.inclusive (0, 25)))
        dc <- gen (Gen.int (Range.inclusive (0, 10)))
        let c2 = c1 + dc
            spec = ClickFrom k
            holds = not (clickVisibleAt c1 spec) || clickVisibleAt c2 spec
        assert (P.eq .$ ("expected", True) .$ ("actual", holds))
    , testProperty "ClickRange visibility holds iff lo <= c <= hi" $ do
        lo <- gen (Gen.int (Range.inclusive (0, 15)))
        delta <- gen (Gen.int (Range.inclusive (0, 10)))
        c <- gen (Gen.int (Range.inclusive (0, 30)))
        let hi = lo + delta
            spec = ClickRange lo hi
            expected = c >= lo && c <= hi
        assert (P.eq .$ ("expected", expected) .$ ("actual", clickVisibleAt c spec))
    , testCase "mkClickRange rejects inverted or negative bounds" $ do
        assertBool "inverted range rejected" (isLeft (mkClickRange 5 2))
        assertBool "negative bound rejected" (isLeft (mkClickRange (-1) 3))
    , testCase "defaultDeckConfig round-trips through JSON" $ do
        eitherDecode (encode defaultDeckConfig) @?= Right defaultDeckConfig
    , testCase "parseSlideTransition normalizes Slidev view-transition alias" $ do
        parseSlideTransition "view-transition" @?= TransitionMagicMove
        T.unpack (renderSlideTransition TransitionMagicMove) @?= "magic-move"
    , testCase "ShortcutAction round-trips and normalizes pen aliases & gesture triggers" $ do
        let acts =
              [ ActNextStep
              , ActPrevStep
              , ActSlideStart
              , ActSlideEnd
              , ActFirstSlide
              , ActLastSlide
              , ActPeekPrevSlide
              , ActSkipOrReturn
              , ActToggleLaser
              , ActToggleInk
              , ActClearInk
              , ActToggleOverview
              , ActOpenPresenter
              , ActToggleFullscreen
              ]
        mapM_ (\a -> parseShortcutAction (renderShortcutAction a) @?= a) acts
        parseShortcutAction "toggle_pen" @?= ActToggleInk
        parseShortcutAction "clear_pen" @?= ActClearInk
        normalizeInputTrigger "PageDn" @?= "pagedown"
        normalizeInputTrigger "swipe-right" @?= "swiperight"
        normalizeInputTrigger "double_tap_center" @?= "doubletapcenter"
        normalizeInputTrigger "Shift+P" @?= "shift+p"
        normalizeInputTrigger "+" @?= "+"
    ]
