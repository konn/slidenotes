module Slidenotes.Runtime.ModelSpec
  ( test_runtime_model
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Test.Falsify (Gen, assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Manifest
  ( DeckManifest (..)
  , SlideMeta (..)
  , currentManifestSchemaVersion
  )
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , ShortcutAction (..)
  , ShortcutConfig (..)
  , SlideIndex (..)
  , StepDirection (..)
  , defaultDeckConfig
  , defaultShortcutConfig
  )
import Slidenotes.Runtime.Model

mkManifest :: [Int] -> DeckManifest
mkManifest clicksList =
  DeckManifest
    { schemaVersion = currentManifestSchemaVersion
    , config = defaultDeckConfig
    , slides =
        [ SlideMeta
            { index = SlideIndex i
            , title = Nothing
            , layout = "default"
            , transition = Nothing
            , transitionOut = Nothing
            , clicksTotal = c
            , classes = []
            , hasNotes = False
            , widgets = []
            }
        | (i, c) <- zip [0 ..] clicksList
        ]
    , macros = Map.empty
    }

genClicksList :: Gen [Int]
genClicksList =
  Gen.list (Range.inclusive (1, 8)) (Gen.inRange (Range.inclusive (0, 5)))

test_runtime_model :: TestTree
test_runtime_model =
  testGroup
    "Slidenotes.Runtime.Model"
    [ testProperty "stepBackward after stepForward is an exact inverse within a deck" $ do
        clicks <- gen genClicksList
        let m = mkManifest clicks
            st0 = initialRuntimeState m ModeNormal
            st1 = stepForward st0
            st2 = stepBackward st1
        assert $ P.eq .$ ("slide", st2.slide) .$ ("initial", st0.slide)
        assert $ P.eq .$ ("click", st2.click) .$ ("initial", st0.click)
    , testProperty "peekPrevSlide followed by skipOrReturn restores exact slide and click" $ do
        c0 <- gen (Gen.inRange (Range.inclusive (0, 4)))
        c1 <- gen (Gen.inRange (Range.inclusive (0, 4)))
        more <- gen (Gen.list (Range.inclusive (0, 4)) (Gen.inRange (Range.inclusive (0, 4))))
        let m = mkManifest (c0 : c1 : more)
            st0 = jumpTo (SlideIndex 1) (ClickIndex c1) (initialRuntimeState m ModeNormal)
            stPeek = peekPrevSlide st0
            stBack = skipOrReturn stPeek
        assert $ P.eq .$ ("peekSlide", stPeek.slide) .$ ("slide0", SlideIndex 0)
        assert $ P.eq .$ ("restoredSlide", stBack.slide) .$ ("origSlide", st0.slide)
        assert $ P.eq .$ ("restoredClick", stBack.click) .$ ("origClick", st0.click)
        assert $ P.eq .$ ("direction", stBack.direction) .$ ("jump", StepJump)
    , testProperty "computeStageScale fits logical canvas inside any positive viewport" $ do
        vw <- fromIntegral <$> gen (Gen.inRange (Range.inclusive (320 :: Int, 3840)))
        vh <- fromIntegral <$> gen (Gen.inRange (Range.inclusive (200 :: Int, 2160)))
        let (lw, lh, scale) = computeStageScale defaultDeckConfig vw vh
        assert $ P.le .$ ("scaledW", lw * scale) .$ ("vw", vw + 1e-6)
        assert $ P.le .$ ("scaledH", lh * scale) .$ ("vh", vh + 1e-6)
    , testCase "resolves default keyboard shortcuts, Home/End, PageUp/PageDown, L, and P" $ do
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "ArrowRight")
          @?= Just ActNextStep
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False " ")
          @?= Just ActNextStep
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "ArrowLeft")
          @?= Just ActPrevStep
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "ArrowUp")
          @?= Just ActSlideStart
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "PageUp")
          @?= Just ActSlideStart
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "ArrowDown")
          @?= Just ActSlideEnd
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "PageDown")
          @?= Just ActSlideEnd
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "Home")
          @?= Just ActFirstSlide
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "End")
          @?= Just ActLastSlide
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "l")
          @?= Just ActToggleLaser
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "p")
          @?= Just ActToggleInk
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False True "P")
          @?= Just ActClearInk
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "s")
          @?= Just ActOpenPresenter
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "f")
          @?= Just ActToggleFullscreen
    , testCase "slideStart, slideEnd, firstSlide, lastSlide, and laser/pen toggles behave accurately" $ do
        let m = mkManifest [3, 2, 4]
            st0 = initialRuntimeState m ModeNormal
        st0.laserActive @?= False
        st0.inkActive @?= False
        let stLaser = applyShortcutAction ActToggleLaser st0
            stPen = applyShortcutAction ActToggleInk st0
        stLaser.laserActive @?= True
        stPen.inkActive @?= True
        let stMid = jumpTo (SlideIndex 1) (ClickIndex 1) st0
            stStart = applyShortcutAction ActSlideStart stMid
            stStartAgain = applyShortcutAction ActSlideStart stStart
            stStartAtZero = applyShortcutAction ActSlideStart st0
            stEnd = applyShortcutAction ActSlideEnd stMid
            stEndAgain = applyShortcutAction ActSlideEnd stEnd
            stLastFinal = jumpTo (SlideIndex 2) (ClickIndex 4) st0
            stEndAtLast = applyShortcutAction ActSlideEnd stLastFinal
            stFirst = applyShortcutAction ActFirstSlide stMid
            stLast = applyShortcutAction ActLastSlide stMid
        (stStart.slide, stStart.click, stStart.direction) @?= (SlideIndex 1, ClickIndex 0, StepJump)
        (stStartAgain.slide, stStartAgain.click, stStartAgain.direction) @?= (SlideIndex 0, ClickIndex 3, StepJump)
        (stStartAtZero.slide, stStartAtZero.click) @?= (SlideIndex 0, ClickIndex 0)
        (stEnd.slide, stEnd.click, stEnd.direction) @?= (SlideIndex 1, ClickIndex 2, StepJump)
        (stEndAgain.slide, stEndAgain.click, stEndAgain.direction) @?= (SlideIndex 2, ClickIndex 0, StepJump)
        (stEndAtLast.slide, stEndAtLast.click) @?= (SlideIndex 2, ClickIndex 4)
        (stFirst.slide, stFirst.click, stFirst.direction) @?= (SlideIndex 0, ClickIndex 0, StepJump)
        (stLast.slide, stLast.click, stLast.direction) @?= (SlideIndex 2, ClickIndex 0, StepJump)
        -- On a 0-click slide (initial == final), slideStart -> prev final, slideEnd -> next initial
        let mZero = mkManifest [2, 0, 3]
            stZero = jumpTo (SlideIndex 1) (ClickIndex 0) (initialRuntimeState mZero ModeNormal)
            stZeroUp = applyShortcutAction ActSlideStart stZero
            stZeroDown = applyShortcutAction ActSlideEnd stZero
        (stZeroUp.slide, stZeroUp.click, stZeroUp.direction) @?= (SlideIndex 0, ClickIndex 2, StepJump)
        (stZeroDown.slide, stZeroDown.click, stZeroDown.direction) @?= (SlideIndex 2, ClickIndex 0, StepJump)
    , testCase "parses ?print query modes and #slide/#s=3&c=2 hashes" $ do
        parseQueryAndHash "?print" ""
          @?= (ModePrint PrintFinal, Nothing, Nothing)
        parseQueryAndHash "?print&clicks=steps" "#s=3&c=2"
          @?= (ModePrint PrintSteps, Just (SlideIndex 2), Just (ClickIndex 2))
        parseQueryAndHash "" "#4"
          @?= (ModeNormal, Just (SlideIndex 3), Nothing)
    , testCase "parses stepped code highlight ranges" $ do
        parseHighlightStepLines "all|2-3,5|7" 0 @?= Nothing
        parseHighlightStepLines "all|2-3,5|7" 1 @?= Just (Set.fromList [2, 3, 5])
        parseHighlightStepLines "all|2-3,5|7" 2 @?= Just (Set.fromList [7])
        assertBool "clamps out-of-range step" (parseHighlightStepLines "all|2" 9 == Just (Set.singleton 2))
    , testCase "default swipe, tap, click, and configurable double-tap gestures resolve cleanly" $ do
        -- Default 4-way swipes
        resolveSwipeAction defaultShortcutConfig (-80) 10 @?= Just ActNextStep
        resolveSwipeAction defaultShortcutConfig 80 10 @?= Just ActPrevStep
        resolveSwipeAction defaultShortcutConfig 8 (-75) @?= Just ActSlideStart
        resolveSwipeAction defaultShortcutConfig (-6) 75 @?= Just ActSlideEnd
        resolveSwipeAction defaultShortcutConfig 20 (-30) @?= Nothing
        -- Default taps & clicks (center -> next, left -> prev)
        (decodeGestureEvent "tap" "0.5" >>= resolveGesture defaultShortcutConfig)
          @?= Just ActNextStep
        (decodeGestureEvent "click" "0.5" >>= resolveGesture defaultShortcutConfig)
          @?= Just ActNextStep
        (decodeGestureEvent "tap" "0.1" >>= resolveGesture defaultShortcutConfig)
          @?= Just ActPrevStep
        (decodeGestureEvent "click" "0.15" >>= resolveGesture defaultShortcutConfig)
          @?= Just ActPrevStep
        -- Zero-latency default when double-tap/double-click unbound
        hasDoubleTapBinding defaultShortcutConfig @?= False
        hasDoubleClickBinding defaultShortcutConfig @?= False
        -- Custom double-tap & generic fallback binding
        let customCfg =
              defaultShortcutConfig
                { bindings =
                    Map.insert
                      ActToggleOverview
                      ["o", "DoubleTap"]
                      defaultShortcutConfig.bindings
                }
        hasDoubleTapBinding customCfg @?= True
        (decodeGestureEvent "doubletap" "0.5" >>= resolveGesture customCfg)
          @?= Just ActToggleOverview
        (decodeGestureEvent "doubletap" "0.9" >>= resolveGesture customCfg)
          @?= Just ActToggleOverview
    , testCase "reloadManifest preserves slide/click and clamps if deck shrinks" $ do
        let m1 = mkManifest [3, 4, 2]
            st0 = jumpTo (SlideIndex 2) (ClickIndex 2) (initialRuntimeState m1 ModeNormal)
            m2 = mkManifest [1, 1]
            stHot = reloadManifest m2 st0
        stHot.slide @?= SlideIndex 1
        stHot.click @?= ClickIndex 1
        stHot.slideCount @?= 2
        stHot.direction @?= StepJump
    ]
