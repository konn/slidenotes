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
    , testCase "resolves default shortcuts including Space and Shift+d" $ do
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False " ")
          @?= Just ActNextStep
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False True "D")
          @?= Just ActClearInk
        resolveShortcut defaultShortcutConfig (normalizeKeyCombo False False False False "ArrowUp")
          @?= Just ActPeekPrevSlide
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
    , testCase "resolveSwipeAction maps 4-way swipes and ignores short jitter" $ do
        resolveSwipeAction (-80) 10 @?= Just ActNextStep
        resolveSwipeAction 80 (-12) @?= Just ActPrevStep
        resolveSwipeAction 8 (-75) @?= Just ActNextStep
        resolveSwipeAction (-6) 75 @?= Just ActPrevStep
        resolveSwipeAction 20 (-30) @?= Nothing
        resolveSwipeAction 0 0 @?= Nothing
    ]
