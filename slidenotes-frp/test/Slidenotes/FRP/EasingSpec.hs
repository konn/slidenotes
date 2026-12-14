module Slidenotes.FRP.EasingSpec
  ( test_easing
  )
where

import Test.Falsify (assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import Slidenotes.FRP.Easing

allEasings :: [(String, Easing)]
allEasings =
  [ ("linear", easeLinear)
  , ("in-quad", easeInQuad)
  , ("out-quad", easeOutQuad)
  , ("in-out-quad", easeInOutQuad)
  , ("in-cubic", easeInCubic)
  , ("out-cubic", easeOutCubic)
  , ("in-out-cubic", easeInOutCubic)
  , ("out-back", easeOutBack)
  , ("out-expo", easeOutExpo)
  , ("spring", easeSpring)
  ]

test_easing :: TestTree
test_easing =
  testGroup
    "Slidenotes.FRP.Easing"
    [ testCase "every easing curve hits exact boundary values f 0 == 0 and f 1 == 1" $
        mapM_
          ( \(name, f) -> do
              assertBool (name <> " at 0") (abs (f 0) < 1e-12)
              assertBool (name <> " at 1") (abs (f 1 - 1) < 1e-12)
          )
          allEasings
    , testCase "parseEasing accepts both kebab-case and camelCase names" $ do
        let pairs =
              [ ("linear", "easeLinear")
              , ("in-quad", "easeInQuad")
              , ("out-quad", "easeOutQuad")
              , ("in-out-quad", "easeInOutQuad")
              , ("in-cubic", "easeInCubic")
              , ("out-cubic", "easeOutCubic")
              , ("in-out-cubic", "easeInOutCubic")
              , ("out-back", "easeOutBack")
              , ("out-expo", "easeOutExpo")
              , ("spring", "easeSpring")
              ]
        mapM_
          ( \(kebab, camel) ->
              assertBool
                (show camel <> " matches " <> show kebab)
                (abs (parseEasing camel 0.37 - parseEasing kebab 0.37) < 1e-12)
          )
          pairs
    , testProperty "easeOutCubic is monotonic on [0, 1]" $ do
        a <- (\n -> fromIntegral n / 1000) <$> gen (Gen.inRange (Range.inclusive (0 :: Int, 1000)))
        b <- (\n -> fromIntegral n / 1000) <$> gen (Gen.inRange (Range.inclusive (0 :: Int, 1000)))
        let lo = min a b
            hi = max a b
        assert $ P.le .$ ("f(lo)", easeOutCubic lo) .$ ("f(hi)", easeOutCubic hi)
    ]
