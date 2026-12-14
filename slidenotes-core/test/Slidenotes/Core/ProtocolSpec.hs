module Slidenotes.Core.ProtocolSpec
  ( test_protocol
  )
where

import Data.Aeson (eitherDecode, encode)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (Gen, assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import Slidenotes.Core.Protocol
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , SlideIndex (..)
  , StepDirection (..)
  )

genNormalizedPoint :: Gen NormalizedPoint
genNormalizedPoint = do
  ix <- Gen.int (Range.inclusive (0, 1000))
  iy <- Gen.int (Range.inclusive (0, 1000))
  pure (clampNormalizedPoint (fromIntegral ix / 1000) (fromIntegral iy / 1000))

genSyncMessage :: Gen SyncMessage
genSyncMessage =
  Gen.choose
    ( Gen.choose
        (MsgHello <$> Gen.elem (RoleProjector :| [RolePresenter, RoleRemote]))
        ( do
            slide <- SlideIndex <$> Gen.int (Range.inclusive (0, 100))
            click <- ClickIndex <$> Gen.int (Range.inclusive (0, 30))
            direction <- Gen.elem (StepForward :| [StepBackward, StepJump])
            pure (MsgSyncNav SyncNavPayload{slide, click, direction})
        )
    )
    ( Gen.choose
        ( do
            active <- Gen.bool False
            position <- genNormalizedPoint
            pure (MsgLaserMove LaserMovePayload{active, position})
        )
        ( Gen.choose
            ( do
                slide <- SlideIndex <$> Gen.int (Range.inclusive (0, 50))
                tool <- Gen.elem (InkPen :| [InkHighlighter, InkEraser])
                pure
                  ( MsgInkStroke
                      InkStroke
                        { strokeId = "stroke-1"
                        , slide
                        , tool
                        , color = "#fffb00"
                        , width = 3.0
                        , points = [CanvasPoint 10 20, CanvasPoint 100 150]
                        }
                  )
            )
            ( Gen.choose
                (MsgInkClear . SlideIndex <$> Gen.int (Range.inclusive (0, 50)))
                ( do
                    running <- Gen.bool False
                    elapsedSec <- Gen.int (Range.inclusive (0, 7200))
                    pure (MsgPresenterTimer TimerPayload{running, elapsedSec})
                )
            )
        )
    )

test_protocol :: TestTree
test_protocol =
  testGroup
    "Slidenotes.Core.Protocol"
    [ testProperty "SyncMessage: JSON decode . encode == Right" $ do
        msg <- gen genSyncMessage
        assert (P.eq .$ ("expected", Right msg) .$ ("actual", eitherDecode (encode msg)))
    , testCase "dev-mode SyncMessage variants round-trip through JSON" $ do
        let msgs =
              [ MsgHotCss "42"
              , MsgHotDeck "43"
              , MsgDevError "Line 10: syntax error"
              , MsgDevClearError
              , MsgReloadDeck "44"
              ]
        mapM_ (\m -> assertBool (show m) (eitherDecode (encode m) == Right m)) msgs
    , testCase "mkNormalizedPoint rejects out-of-range coordinates" $ do
        assertBool "x < 0 rejected" (isLeft (mkNormalizedPoint (-0.01) 0.5))
        assertBool "y > 1 rejected" (isLeft (mkNormalizedPoint 0.5 1.01))
        assertBool "NaN rejected" (isLeft (mkNormalizedPoint (0 / 0) 0.5))
    ]
