-- | Browser HTML5 Canvas 2D executor built on 'Miso.Canvas' for pure
-- 'Slidenotes.FRP.Canvas2D.Canvas2D' @diagrams@ frames.
module Slidenotes.Runtime.Canvas
  ( paintCanvas2D
  , paintWidgetCanvases
  )
where

import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (ask, runReaderT)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Miso.CSS.Color (rgba)
import Miso.Canvas
  ( Canvas
  , LineCapType (..)
  , LineJoinType (..)
  , TextAlignType (..)
  , TextBaselineType (..)
  )
import Miso.Canvas qualified as MC
import Miso.DSL
  ( FromJSVal (..)
  , JSVal
  , isNull
  , isUndefined
  , jsg
  , (!)
  , (#)
  )
import Miso.String (fromMisoString, ms)

import Slidenotes.FRP.Canvas2D
  ( Canvas2DCmd (..)
  , Canvas2DFrame (..)
  , CanvasColor (..)
  , CanvasFillRule (..)
  , CanvasLineCap (..)
  , CanvasLineJoin (..)
  , CanvasTextAlign (..)
  , CanvasTextBaseline (..)
  )

-- | Execute a pure 'Canvas2DFrame' command stream directly onto a
-- 'Miso.Canvas.CanvasContext2D' via 'Miso.Canvas'.
paintCanvas2D :: Canvas2DFrame -> Canvas ()
paintCanvas2D frame = mapM_ execCmd frame.commands

execCmd :: Canvas2DCmd -> Canvas ()
execCmd = \case
  C2Save -> MC.save ()
  C2Restore -> MC.restore ()
  C2Transform a b c d e f -> MC.transform (a, b, c, d, e, f)
  C2BeginPath -> MC.beginPath ()
  C2MoveTo x y -> MC.moveTo (x, y)
  C2LineTo x y -> MC.lineTo (x, y)
  C2BezierCurveTo c1x c1y c2x c2y x y ->
    MC.bezierCurveTo (c1x, c1y, c2x, c2y, x, y)
  C2ClosePath -> MC.closePath ()
  C2Fill FillNonZero -> MC.fill ()
  C2Fill FillEvenOdd -> do
    ctx <- ask
    liftIO (void (ctx # "fill" $ [ms ("evenodd" :: Text)]))
  C2Stroke -> MC.stroke ()
  C2SetFillStyle (CanvasColor r g b a) ->
    MC.fillStyle (MC.color (rgba r g b a))
  C2SetStrokeStyle (CanvasColor r g b a) ->
    MC.strokeStyle (MC.color (rgba r g b a))
  C2SetLineWidth w -> MC.lineWidth w
  C2SetLineCap cap -> MC.lineCap (toMisoLineCap cap)
  C2SetLineJoin jn -> MC.lineJoin (toMisoLineJoin jn)
  C2SetLineDash ds offset -> do
    ctx <- ask
    liftIO (void (ctx # "setLineDash" $ [ds]))
    MC.set "lineDashOffset" offset
  C2SetGlobalAlpha a -> MC.globalAlpha a
  C2SetFont f -> MC.font (ms f)
  C2SetTextAlign al -> MC.textAlign (toMisoTextAlign al)
  C2SetTextBaseline bl -> MC.textBaseline (toMisoTextBaseline bl)
  C2FillText txt x y -> MC.fillText (ms txt, x, y)

toMisoLineCap :: CanvasLineCap -> LineCapType
toMisoLineCap = \case
  CapButt -> LineCapButt
  CapRound -> LineCapRound
  CapSquare -> LineCapSquare

toMisoLineJoin :: CanvasLineJoin -> LineJoinType
toMisoLineJoin = \case
  JoinMiter -> LineJoinMiter
  JoinRound -> LineJoinRound
  JoinBevel -> LineJoinBevel

toMisoTextAlign :: CanvasTextAlign -> TextAlignType
toMisoTextAlign = \case
  AlignLeft -> TextAlignLeft
  AlignCenter -> TextAlignCenter
  AlignRight -> TextAlignRight

toMisoTextBaseline :: CanvasTextBaseline -> TextBaselineType
toMisoTextBaseline = \case
  BaseAlphabetic -> TextBaselineAlphabetic
  BaseMiddle -> TextBaselineMiddle
  BaseTop -> TextBaselineTop
  BaseBottom -> TextBaselineBottom

-- | Paint all @<canvas data-sn-canvas-2d="1">@ elements inside mounted widget
-- @idx@ at HiDPI resolution via 'Miso.Canvas'.
paintWidgetCanvases :: Int -> IO ()
paintWidgetCanvases idx = do
  bridge <- jsg "__snBridge"
  entriesVal <- bridge # "prepareWidgetCanvases" $ [idx]
  isN <- isNull entriesVal
  isU <- isUndefined entriesVal
  if isN || isU
    then pure ()
    else do
      lenVal <- entriesVal ! "length"
      len <- fromMaybe (0 :: Int) <$> fromJSVal lenVal
      forM_ [0 .. len - 1] $ \i -> do
        entry <- entriesVal # "at" $ [i]
        ctx :: JSVal <- entry ! "ctx"
        cmdsVal <- entry ! "cmds"
        mCmds <- fmap (fromMisoString @Text) <$> fromJSVal cmdsVal
        case mCmds of
          Nothing -> pure ()
          Just rawJson ->
            case Aeson.eitherDecode (BSL.fromStrict (TE.encodeUtf8 rawJson)) of
              Left _ -> pure ()
              Right frame -> runReaderT (paintCanvas2D frame) ctx
