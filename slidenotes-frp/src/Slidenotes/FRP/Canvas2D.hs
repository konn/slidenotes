{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

-- | Pure HTML5 Canvas 2D backend for @diagrams-lib@ ('Canvas2D') paired with
-- first-class 'D.QDiagram' spatial hit-testing ('tagHit', 'sampleCanvas',
-- 'hitTestCanvas').
--
-- Compiles purely on native GHC (for unit tests without a browser) and GHC
-- WebAssembly, emitting a compact JSON-serializable 'Canvas2DFrame' executed
-- directly on the browser's @CanvasRenderingContext2D@ via @Miso.Canvas@ in
-- @slidenotes-runtime@ — avoiding per-frame SVG XML serialization and DOM
-- re-parsing during 60fps interactive dragging and animation.
module Slidenotes.FRP.Canvas2D
  ( -- * Pure @diagrams@ Canvas 2D Backend
    Canvas2D (..)
  , CanvasDiagram
  , InteractiveDiagram
  , CanvasColor (..)
  , colourToCanvasColor
  , CanvasFillRule (..)
  , CanvasLineCap (..)
  , CanvasLineJoin (..)
  , CanvasTextAlign (..)
  , CanvasTextBaseline (..)
  , Canvas2DCmd (..)
  , Canvas2DFrame (..)
  , renderCanvas2D
  , overlayCanvasFrame
  , strokeCanvasFrame
  , canvasFrameHtml
  , canvasDiagramHtml

    -- * @QDiagram@ Spatial Hit-Testing (Pure @diagrams-lib@ Queries)
  , D.QDiagram
  , Last (..)
  , D.value
  , D.sample
  , D.resetValue
  , D.clearValue
  , tagHit
  , noHit
  , sampleCanvas
  , hitTestCanvas
  )
where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , withArray
  )
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString.Lazy qualified as BSL
import Data.DList (DList)
import Data.DList qualified as DL
import Data.Foldable (toList)
import Data.Monoid (Last (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Tree (Tree (..))
import Diagrams.Attributes
  ( Dashing (..)
  , LineCap (..)
  , LineJoin (..)
  , LineWidth
  , Opacity
  , colorToSRGBA
  , getDashing
  , getLineCap
  , getLineJoin
  , getLineWidth
  , getOpacity
  )
import Diagrams.Core.Compile (renderDia)
import Diagrams.Core.Style (Style, getAttr)
import Diagrams.Core.Transform (onBasis)
import Diagrams.Core.Types
  ( Annotation (..)
  , Backend (..)
  , Prim (..)
  , RNode (..)
  , RTree
  , Renderable (..)
  )
import Diagrams.Path (Path, pathTrails)
import Diagrams.Prelude (V2 (..))
import Diagrams.Prelude qualified as D
import Diagrams.Segment (FixedSegment (..))
import Diagrams.Trail (fixTrail, isLoop)
import Diagrams.TwoD.Adjust (adjustDia2D)
import Diagrams.TwoD.Attributes
  ( FillTexture
  , LineTexture
  , Texture (..)
  , getFillTexture
  , getLineTexture
  )
import Diagrams.TwoD.Path (FillRule (..))
import Diagrams.TwoD.Text
  ( Font
  , FontSize
  , FontSlant (..)
  , FontWeight (..)
  , TextAlignment (..)
  , getFont
  , getFontSize
  , getFontSlant
  , getFontWeight
  )
import Diagrams.TwoD.Text qualified as DText
import GHC.Generics (Generic)
import Lucid (Html)
import Lucid qualified as L
import Lucid.Base (makeAttributes)
import Numeric (showFFloat)

import Slidenotes.Core.Geometry (Point, nearZero, pattern Point)
import Slidenotes.FRP.Scene
  ( SvgFit (..)
  , SvgOptions (..)
  , canvasPoint
  , pinCanvas
  )

--------------------------------------------------------------------------------
-- Canvas 2D Command Stream (Browser-Independent & JSON-Serializable)
--------------------------------------------------------------------------------

-- | sRGBA color with 0..255 integer RGB channels and 0..1 alpha, matching
-- @Miso.CSS.Color.rgba@ directly with zero CSS string parsing.
data CanvasColor = CanvasColor !Int !Int !Int !Double
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasColor

instance FromJSON CanvasColor

data CanvasFillRule
  = FillNonZero
  | FillEvenOdd
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasFillRule

instance FromJSON CanvasFillRule

data CanvasLineCap
  = CapButt
  | CapRound
  | CapSquare
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasLineCap

instance FromJSON CanvasLineCap

data CanvasLineJoin
  = JoinMiter
  | JoinRound
  | JoinBevel
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasLineJoin

instance FromJSON CanvasLineJoin

data CanvasTextAlign
  = AlignLeft
  | AlignCenter
  | AlignRight
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasTextAlign

instance FromJSON CanvasTextAlign

data CanvasTextBaseline
  = BaseAlphabetic
  | BaseMiddle
  | BaseTop
  | BaseBottom
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasTextBaseline

instance FromJSON CanvasTextBaseline

-- | Low-level HTML5 Canvas 2D drawing instruction emitted by the pure
-- 'Canvas2D' @diagrams@ backend.
data Canvas2DCmd
  = C2Save
  | C2Restore
  | C2Transform !Double !Double !Double !Double !Double !Double
  | C2BeginPath
  | C2MoveTo !Double !Double
  | C2LineTo !Double !Double
  | C2BezierCurveTo !Double !Double !Double !Double !Double !Double
  | C2ClosePath
  | C2Fill !CanvasFillRule
  | C2Stroke
  | C2SetFillStyle !CanvasColor
  | C2SetStrokeStyle !CanvasColor
  | C2SetLineWidth !Double
  | C2SetLineCap !CanvasLineCap
  | C2SetLineJoin !CanvasLineJoin
  | C2SetLineDash ![Double] !Double
  | C2SetGlobalAlpha !Double
  | C2SetFont !Text
  | C2SetTextAlign !CanvasTextAlign
  | C2SetTextBaseline !CanvasTextBaseline
  | C2FillText !Text !Double !Double
  deriving stock (Show, Eq, Generic)

instance ToJSON Canvas2DCmd where
  toJSON = \case
    C2Save -> toJSON ["sv" :: Text]
    C2Restore -> toJSON ["rs" :: Text]
    C2Transform a b c d e f ->
      toJSON
        [ toJSON ("tr" :: Text)
        , toJSON a
        , toJSON b
        , toJSON c
        , toJSON d
        , toJSON e
        , toJSON f
        ]
    C2BeginPath -> toJSON ["bp" :: Text]
    C2MoveTo x y -> toJSON [toJSON ("m" :: Text), toJSON x, toJSON y]
    C2LineTo x y -> toJSON [toJSON ("l" :: Text), toJSON x, toJSON y]
    C2BezierCurveTo c1x c1y c2x c2y x y ->
      toJSON
        [ toJSON ("c" :: Text)
        , toJSON c1x
        , toJSON c1y
        , toJSON c2x
        , toJSON c2y
        , toJSON x
        , toJSON y
        ]
    C2ClosePath -> toJSON ["z" :: Text]
    C2Fill FillNonZero -> toJSON [toJSON ("f" :: Text), toJSON (0 :: Int)]
    C2Fill FillEvenOdd -> toJSON [toJSON ("f" :: Text), toJSON (1 :: Int)]
    C2Stroke -> toJSON ["s" :: Text]
    C2SetFillStyle (CanvasColor r g b a) ->
      toJSON [toJSON ("fs" :: Text), toJSON r, toJSON g, toJSON b, toJSON a]
    C2SetStrokeStyle (CanvasColor r g b a) ->
      toJSON [toJSON ("ss" :: Text), toJSON r, toJSON g, toJSON b, toJSON a]
    C2SetLineWidth w -> toJSON [toJSON ("lw" :: Text), toJSON w]
    C2SetLineCap cap ->
      toJSON
        [ toJSON ("lc" :: Text)
        , toJSON
            ( case cap of
                CapButt -> 0 :: Int
                CapRound -> 1
                CapSquare -> 2
            )
        ]
    C2SetLineJoin jn ->
      toJSON
        [ toJSON ("lj" :: Text)
        , toJSON
            ( case jn of
                JoinMiter -> 0 :: Int
                JoinRound -> 1
                JoinBevel -> 2
            )
        ]
    C2SetLineDash ds off ->
      toJSON [toJSON ("ld" :: Text), toJSON ds, toJSON off]
    C2SetGlobalAlpha a -> toJSON [toJSON ("al" :: Text), toJSON a]
    C2SetFont f -> toJSON [toJSON ("fn" :: Text), toJSON f]
    C2SetTextAlign al ->
      toJSON
        [ toJSON ("ta" :: Text)
        , toJSON
            ( case al of
                AlignLeft -> 0 :: Int
                AlignCenter -> 1
                AlignRight -> 2
            )
        ]
    C2SetTextBaseline bl ->
      toJSON
        [ toJSON ("tb" :: Text)
        , toJSON
            ( case bl of
                BaseAlphabetic -> 0 :: Int
                BaseMiddle -> 1
                BaseTop -> 2
                BaseBottom -> 3
            )
        ]
    C2FillText txt x y ->
      toJSON [toJSON ("ft" :: Text), toJSON txt, toJSON x, toJSON y]

instance FromJSON Canvas2DCmd where
  parseJSON = withArray "Canvas2DCmd" $ \arr -> case toList arr of
    [String "sv"] -> pure C2Save
    [String "rs"] -> pure C2Restore
    [String "tr", a, b, c, d, e, f] ->
      C2Transform
        <$> parseJSON a
        <*> parseJSON b
        <*> parseJSON c
        <*> parseJSON d
        <*> parseJSON e
        <*> parseJSON f
    [String "bp"] -> pure C2BeginPath
    [String "m", x, y] -> C2MoveTo <$> parseJSON x <*> parseJSON y
    [String "l", x, y] -> C2LineTo <$> parseJSON x <*> parseJSON y
    [String "c", c1x, c1y, c2x, c2y, x, y] ->
      C2BezierCurveTo
        <$> parseJSON c1x
        <*> parseJSON c1y
        <*> parseJSON c2x
        <*> parseJSON c2y
        <*> parseJSON x
        <*> parseJSON y
    [String "z"] -> pure C2ClosePath
    [String "f", r] -> do
      code :: Int <- parseJSON r
      pure (C2Fill (if code == 1 then FillEvenOdd else FillNonZero))
    [String "s"] -> pure C2Stroke
    [String "fs", r, g, b, a] ->
      C2SetFillStyle
        <$> ( CanvasColor
                <$> parseJSON r
                <*> parseJSON g
                <*> parseJSON b
                <*> parseJSON a
            )
    [String "ss", r, g, b, a] ->
      C2SetStrokeStyle
        <$> ( CanvasColor
                <$> parseJSON r
                <*> parseJSON g
                <*> parseJSON b
                <*> parseJSON a
            )
    [String "lw", w] -> C2SetLineWidth <$> parseJSON w
    [String "lc", c] -> C2SetLineCap <$> (parseCap =<< parseJSON c)
    [String "lj", j] -> C2SetLineJoin <$> (parseJoin =<< parseJSON j)
    [String "ld", ds, off] -> C2SetLineDash <$> parseJSON ds <*> parseJSON off
    [String "al", a] -> C2SetGlobalAlpha <$> parseJSON a
    [String "fn", f] -> C2SetFont <$> parseJSON f
    [String "ta", al] -> C2SetTextAlign <$> (parseAlign =<< parseJSON al)
    [String "tb", bl] -> C2SetTextBaseline <$> (parseBase =<< parseJSON bl)
    [String "ft", txt, x, y] ->
      C2FillText <$> parseJSON txt <*> parseJSON x <*> parseJSON y
    _ -> fail "Invalid compact Canvas2DCmd array"
    where
      parseCap :: Int -> Parser CanvasLineCap
      parseCap = \case
        1 -> pure CapRound
        2 -> pure CapSquare
        _ -> pure CapButt
      parseJoin :: Int -> Parser CanvasLineJoin
      parseJoin = \case
        1 -> pure JoinRound
        2 -> pure JoinBevel
        _ -> pure JoinMiter
      parseAlign :: Int -> Parser CanvasTextAlign
      parseAlign = \case
        1 -> pure AlignCenter
        2 -> pure AlignRight
        _ -> pure AlignLeft
      parseBase :: Int -> Parser CanvasTextBaseline
      parseBase = \case
        1 -> pure BaseMiddle
        2 -> pure BaseTop
        3 -> pure BaseBottom
        _ -> pure BaseAlphabetic

-- | Self-contained logical-coordinate Canvas 2D frame ready for @Miso.Canvas@.
data Canvas2DFrame = Canvas2DFrame
  { width :: !Double
  , height :: !Double
  , commands :: ![Canvas2DCmd]
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON Canvas2DFrame

instance FromJSON Canvas2DFrame

--------------------------------------------------------------------------------
-- Pure diagrams-core Backend Implementation
--------------------------------------------------------------------------------

-- | Pure @diagrams-lib@ backend token compiling 2D 'D.QDiagram's to
-- 'Canvas2DFrame' command lists for @Miso.Canvas@.
data Canvas2D = Canvas2D
  deriving stock (Show, Eq)

-- | Standard non-interactive 2D diagram targeting 'Canvas2D'.
type CanvasDiagram = D.Diagram Canvas2D

-- | Query-bearing 2D diagram targeting 'Canvas2D' (e.g. @InteractiveDiagram
-- (Last Text)@ for pure hover/click hit-testing via 'hitTestCanvas').
type InteractiveDiagram m = D.QDiagram Canvas2D V2 Double m

type instance D.V Canvas2D = V2

type instance D.N Canvas2D = Double

-- | Internal render state threaded while interpreting an 'RTree'.
data DrawState = DrawState
  { hasFill :: !Bool
  , lineWidth :: !Double
  , fillRule :: !CanvasFillRule
  , fontFamily :: !Text
  , fontSize :: !Double
  , fontWeight :: !Text
  , fontSlant :: !Text
  , alpha :: !Double
  }

defaultDrawState :: DrawState
defaultDrawState =
  DrawState
    { hasFill = False
    , lineWidth = 1.0
    , fillRule = FillNonZero
    , fontFamily = "system-ui, -apple-system, sans-serif"
    , fontSize = 14.0
    , fontWeight = ""
    , fontSlant = ""
    , alpha = 1.0
    }

instance Backend Canvas2D V2 Double where
  data Render Canvas2D V2 Double = C2Render (DrawState -> DList Canvas2DCmd)
  type Result Canvas2D V2 Double = Canvas2DFrame
  data Options Canvas2D V2 Double = Canvas2DOptions
    { size :: !(D.SizeSpec V2 Double)
    , logicalWidth :: !Double
    , logicalHeight :: !Double
    , pinnedCanvas :: !Bool
    }

  adjustDia Canvas2D opts dia
    | opts.pinnedCanvas = (opts, mempty, dia)
    | otherwise = adjustDia2D sizeLens Canvas2D opts dia
    where
      sizeLens f o = fmap (\s -> o{size = s}) (f o.size)

  renderRTree Canvas2D opts rt =
    let rootTransform =
          if opts.pinnedCanvas
            then [C2Transform 1 0 0 (-1) 0 0]
            else
              [ C2Transform
                  1
                  0
                  0
                  (-1)
                  (opts.logicalWidth / 2)
                  (opts.logicalHeight / 2)
              ]
        bodyCmds = DL.toList (renderNode defaultDrawState rt)
     in Canvas2DFrame
          { width = opts.logicalWidth
          , height = opts.logicalHeight
          , commands = [C2Save] <> rootTransform <> bodyCmds <> [C2Restore]
          }

instance Semigroup (Render Canvas2D V2 Double) where
  C2Render f <> C2Render g = C2Render (\st -> f st <> g st)

instance Monoid (Render Canvas2D V2 Double) where
  mempty = C2Render (const DL.empty)

renderNode
  :: DrawState -> RTree Canvas2D V2 Double Annotation -> DList Canvas2DCmd
renderNode st (Node node children) = case node of
  RStyle sty ->
    let (st', styleCmds) = applyCanvasStyle st sty
        childCmds = mconcat (map (renderNode st') children)
     in DL.singleton C2Save
          <> styleCmds
          <> childCmds
          <> DL.singleton C2Restore
  RAnnot (OpacityGroup op) ->
    let nextAlpha = clampAlpha (st.alpha * op)
        st' = st{alpha = nextAlpha}
     in DL.singleton C2Save
          <> DL.singleton (C2SetGlobalAlpha nextAlpha)
          <> mconcat (map (renderNode st') children)
          <> DL.singleton C2Restore
  RAnnot _ ->
    mconcat (map (renderNode st) children)
  RPrim (Prim p) ->
    let C2Render f = render Canvas2D p
     in f st <> mconcat (map (renderNode st) children)
  REmpty ->
    mconcat (map (renderNode st) children)

applyCanvasStyle
  :: DrawState -> Style V2 Double -> (DrawState, DList Canvas2DCmd)
applyCanvasStyle st0 sty =
  let (hasFill', fillCmds) = case getAttr @(FillTexture Double) sty of
        Just ft -> case getFillTexture ft of
          SC sc -> (True, DL.singleton (C2SetFillStyle (toCanvasColor sc)))
          _ -> (st0.hasFill, DL.empty)
        Nothing -> (st0.hasFill, DL.empty)
      strokeColorCmds = case getAttr @(LineTexture Double) sty of
        Just lt -> case getLineTexture lt of
          SC sc -> DL.singleton (C2SetStrokeStyle (toCanvasColor sc))
          _ -> DL.empty
        Nothing -> DL.empty
      (lw', lwCmds) = case getAttr @(LineWidth Double) sty of
        Just lwAttr ->
          let w = getLineWidth lwAttr
           in (w, if w > 0 then DL.singleton (C2SetLineWidth w) else DL.empty)
        Nothing -> (st0.lineWidth, DL.empty)
      capCmds = case getAttr @LineCap sty of
        Just lc -> DL.singleton (C2SetLineCap (toCanvasLineCap (getLineCap lc)))
        Nothing -> DL.empty
      joinCmds = case getAttr @LineJoin sty of
        Just lj ->
          DL.singleton (C2SetLineJoin (toCanvasLineJoin (getLineJoin lj)))
        Nothing -> DL.empty
      dashCmds = case getAttr @(Dashing Double) sty of
        Just dAttr ->
          let Dashing ds offs = getDashing dAttr
           in DL.singleton (C2SetLineDash ds offs)
        Nothing -> DL.empty
      (alpha', alphaCmds) = case getAttr @Opacity sty of
        Just opAttr ->
          let a = clampAlpha (st0.alpha * getOpacity opAttr)
           in (a, DL.singleton (C2SetGlobalAlpha a))
        Nothing -> (st0.alpha, DL.empty)
      fillRule' = case getAttr @FillRule sty of
        Just EvenOdd -> FillEvenOdd
        Just Winding -> FillNonZero
        Nothing -> st0.fillRule
      fontFamily' =
        maybe st0.fontFamily (T.pack . getFont) (getAttr @Font sty)
      fontSize' =
        maybe st0.fontSize getFontSize (getAttr @(FontSize Double) sty)
      fontWeight' =
        maybe
          st0.fontWeight
          (renderFontWeight . getFontWeight)
          (getAttr @FontWeight sty)
      fontSlant' =
        maybe
          st0.fontSlant
          (renderFontSlant . getFontSlant)
          (getAttr @FontSlant sty)
      fontChanged =
        fontFamily' /= st0.fontFamily
          || fontSize' /= st0.fontSize
          || fontWeight' /= st0.fontWeight
          || fontSlant' /= st0.fontSlant
      st1 =
        DrawState
          { hasFill = hasFill'
          , lineWidth = lw'
          , fillRule = fillRule'
          , fontFamily = fontFamily'
          , fontSize = fontSize'
          , fontWeight = fontWeight'
          , fontSlant = fontSlant'
          , alpha = alpha'
          }
      fontCmds =
        if fontChanged
          then DL.singleton (C2SetFont (buildCssFont st1))
          else DL.empty
      allCmds =
        fillCmds
          <> strokeColorCmds
          <> lwCmds
          <> capCmds
          <> joinCmds
          <> dashCmds
          <> alphaCmds
          <> fontCmds
   in (st1, allCmds)

instance Renderable (Path V2 Double) Canvas2D where
  render Canvas2D path = C2Render $ \st ->
    let trails = pathTrails path
     in if null trails
          then DL.empty
          else
            let traceTrail lt =
                  let segs = fixTrail lt
                      closed = isLoop (D.unLoc lt)
                      segCmds = case segs of
                        [] -> DL.empty
                        (firstSeg : _) ->
                          let Point sx sy = fixedStart firstSeg
                           in DL.singleton (C2MoveTo sx sy)
                                <> mconcat (map emitSeg segs)
                   in segCmds
                        <> if closed then DL.singleton C2ClosePath else DL.empty
                pathCmds =
                  DL.singleton C2BeginPath <> mconcat (map traceTrail trails)
                fillCmd =
                  if st.hasFill
                    then DL.singleton (C2Fill st.fillRule)
                    else DL.empty
                strokeCmd =
                  if st.lineWidth > 0 && not (nearZero st.lineWidth)
                    then DL.singleton C2Stroke
                    else DL.empty
             in pathCmds <> fillCmd <> strokeCmd

fixedStart :: FixedSegment V2 Double -> Point
fixedStart = \case
  FLinear p0 _ -> p0
  FCubic p0 _ _ _ -> p0

emitSeg :: FixedSegment V2 Double -> DList Canvas2DCmd
emitSeg = \case
  FLinear _ (Point x1 y1) -> DL.singleton (C2LineTo x1 y1)
  FCubic _ (Point cx1 cy1) (Point cx2 cy2) (Point x2 y2) ->
    DL.singleton (C2BezierCurveTo cx1 cy1 cx2 cy2 x2 y2)

instance Renderable (DText.Text Double) Canvas2D where
  render Canvas2D (DText.Text tr alignment str) = C2Render $ \st ->
    let (basis, V2 tx ty) = onBasis tr
        (a, b, c, d) = case basis of
          [V2 a0 b0, V2 c0 d0] -> (a0, b0, c0, d0)
          _ -> (1, 0, 0, 1)
        (tAlign, tBase) = case alignment of
          BaselineText -> (AlignLeft, BaseAlphabetic)
          BoxAlignedText h v ->
            ( if h < 0.25
                then AlignLeft
                else if h > 0.75 then AlignRight else AlignCenter
            , if v < 0.25
                then BaseBottom
                else if v > 0.75 then BaseTop else BaseMiddle
            )
     in DL.fromList
          [ C2Save
          , C2Transform a b c d tx ty
            -- Flip local Y so glyphs render upright inside the Y-up diagrams space.
          , C2Transform 1 0 0 (-1) 0 0
          , C2SetFont (buildCssFont st)
          , C2SetTextAlign tAlign
          , C2SetTextBaseline tBase
          , C2FillText (T.pack str) 0 0
          , C2Restore
          ]

--------------------------------------------------------------------------------
-- Rendering & Responsive HTML5 <canvas> Helpers
--------------------------------------------------------------------------------

-- | Compile a 'D.QDiagram' targeting 'Canvas2D' into a browser-independent
-- 'Canvas2DFrame' using 'SvgOptions' (@pinEnvelope@, logical @width@/@height@).
renderCanvas2D
  :: D.Monoid' m
  => SvgOptions
  -> D.QDiagram Canvas2D V2 Double m
  -> Canvas2DFrame
renderCanvas2D opts dia =
  let dia' =
        if opts.pinEnvelope
          then pinCanvas opts.width opts.height dia
          else dia
      c2Opts =
        Canvas2DOptions
          { size = D.mkSizeSpec2D (Just opts.width) (Just opts.height)
          , logicalWidth = opts.width
          , logicalHeight = opts.height
          , pinnedCanvas = opts.pinEnvelope
          }
   in renderDia Canvas2D c2Opts dia'

-- | Overlay @top@ commands on top of @base@ commands without re-running
-- @diagrams-lib@ on static layers.
overlayCanvasFrame :: Canvas2DFrame -> Canvas2DFrame -> Canvas2DFrame
overlayCanvasFrame base top =
  Canvas2DFrame
    { width = base.width
    , height = base.height
    , commands = base.commands <> top.commands
    }

-- | Build a lightweight Canvas 2D polyline overlay frame directly in top-left
-- logical coordinates (ideal for 60fps freehand dragging over a cached
-- @diagrams-lib@ base frame).
strokeCanvasFrame
  :: Double
  -> Double
  -> CanvasColor
  -> Double
  -> [Double]
  -> [Point]
  -> Canvas2DFrame
strokeCanvasFrame w h col lw dash pts =
  let cmds = case pts of
        (Point x0 y0 : rest@(_ : _)) ->
          [ C2Save
          , C2SetStrokeStyle col
          , C2SetLineWidth lw
          , C2SetLineCap CapRound
          , C2SetLineJoin JoinRound
          ]
            <> ([C2SetLineDash dash 0 | not (null dash)])
            <> [C2BeginPath, C2MoveTo x0 y0]
            <> [C2LineTo x y | Point x y <- rest]
            <> [C2Stroke, C2Restore]
        _ -> []
   in Canvas2DFrame{width = w, height = h, commands = cmds}

-- | Emit a responsive HTML5 @<canvas>@ element carrying a pre-compiled
-- 'Canvas2DFrame' (preserving exact aspect ratio across all 'SvgFit' modes).
canvasFrameHtml :: SvgOptions -> Canvas2DFrame -> Html ()
canvasFrameHtml opts frame =
  let cmdsJson = TE.decodeUtf8 (BSL.toStrict (Aeson.encode frame))
      styleVal =
        T.intercalate
          ";"
          ( [ "display:block"
            , "aspect-ratio:" <> fmtD opts.width <> "/" <> fmtD opts.height
            ]
              <> fitCanvasStyle opts.width opts.height opts.fit
              <> ( ["touch-action:none", "user-select:none"]
                     <> ["cursor:pointer" | opts.interactive]
                 )
          )
      baseAttrs =
        [ L.class_ opts.cssClass
        , makeAttributes "data-sn-canvas-2d" "1"
        , makeAttributes "data-sn-w" (fmtD opts.width)
        , makeAttributes "data-sn-h" (fmtD opts.height)
        , makeAttributes "data-sn-cmds" cmdsJson
        , L.style_ styleVal
        ]
      interAttrs =
        if opts.interactive
          then
            [ makeAttributes "data-sn-canvas" "1"
            , makeAttributes "data-sn-canvas-hover" "1"
            ]
          else []
      ariaAttrs = case opts.ariaLabel of
        Just lbl ->
          [ makeAttributes "role" "img"
          , makeAttributes "aria-label" lbl
          ]
        Nothing -> []
   in L.canvas_ (baseAttrs <> interAttrs <> ariaAttrs) mempty

-- | Compile a 'D.QDiagram' targeting 'Canvas2D' and emit a responsive HTML5
-- @<canvas>@ element via 'canvasFrameHtml'.
canvasDiagramHtml
  :: D.Monoid' m
  => SvgOptions
  -> D.QDiagram Canvas2D V2 Double m
  -> Html ()
canvasDiagramHtml opts = canvasFrameHtml opts . renderCanvas2D opts

fitCanvasStyle :: Double -> Double -> SvgFit -> [Text]
fitCanvasStyle w h = \case
  SvgFitWidth Nothing ->
    ["width:100%", "max-width:100%", "height:auto", "margin-inline:auto"]
  SvgFitWidth (Just maxH) ->
    let maxW = maxH * (w / max 1 h)
     in [ "width:100%"
        , "max-width:min(100%," <> fmtD maxW <> "px)"
        , "height:auto"
        , "max-height:" <> fmtD maxH <> "px"
        , "margin-inline:auto"
        ]
  SvgFitBox mMaxW mMaxH ->
    let effMaxW = case (mMaxW, mMaxH) of
          (Just mw, Just mh) -> Just (min mw (mh * (w / max 1 h)))
          (Just mw, Nothing) -> Just mw
          (Nothing, Just mh) -> Just (mh * (w / max 1 h))
          (Nothing, Nothing) -> Nothing
     in ["width:100%", "height:auto", "margin-inline:auto"]
          <> maybe
            ["max-width:100%"]
            (\mw -> ["max-width:min(100%," <> fmtD mw <> "px)"])
            effMaxW
          <> maybe [] (\mh -> ["max-height:" <> fmtD mh <> "px"]) mMaxH
  SvgFitNatural ->
    [ "width:" <> fmtD w <> "px"
    , "max-width:100%"
    , "height:auto"
    , "margin-inline:auto"
    ]

--------------------------------------------------------------------------------
-- First-Class QDiagram Hit-Testing Helpers
--------------------------------------------------------------------------------

-- | Attach a hit-test identifier to any 2D diagram using @diagrams-lib@'s
-- 'D.value'. Because @diagrams-core@ combines queries in painter's order
-- (@back <> front@), 'Last' keeps the front-most ('<>' left-most) diagram's
-- tag so visual z-order automatically matches hit-test priority.
tagHit
  :: Text
  -> D.QDiagram b V2 Double D.Any
  -> D.QDiagram b V2 Double (Last Text)
tagHit ident = D.value (Last (Just ident))

-- | Lift a non-interactive 2D diagram into the @Last Text@ query monoid with
-- no hit-test region.
noHit
  :: D.QDiagram b V2 Double D.Any
  -> D.QDiagram b V2 Double (Last Text)
noHit = D.value (Last Nothing)

-- | Sample a 'D.QDiagram' at top-left logical canvas coordinates (matching
-- 'Slidenotes.FRP.Types.WEPointerDown' / 'Slidenotes.FRP.Types.WEPointerHover'),
-- automatically flipping Y via 'canvasPoint' ('D.reflectY').
sampleCanvas :: Monoid m => D.QDiagram b V2 Double m -> Point -> m
sampleCanvas dia pt = D.sample dia (canvasPoint pt)

-- | Hit-test an 'InteractiveDiagram' (or any @Last Text@-tagged 'D.QDiagram')
-- at top-left logical canvas coordinates, returning the front-most hit tag.
hitTestCanvas :: D.QDiagram b V2 Double (Last Text) -> Point -> Maybe Text
hitTestCanvas dia = getLast . sampleCanvas dia

--------------------------------------------------------------------------------
-- Internal Helpers
--------------------------------------------------------------------------------

-- | Convert a @colour@ 'D.Colour' into a 0..255 sRGBA 'CanvasColor'.
colourToCanvasColor :: D.Colour Double -> CanvasColor
colourToCanvasColor = toCanvasColor . D.SomeColor

toCanvasColor :: D.SomeColor -> CanvasColor
toCanvasColor sc =
  let (r, g, b, a) = colorToSRGBA sc
      toByte v = max 0 (min 255 (round (v * 255) :: Int))
   in CanvasColor (toByte r) (toByte g) (toByte b) (clampAlpha a)

clampAlpha :: Double -> Double
clampAlpha = max 0 . min 1

toCanvasLineCap :: LineCap -> CanvasLineCap
toCanvasLineCap = \case
  LineCapButt -> CapButt
  LineCapRound -> CapRound
  LineCapSquare -> CapSquare

toCanvasLineJoin :: LineJoin -> CanvasLineJoin
toCanvasLineJoin = \case
  LineJoinMiter -> JoinMiter
  LineJoinRound -> JoinRound
  LineJoinBevel -> JoinBevel

renderFontWeight :: FontWeight -> Text
renderFontWeight = \case
  FontWeightNormal -> ""
  FontWeightBold -> "700"
  FontWeightBolder -> "800"
  FontWeightLighter -> "300"
  FontWeightThin -> "100"
  FontWeightUltraLight -> "200"
  FontWeightLight -> "300"
  FontWeightMedium -> "500"
  FontWeightSemiBold -> "600"
  FontWeightUltraBold -> "800"
  FontWeightHeavy -> "900"

renderFontSlant :: FontSlant -> Text
renderFontSlant = \case
  FontSlantNormal -> ""
  FontSlantItalic -> "italic"
  FontSlantOblique -> "oblique"

buildCssFont :: DrawState -> Text
buildCssFont st =
  T.unwords
    ( filter
        (not . T.null)
        [ st.fontSlant
        , st.fontWeight
        , fmtD st.fontSize <> "px"
        , st.fontFamily
        ]
    )

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")
