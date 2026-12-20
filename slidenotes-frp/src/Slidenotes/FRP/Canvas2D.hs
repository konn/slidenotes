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
  , CanvasFillRule (..)
  , CanvasLineCap (..)
  , CanvasLineJoin (..)
  , CanvasTextAlign (..)
  , CanvasTextBaseline (..)
  , Canvas2DCmd (..)
  , Canvas2DFrame (..)
  , renderCanvas2D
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

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.DList (DList)
import Data.DList qualified as DL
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

instance ToJSON Canvas2DCmd

instance FromJSON Canvas2DCmd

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

-- | Emit a responsive HTML5 @<canvas>@ element carrying the compiled
-- 'Canvas2DFrame' commands for @Slidenotes.Runtime.Canvas@ (@Miso.Canvas@) to
-- paint in-place at native HiDPI resolution.
--
-- When @opts.interactive@ is 'True', attaches @data-sn-canvas="1"@ and
-- @data-sn-canvas-hover="1"@ so pointer clicks, drags, and hover coordinates
-- map 1:1 to logical @(0..width, 0..height)@ for 'hitTestCanvas'.
canvasDiagramHtml
  :: D.Monoid' m
  => SvgOptions
  -> D.QDiagram Canvas2D V2 Double m
  -> Html ()
canvasDiagramHtml opts dia =
  let frame = renderCanvas2D opts dia
      cmdsJson = TE.decodeUtf8 (BSL.toStrict (Aeson.encode frame))
      styleVal =
        T.intercalate
          ";"
          ( [ "display:block"
            , "aspect-ratio:" <> fmtD opts.width <> "/" <> fmtD opts.height
            ]
              <> fitCanvasStyle opts.fit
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

fitCanvasStyle :: SvgFit -> [Text]
fitCanvasStyle = \case
  SvgFitWidth Nothing -> ["width:100%", "max-width:100%", "height:auto"]
  SvgFitWidth (Just maxH) ->
    [ "width:100%"
    , "max-width:100%"
    , "height:auto"
    , "max-height:" <> fmtD maxH <> "px"
    ]
  SvgFitBox mMaxW mMaxH ->
    ["width:100%", "height:auto"]
      <> maybe
        ["max-width:100%"]
        (\mw -> ["max-width:min(100%," <> fmtD mw <> "px)"])
        mMaxW
      <> maybe [] (\mh -> ["max-height:" <> fmtD mh <> "px"]) mMaxH
  SvgFitNatural -> ["max-width:100%", "height:auto"]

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
