{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

-- | Declarative vector graphics and @diagrams-svg@ / @lucid2@ bridges for
-- @slidenotes-frp@. Supports both full @diagrams-lib@ ('Diagram' 'SVG')
-- drawings via 'renderDiagramSvg' / 'renderDiagramCanvas' and lightweight
-- 'Scene' primitives targeting typed @svg-builder@ ('Svg.Element') and HTML5
-- Canvas 2D command streams ('sceneToCanvasOps'). Compiles purely on native
-- GHC and GHC WebAssembly with zero raw HTML/SVG string concatenation.
module Slidenotes.FRP.Scene
  ( -- * Safe Responsive SVG Output Helpers
    SvgFit (..)
  , SvgOptions (..)
  , defaultSvgOptions
  , canvasSvgOptions
  , interactiveSvgOptions
  , renderDiagram
  , renderDiagramHtml
  , svgCanvasElement
  , svgCanvasHtml
  , svgArrowMarker
  , svgPointsAttr
  , renderScene

    -- * Top-Left Canvas Coordinates & Crisp Text for @diagrams-lib@
  , SlideDiagram
  , pinCanvas
  , canvasPt
  , canvasPoint
  , canvasVec
  , canvasMoveTo
  , canvasPolyline
  , polygonLoop
  , pointInPolygon
  , DPath.isInsideEvenOdd
  , DPath.isInsideWinding
  , DiagramArrowStyle (..)
  , defaultDiagramArrowStyle
  , diagramArrowBetween
  , diagramText
  , diagramAlignedText
  , parseCssColour

    -- * Low-Level @diagrams-svg@ & @lucid2@ Bridges
  , renderDiagramSvg
  , renderDiagramCanvas
  , renderDiagramText
  , renderHtml
  , svgToHtml

    -- * Lightweight Composable Scene DSL (SVG + Canvas 2D)
  , Style (..)
  , defaultStyle
  , Scene (..)
  , emptyScene
  , circle
  , ellipse
  , rect
  , roundedRect
  , line
  , polyline
  , quadBezier
  , cubicBezier
  , arrow
  , label
  , rawPath
  , translate
  , scale
  , rotate
  , withStyle
  , withStroke
  , withFill
  , withStrokeWidth
  , withOpacity
  , withDash
  , withFontSize
  , withTextAnchor
  , renderSceneElement
  , renderSceneSvg
  , CanvasOp (..)
  , sceneToCanvasOps
  )
where

import Data.Aeson (ToJSON (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Char (isHexDigit)
import Data.Colour (Colour)
import Data.Colour.SRGB (sRGB24, sRGB24read)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Diagrams.Backend.SVG (SVG (..))
import Diagrams.Backend.SVG qualified as DSVG
import Diagrams.Prelude (Diagram, (#))
import Diagrams.Prelude qualified as D
import Diagrams.TwoD.Path qualified as DPath
import Diagrams.TwoD.Text qualified as DText
import GHC.Generics (Generic)
import Graphics.Svg ((<<-))
import Graphics.Svg qualified as Svg
import Lucid (Html)
import Lucid qualified
import Numeric (showFFloat)

import Slidenotes.Core.Geometry (Point, pointToJSON, pattern Point)

--------------------------------------------------------------------------------
-- Safe Responsive SVG Output Helpers & diagrams-svg Bridge
--------------------------------------------------------------------------------

-- | Alias for a 2D vector diagram rendered by @diagrams-svg@.
type SlideDiagram = Diagram SVG

-- | Responsive sizing policy for an SVG diagram embedded inside a slide or
-- multi-column layout. Prevents accidental horizontal column overflow and
-- vertical bottom-edge clipping without hand-writing fragile CSS.
data SvgFit
  = -- | Fit container width (@max-width: 100%@), optionally capping rendered
    -- CSS height to @Just maxH@ px while preserving aspect ratio.
    SvgFitWidth !(Maybe Double)
  | -- | Fit inside an optional @(maxWidth, maxHeight)@ CSS pixel box while
    -- preserving aspect ratio and never exceeding container width.
    SvgFitBox !(Maybe Double) !(Maybe Double)
  | -- | Keep the logical pixel size, still capped at @max-width: 100%@ so it
    -- never overflows narrow multi-column grids.
    SvgFitNatural
  deriving stock (Show, Eq, Generic)

-- | Battery-included options for safe, responsive, viewBox-managed SVG output
-- from @diagrams-lib@, @svg-builder@, or 'Scene'.
data SvgOptions = SvgOptions
  { width :: !Double
    -- ^ Logical SVG coordinate width (@viewBox@ width).
  , height :: !Double
    -- ^ Logical SVG coordinate height (@viewBox@ height).
  , fit :: !SvgFit
    -- ^ Responsive sizing policy inside slides and multi-column grids.
  , interactive :: !Bool
    -- ^ When 'True', attaches @data-sn-canvas="1"@ and @touch-action:none@ so
    -- browser pointer events map 1:1 to logical @(0..width, 0..height)@ via
    -- @getScreenCTM().inverse()@.
  , pinEnvelope :: !Bool
    -- ^ When 'True', pins the @diagrams@ envelope strictly to
    -- @(0, 0)..(width, height)@ so @diagrams-svg@ emits exact
    -- @viewBox="0.0 0.0 width height"@ regardless of content bounds.
  , preserveAspectRatio :: !Text
    -- ^ SVG @preserveAspectRatio@ attribute (default @"xMidYMid meet"@).
  , cssClass :: !Text
    -- ^ CSS class(es) applied to the root @<svg>@ (default @"sn-frp-svg"@).
  , ariaLabel :: !(Maybe Text)
    -- ^ Optional accessible label (@role="img"@ + @aria-label@).
  , extraAttrs :: ![(Text, Text)]
    -- ^ Extra @(name, value)@ SVG attributes; managed @viewBox@/@width@/@height@
    -- are automatically filtered out and duplicate @class@/@style@ entries are
    -- cleanly merged with delimiters.
  }
  deriving stock (Show, Eq, Generic)

-- | Default responsive SVG options for auto-fitted diagrams of size @(w, h)@.
defaultSvgOptions :: Double -> Double -> SvgOptions
defaultSvgOptions w h =
  SvgOptions
    { width = w
    , height = h
    , fit = SvgFitWidth Nothing
    , interactive = False
    , pinEnvelope = False
    , preserveAspectRatio = "xMidYMid meet"
    , cssClass = "sn-frp-svg"
    , ariaLabel = Nothing
    , extraAttrs = []
    }

-- | Responsive SVG options locked to a fixed top-left @(0, 0)..(w, h)@ canvas
-- whose rendered height is capped at @h@ px by default so figures stay inside
-- the slide frame.
canvasSvgOptions :: Double -> Double -> SvgOptions
canvasSvgOptions w h =
  (defaultSvgOptions w h)
    { fit = SvgFitWidth (Just h)
    , pinEnvelope = True
    }

-- | Responsive SVG options for interactive pointer-draggable canvases locked to
-- @(0, 0)..(w, h)@ with @data-sn-canvas="1"@ and @touch-action:none@ enabled.
interactiveSvgOptions :: Double -> Double -> SvgOptions
interactiveSvgOptions w h =
  (canvasSvgOptions w h)
    { interactive = True
    }

-- | Convert top-left SVG screen coordinates @(x, y)@ into a @diagrams@ point
-- matching 'pinCanvas' / 'renderDiagramCanvas' (@y@ points downward).
canvasPt :: Double -> Double -> D.P2 Double
canvasPt x y = D.p2 (x, -y)

-- | Convert a top-left SVG canvas 'Point' into a @diagrams@ 'D.P2' point via
-- @diagrams-lib@'s 'D.reflectY'.
canvasPoint :: Point -> D.P2 Double
canvasPoint = D.reflectY

-- | Convert a top-left SVG screen displacement @(dx, dy)@ into a @diagrams@
-- vector (@dy > 0@ points downward).
canvasVec :: Double -> Double -> D.V2 Double
canvasVec dx dy = D.r2 (dx, -dy)

-- | Position any @diagrams@ 2D diagram, path, or trail at top-left canvas
-- coordinates @(x, y)@.
canvasMoveTo
  :: (D.V a ~ D.V2, D.N a ~ Double, D.HasOrigin a)
  => Double
  -> Double
  -> a
  -> a
canvasMoveTo x y = D.moveTo (canvasPt x y)

-- | Build a polyline through top-left SVG/Canvas coordinates @(x, y)@.
-- Safely returns 'mempty' when fewer than two points are provided.
canvasPolyline
  :: (D.V b ~ D.V2, D.N b ~ Double, D.Renderable (D.Path D.V2 Double) b)
  => [(Double, Double)]
  -> Diagram b
canvasPolyline pts
  | length pts < 2 = mempty
  | otherwise = D.fromVertices (map (uncurry canvasPt) pts)

-- | Build a closed @diagrams-lib@ polygon loop from 2D vertices, returning
-- 'Nothing' if fewer than three vertices are supplied.
polygonLoop :: [Point] -> Maybe (D.Located (D.Trail D.V2 Double))
polygonLoop pts@(p0 : _ : _ : _) =
  Just (D.wrapLoop (D.closeLine (D.lineFromVertices pts)) `D.at` p0)
polygonLoop _ = Nothing

-- | Test whether a 'Point' lies inside a polygon using @diagrams-lib@'s
-- 'DPath.isInsideEvenOdd'. Partially apply @pointInPolygon poly@ to reuse the
-- constructed loop across multiple queries.
pointInPolygon :: [Point] -> Point -> Bool
pointInPolygon pts = maybe (const False) DPath.isInsideEvenOdd (polygonLoop pts)

-- | Compact styling options for 'diagramArrowBetween', wrapping
-- @diagrams-lib@'s 'D.arrowBetween''.
data DiagramArrowStyle = DiagramArrowStyle
  { color :: !(Colour Double)
  , strokeWidth :: !Double
  , headLength :: !Double
  , headGap :: !Double
  , tailGap :: !Double
  , dashPattern :: ![Double]
  }
  deriving stock (Show, Eq)

-- | Default arrow styling for directed graphs in @diagrams-lib@.
defaultDiagramArrowStyle :: Colour Double -> DiagramArrowStyle
defaultDiagramArrowStyle col =
  DiagramArrowStyle
    { color = col
    , strokeWidth = 2.0
    , headLength = 9
    , headGap = 0
    , tailGap = 0
    , dashPattern = []
    }

-- | Draw a styled directed arrow between two @diagrams@ points using
-- @diagrams-lib@'s 'D.arrowBetween''. Works with both @SVG@ and @Canvas2D@.
diagramArrowBetween
  :: (D.V b ~ D.V2, D.N b ~ Double, D.Renderable (D.Path D.V2 Double) b)
  => DiagramArrowStyle
  -> D.P2 Double
  -> D.P2 Double
  -> Diagram b
diagramArrowBetween sty p0 p1 =
  let baseShaft = mempty # D.lc sty.color # D.lwL sty.strokeWidth
      shaftSty =
        if null sty.dashPattern
          then baseShaft
          else baseShaft # D.dashingL sty.dashPattern 0
      opts =
        D.with
          { D._headLength = D.local sty.headLength
          , D._headGap = D.local sty.headGap
          , D._tailGap = D.local sty.tailGap
          , D._shaftStyle = shaftSty
          , D._headStyle = mempty # D.fc sty.color # D.lc sty.color
          }
   in D.arrowBetween' opts p0 p1

-- | Crisp centered text for @diagrams-svg@ and @Canvas2D@ with stroke
-- explicitly disabled (@# D.lw D.none@) so glyphs never acquire an unwanted
-- black outline.
diagramText
  :: (D.V b ~ D.V2, D.N b ~ Double, D.Renderable (DText.Text Double) b)
  => Text
  -> Diagram b
diagramText t = D.text (T.unpack t) # D.lw D.none

-- | Crisp aligned text for @diagrams-svg@ and @Canvas2D@ with stroke
-- explicitly disabled.
diagramAlignedText
  :: (D.V b ~ D.V2, D.N b ~ Double, D.Renderable (DText.Text Double) b)
  => Double
  -> Double
  -> Text
  -> Diagram b
diagramAlignedText ax ay t = D.alignedText ax ay (T.unpack t) # D.lw D.none

-- | Lock a @diagrams@ diagram's envelope strictly to @(0, 0)..(w, h)@ in
-- top-left canvas coordinates so @viewBox@ and Canvas 2D coordinates match
-- pointer events 1:1. Works with any backend and any query monoid @m@.
pinCanvas
  :: D.Monoid' m
  => Double
  -> Double
  -> D.QDiagram b D.V2 Double m
  -> D.QDiagram b D.V2 Double m
pinCanvas w h dia =
  let frameBox :: D.Path D.V2 Double
      frameBox =
        D.rect w h
          # D.moveTo (D.p2 (w / 2, -(h / 2)))
   in D.withEnvelope frameBox dia

-- | Render a @diagrams-lib@ 'SlideDiagram' using safe, responsive 'SvgOptions'.
-- Automatically handles envelope pinning, single @viewBox@, aspect ratio,
-- responsive CSS containment, and interactive canvas attributes.
renderDiagram :: SvgOptions -> SlideDiagram -> Svg.Element
renderDiagram opts dia =
  let dia' =
        if opts.pinEnvelope
          then pinCanvas opts.width opts.height dia
          else dia
   in renderDiagramSvg opts.width opts.height (buildCommonSvgAttrs opts) dia'

-- | Render a 'SlideDiagram' directly into a @lucid2@ 'Html' fragment using
-- safe, responsive 'SvgOptions'.
renderDiagramHtml :: SvgOptions -> SlideDiagram -> Html ()
renderDiagramHtml opts = svgToHtml . renderDiagram opts

-- | Wrap an arbitrary @svg-builder@ body element in a responsive root @<svg>@
-- element using 'SvgOptions' (single @viewBox@, @preserveAspectRatio@,
-- responsive @max-width@/@max-height@ sizing, and optional interactive canvas
-- attributes). Ideal for custom @svg-builder@ graphs with @data-sn-hover@ nodes.
svgCanvasElement :: SvgOptions -> Svg.Element -> Svg.Element
svgCanvasElement opts body =
  Svg.svg11_ body
    `Svg.with` ( [ Svg.ViewBox_
                     <<- ("0 0 " <> fmtD opts.width <> " " <> fmtD opts.height)
                 , Svg.Width_ <<- fmtD opts.width
                 , Svg.Height_ <<- fmtD opts.height
                 ]
                   <> buildCommonSvgAttrs opts
               )

-- | Render an @svg-builder@ body directly into a @lucid2@ 'Html' fragment via
-- 'svgCanvasElement'.
svgCanvasHtml :: SvgOptions -> Svg.Element -> Html ()
svgCanvasHtml opts = svgToHtml . svgCanvasElement opts

-- | Build a typed @svg-builder@ arrowhead @<marker>@ element with id @markerId@
-- and fill @fillColor@ (e.g. @"context-stroke"@ or a theme color).
svgArrowMarker :: Text -> Text -> Svg.Element
svgArrowMarker markerId fillColor =
  Svg.marker_
    [ Svg.Id_ <<- markerId
    , Svg.ViewBox_ <<- "0 0 10 10"
    , Svg.RefX_ <<- "8.5"
    , Svg.RefY_ <<- "5"
    , Svg.MarkerWidth_ <<- "6.5"
    , Svg.MarkerHeight_ <<- "6.5"
    , Svg.Orient_ <<- "auto-start-reverse"
    ]
    ( Svg.path_
        [ Svg.D_ <<- "M 0 1.2 L 9.2 5 L 0 8.8 Z"
        , Svg.Fill_ <<- fillColor
        ]
        :: Svg.Element
    )

-- | Format a list of 'Point's into an SVG @points@ attribute value
-- (@"x1,y1 x2,y2 ..."@).
svgPointsAttr :: [Point] -> Text
svgPointsAttr pts =
  T.intercalate " " [fmtD px <> "," <> fmtD py | Point px py <- pts]

-- | Render a @diagrams-lib@ 'SlideDiagram' to a typed @svg-builder@
-- 'Svg.Element' fitted to @(width, height)@. Managed @viewBox@/@width@/@height@
-- attributes are automatically stripped from @attrs@ so @svg-builder@ can never
-- concatenate duplicate attributes into an invalid @viewBox@.
renderDiagramSvg
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Svg.Element
renderDiagramSvg w h attrs dia =
  let safeAttrs = ensurePreserveAspectRatio (sanitizeDiagramAttrs attrs)
      opts =
        DSVG.SVGOptions
          { DSVG._size = D.mkSizeSpec2D (Just w) (Just h)
          , DSVG._svgDefinitions = Nothing
          , DSVG._idPrefix = ""
          , DSVG._svgAttributes = safeAttrs
          , DSVG._generateDoctype = False
          }
   in D.renderDia SVG opts dia

-- | Render a @diagrams-lib@ 'SlideDiagram' locked to a fixed @(0, 0) .. (w, h)@
-- logical viewBox where 'canvasPt' @(x, y)@ maps 1:1 to browser SVG coordinate
-- @(x, y)@. Ideal for interactive pointer canvases.
renderDiagramCanvas
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Svg.Element
renderDiagramCanvas w h attrs dia =
  renderDiagramSvg w h attrs (pinCanvas w h dia)

-- | Render a @diagrams-lib@ 'SlideDiagram' to strict 'Text'.
renderDiagramText
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Text
renderDiagramText w h attrs =
  TL.toStrict . Svg.renderText . renderDiagramSvg w h attrs

buildCommonSvgAttrs :: SvgOptions -> [Svg.Attribute]
buildCommonSvgAttrs opts =
  let basePairs :: [(Text, Text)]
      basePairs =
        catMaybes
          [ if T.null opts.preserveAspectRatio
              then Nothing
              else Just ("preserveAspectRatio", opts.preserveAspectRatio)
          , if T.null opts.cssClass
              then Nothing
              else Just ("class", opts.cssClass)
          , Just ("style", svgFitStyle opts.fit opts.interactive)
          , if opts.interactive
              then Just ("data-sn-canvas", "1")
              else Nothing
          , fmap (const ("role", "img")) opts.ariaLabel
          , fmap ("aria-label",) opts.ariaLabel
          ]
      filtered =
        [ (k, v)
        | (k, v) <- basePairs <> opts.extraAttrs
        , not (isManagedSvgAttr (T.toLower (T.strip k)))
        ]
      classes =
        [ T.strip v
        | (k, v) <- filtered
        , T.toLower (T.strip k) == "class"
        , not (T.null (T.strip v))
        ]
      styles =
        [ T.dropWhileEnd (== ';') (T.strip v)
        | (k, v) <- filtered
        , T.toLower (T.strip k) == "style"
        , not (T.null (T.strip v))
        ]
      others =
        dedupLastByKey
          [ (T.strip k, v)
          | (k, v) <- filtered
          , let lk = T.toLower (T.strip k)
          , lk /= "class" && lk /= "style"
          ]
   in [Svg.makeAttribute k v | (k, v) <- others]
        <> [Svg.Class_ <<- T.unwords classes | not (null classes)]
        <> [ Svg.Style_ <<- (T.intercalate ";" styles <> ";")
           | not (null styles)
           ]
  where
    dedupLastByKey :: [(Text, Text)] -> [(Text, Text)]
    dedupLastByKey = reverse . go [] . reverse
      where
        go _ [] = []
        go seen (pair@(k, _) : rest)
          | lk `elem` seen = go seen rest
          | otherwise = pair : go (lk : seen) rest
          where
            lk = T.toLower k

svgFitStyle :: SvgFit -> Bool -> Text
svgFitStyle fit interactiveFlag =
  let sizing = case fit of
        SvgFitWidth Nothing ->
          "display:block;width:100%;max-width:100%;height:auto;"
        SvgFitWidth (Just maxH) ->
          "display:block;width:auto;max-width:100%;max-height:"
            <> fmtD maxH
            <> "px;height:auto;margin:0 auto;"
        SvgFitBox mMaxW mMaxH ->
          "display:block;width:auto;max-width:"
            <> maybe "100%" (\mw -> "min(100%," <> fmtD mw <> "px)") mMaxW
            <> ";"
            <> maybe "" (\mh -> "max-height:" <> fmtD mh <> "px;") mMaxH
            <> "height:auto;margin:0 auto;"
        SvgFitNatural ->
          "display:block;max-width:100%;height:auto;margin:0 auto;"
      inter =
        if interactiveFlag
          then "touch-action:none;user-select:none;"
          else ""
   in sizing <> inter

isManagedSvgAttr :: Text -> Bool
isManagedSvgAttr k =
  k `elem` ["viewbox", "width", "height", "xmlns", "xmlns:xlink", "version"]

-- | Extract the lowercased attribute name of a typed @svg-builder@ attribute
-- without touching or re-escaping its value.
svgAttrName :: Svg.Attribute -> Maybe Text
svgAttrName attr =
  case T.stripPrefix "<g " (TL.toStrict (Svg.renderText (Svg.g_ [attr] mempty))) of
    Just rest ->
      let (k, eqRest) = T.breakOn "=" rest
       in if T.null eqRest then Nothing else Just (T.toLower (T.strip k))
    Nothing -> Nothing

-- | Strip root SVG attributes managed by @diagrams-svg@ (preventing
-- @svg-builder@ from concatenating duplicate @viewBox@/@width@/@height@) and
-- deduplicate conflicting attribute names (last value wins).
sanitizeDiagramAttrs :: [Svg.Attribute] -> [Svg.Attribute]
sanitizeDiagramAttrs =
  reverse
    . go []
    . reverse
    . filter (maybe True (not . isManagedSvgAttr) . svgAttrName)
  where
    go _ [] = []
    go seen (a : rest) = case svgAttrName a of
      Just k
        | k `elem` seen && k /= "class" && k /= "style" -> go seen rest
        | otherwise -> a : go (k : seen) rest
      Nothing -> a : go seen rest

ensurePreserveAspectRatio :: [Svg.Attribute] -> [Svg.Attribute]
ensurePreserveAspectRatio attrs
  | any ((== Just "preserveaspectratio") . svgAttrName) attrs = attrs
  | otherwise = (Svg.PreserveAspectRatio_ <<- "xMidYMid meet") : attrs

-- | Parse a CSS hex color (@#rrggbb@ or @#rgb@) into a @colour@ 'Colour',
-- falling back to a neutral slate color on CSS custom properties or @rgba(...)@.
parseCssColour :: Text -> Colour Double
parseCssColour raw =
  let s = T.strip raw
   in case T.stripPrefix "#" s of
        Just hex
          | T.length hex == 6 && T.all isHexDigit hex ->
              sRGB24read (T.unpack s)
          | T.length hex == 3 && T.all isHexDigit hex ->
              let expanded = T.concatMap (\c -> T.pack [c, c]) hex
               in sRGB24read ('#' : T.unpack expanded)
        _ -> sRGB24 0x47 0x55 0x69

--------------------------------------------------------------------------------
-- Lucid2 HTML & Typed SVG Helpers
--------------------------------------------------------------------------------

-- | Render a @lucid2@ 'Html' document fragment to strict 'Text'.
renderHtml :: Html () -> Text
renderHtml = TL.toStrict . Lucid.renderText

-- | Embed a typed @svg-builder@ 'Svg.Element' inside a @lucid2@ 'Html' tree.
svgToHtml :: Svg.Element -> Html ()
svgToHtml = Lucid.toHtmlRaw . Svg.renderText

--------------------------------------------------------------------------------
-- Lightweight Composable Scene DSL (svg-builder + Canvas 2D)
--------------------------------------------------------------------------------

-- | Stroke, fill, and typography attributes for vector primitives.
data Style = Style
  { stroke :: !(Maybe Text)
  , strokeWidth :: !Double
  , fill :: !(Maybe Text)
  , opacity :: !Double
  , dashArray :: !(Maybe Text)
  , fontSize :: !Double
  , fontFamily :: !Text
  , textAnchor :: !Text
  }
  deriving stock (Show, Eq, Generic)

-- | Default vector style (2px solid stroke, no fill).
defaultStyle :: Style
defaultStyle =
  Style
    { stroke = Just "currentColor"
    , strokeWidth = 2
    , fill = Nothing
    , opacity = 1
    , dashArray = Nothing
    , fontSize = 16
    , fontFamily = "var(--sn-font-sans, sans-serif)"
    , textAnchor = "middle"
    }

-- | Composable vector scene tree ('Semigroup' / 'Monoid' overlay composition).
data Scene
  = SceneEmpty
  | SceneGroup ![Scene]
  | SceneTransform !Text !Scene
  | SceneStyled !(Style -> Style) !Scene
  | SceneCircle !Point !Double
  | SceneEllipse !Point !Double !Double
  | SceneRect !Point !Double !Double !Double
  | SceneLine !Point !Point
  | ScenePolyline ![Point]
  | SceneQuad !Point !Point !Point
  | SceneCubic !Point !Point !Point !Point
  | SceneArrow !Point !Point
  | SceneText !Point !Text
  | ScenePath !Text

instance Semigroup Scene where
  SceneEmpty <> b = b
  a <> SceneEmpty = a
  SceneGroup xs <> SceneGroup ys = SceneGroup (xs <> ys)
  SceneGroup xs <> b = SceneGroup (xs <> [b])
  a <> SceneGroup ys = SceneGroup (a : ys)
  a <> b = SceneGroup [a, b]

instance Monoid Scene where
  mempty = SceneEmpty

emptyScene :: Scene
emptyScene = SceneEmpty

circle :: Point -> Double -> Scene
circle = SceneCircle

ellipse :: Point -> Double -> Double -> Scene
ellipse = SceneEllipse

rect :: Point -> Double -> Double -> Scene
rect p w h = SceneRect p w h 0

roundedRect :: Point -> Double -> Double -> Double -> Scene
roundedRect = SceneRect

line :: Point -> Point -> Scene
line = SceneLine

polyline :: [Point] -> Scene
polyline = ScenePolyline

quadBezier :: Point -> Point -> Point -> Scene
quadBezier = SceneQuad

cubicBezier :: Point -> Point -> Point -> Point -> Scene
cubicBezier = SceneCubic

arrow :: Point -> Point -> Scene
arrow = SceneArrow

label :: Point -> Text -> Scene
label = SceneText

rawPath :: Text -> Scene
rawPath = ScenePath

translate :: Double -> Double -> Scene -> Scene
translate dx dy =
  SceneTransform ("translate(" <> fmtD dx <> " " <> fmtD dy <> ")")

scale :: Double -> Double -> Scene -> Scene
scale sx sy =
  SceneTransform ("scale(" <> fmtD sx <> " " <> fmtD sy <> ")")

rotate :: Double -> Scene -> Scene
rotate deg =
  SceneTransform ("rotate(" <> fmtD deg <> ")")

withStyle :: (Style -> Style) -> Scene -> Scene
withStyle = SceneStyled

withStroke :: Text -> Scene -> Scene
withStroke c = SceneStyled (\s -> s{stroke = Just c})

withFill :: Text -> Scene -> Scene
withFill c = SceneStyled (\s -> s{fill = Just c})

withStrokeWidth :: Double -> Scene -> Scene
withStrokeWidth w = SceneStyled (\Style{..} -> Style{strokeWidth = w, ..})

withOpacity :: Double -> Scene -> Scene
withOpacity o = SceneStyled (\s -> s{opacity = max 0 (min 1 o)})

withDash :: Text -> Scene -> Scene
withDash d = SceneStyled (\s -> s{dashArray = Just d})

withFontSize :: Double -> Scene -> Scene
withFontSize fs = SceneStyled (\s -> s{fontSize = fs})

withTextAnchor :: Text -> Scene -> Scene
withTextAnchor anchor = SceneStyled (\s -> s{textAnchor = anchor})

-- | Render a 'Scene' to a typed @svg-builder@ 'Svg.Element' using 'SvgOptions'.
renderScene :: SvgOptions -> Scene -> Svg.Element
renderScene opts scene =
  svgCanvasElement opts (renderSceneBody scene)

-- | Render a 'Scene' to a typed @svg-builder@ 'Svg.Element'.
renderSceneElement :: Double -> Double -> Scene -> Svg.Element
renderSceneElement w h = renderScene (defaultSvgOptions w h)

renderSceneBody :: Scene -> Svg.Element
renderSceneBody scene = arrowDefs <> go defaultStyle scene
  where
    arrowDefs :: Svg.Element
    arrowDefs = Svg.defs_ [] (svgArrowMarker "sn-frp-arrow" "context-stroke")

    go :: Style -> Scene -> Svg.Element
    go _ SceneEmpty = mempty
    go st (SceneGroup xs) = mconcat (map (go st) xs)
    go st (SceneTransform tr inner) =
      Svg.g_ [Svg.Transform_ <<- tr] (go st inner)
    go st (SceneStyled f inner) = go (f st) inner
    go st (SceneCircle (Point cx cy) r) =
      Svg.circle_
        ( [ Svg.Cx_ <<- fmtD cx
          , Svg.Cy_ <<- fmtD cy
          , Svg.R_ <<- fmtD r
          ]
            <> svgStyleAttrs st
        )
    go st (SceneEllipse (Point cx cy) rx ry) =
      Svg.ellipse_
        ( [ Svg.Cx_ <<- fmtD cx
          , Svg.Cy_ <<- fmtD cy
          , Svg.Rx_ <<- fmtD rx
          , Svg.Ry_ <<- fmtD ry
          ]
            <> svgStyleAttrs st
        )
    go st (SceneRect (Point px py) rw rh rx) =
      Svg.rect_
        ( [ Svg.X_ <<- fmtD px
          , Svg.Y_ <<- fmtD py
          , Svg.Width_ <<- fmtD rw
          , Svg.Height_ <<- fmtD rh
          ]
            <> ([Svg.Rx_ <<- fmtD rx | rx > 0])
            <> svgStyleAttrs st
        )
    go st (SceneLine (Point ax ay) (Point bx by)) =
      Svg.line_
        ( [ Svg.X1_ <<- fmtD ax
          , Svg.Y1_ <<- fmtD ay
          , Svg.X2_ <<- fmtD bx
          , Svg.Y2_ <<- fmtD by
          ]
            <> svgStyleAttrs st
        )
    go st (ScenePolyline pts) =
      Svg.polyline_
        ([Svg.Points_ <<- svgPointsAttr pts] <> svgStyleAttrs st)
    go st (SceneQuad p0 p1 p2) =
      Svg.path_
        ( [ Svg.D_
              <<- ( "M "
                      <> fmtPt p0
                      <> " Q "
                      <> fmtPt p1
                      <> " "
                      <> fmtPt p2
                  )
          ]
            <> svgStyleAttrs st
        )
    go st (SceneCubic p0 p1 p2 p3) =
      Svg.path_
        ( [ Svg.D_
              <<- ( "M "
                      <> fmtPt p0
                      <> " C "
                      <> fmtPt p1
                      <> " "
                      <> fmtPt p2
                      <> " "
                      <> fmtPt p3
                  )
          ]
            <> svgStyleAttrs st
        )
    go st (SceneArrow (Point ax ay) (Point bx by)) =
      Svg.line_
        ( [ Svg.X1_ <<- fmtD ax
          , Svg.Y1_ <<- fmtD ay
          , Svg.X2_ <<- fmtD bx
          , Svg.Y2_ <<- fmtD by
          , Svg.Marker_end_ <<- "url(#sn-frp-arrow)"
          ]
            <> svgStyleAttrs st
        )
    go st (SceneText (Point px py) txt) =
      Svg.text_
        [ Svg.X_ <<- fmtD px
        , Svg.Y_ <<- fmtD py
        , Svg.Fill_ <<- maybe "currentColor" id (st.fill `orElse` st.stroke)
        , Svg.Font_size_ <<- fmtD st.fontSize
        , Svg.Font_family_ <<- st.fontFamily
        , Svg.Text_anchor_ <<- st.textAnchor
        , Svg.Dominant_baseline_ <<- "central"
        , Svg.Opacity_ <<- fmtD st.opacity
        ]
        (Svg.toElement txt)
    go st (ScenePath dAttr) =
      Svg.path_ ([Svg.D_ <<- dAttr] <> svgStyleAttrs st)

    svgStyleAttrs :: Style -> [Svg.Attribute]
    svgStyleAttrs st =
      catMaybes
        [ Just (Svg.Fill_ <<- maybe "none" id st.fill)
        , fmap (Svg.Stroke_ <<-) st.stroke
        , Just (Svg.Stroke_width_ <<- fmtD st.strokeWidth)
        , if st.opacity < 0.999
            then Just (Svg.Opacity_ <<- fmtD st.opacity)
            else Nothing
        , fmap (Svg.Stroke_dasharray_ <<-) st.dashArray
        ]

-- | Render a 'Scene' to strict inline SVG 'Text' via @svg-builder@.
renderSceneSvg :: Double -> Double -> Scene -> Text
renderSceneSvg w h = TL.toStrict . Svg.renderText . renderSceneElement w h

-- | Portable HTML5 Canvas 2D drawing operation for JSFFI / @Miso.Canvas@.
data CanvasOp
  = OpClear !Double !Double
  | OpCircle !Point !Double !Style
  | OpEllipse !Point !Double !Double !Style
  | OpRect !Point !Double !Double !Double !Style
  | OpLine !Point !Point !Style
  | OpPolyline ![Point] !Style
  | OpQuad !Point !Point !Point !Style
  | OpCubic !Point !Point !Point !Point !Style
  | OpText !Point !Text !Style
  deriving stock (Show, Eq, Generic)

instance ToJSON CanvasOp where
  toJSON = \case
    OpClear w h -> Aeson.object ["op" .= ("clear" :: Text), "w" .= w, "h" .= h]
    OpCircle c r st ->
      Aeson.object
        [ "op" .= ("circle" :: Text)
        , "c" .= pointToJSON c
        , "r" .= r
        , "style" .= styleJson st
        ]
    OpEllipse c rx ry st ->
      Aeson.object
        [ "op" .= ("ellipse" :: Text)
        , "c" .= pointToJSON c
        , "rx" .= rx
        , "ry" .= ry
        , "style" .= styleJson st
        ]
    OpRect p w h rx st ->
      Aeson.object
        [ "op" .= ("rect" :: Text)
        , "p" .= pointToJSON p
        , "w" .= w
        , "h" .= h
        , "rx" .= rx
        , "style" .= styleJson st
        ]
    OpLine a b st ->
      Aeson.object
        [ "op" .= ("line" :: Text)
        , "a" .= pointToJSON a
        , "b" .= pointToJSON b
        , "style" .= styleJson st
        ]
    OpPolyline pts st ->
      Aeson.object
        [ "op" .= ("polyline" :: Text)
        , "pts" .= map pointToJSON pts
        , "style" .= styleJson st
        ]
    OpQuad p0 p1 p2 st ->
      Aeson.object
        [ "op" .= ("quad" :: Text)
        , "p0" .= pointToJSON p0
        , "p1" .= pointToJSON p1
        , "p2" .= pointToJSON p2
        , "style" .= styleJson st
        ]
    OpCubic p0 p1 p2 p3 st ->
      Aeson.object
        [ "op" .= ("cubic" :: Text)
        , "p0" .= pointToJSON p0
        , "p1" .= pointToJSON p1
        , "p2" .= pointToJSON p2
        , "p3" .= pointToJSON p3
        , "style" .= styleJson st
        ]
    OpText p txt st ->
      Aeson.object
        [ "op" .= ("text" :: Text)
        , "p" .= pointToJSON p
        , "text" .= txt
        , "style" .= styleJson st
        ]
    where
      styleJson st =
        Aeson.object
          [ "stroke" .= st.stroke
          , "strokeWidth" .= st.strokeWidth
          , "fill" .= st.fill
          , "opacity" .= st.opacity
          , "dash" .= st.dashArray
          , "fontSize" .= st.fontSize
          , "textAnchor" .= st.textAnchor
          ]

-- | Compile a 'Scene' into a flat list of HTML5 Canvas 2D operations.
sceneToCanvasOps :: Scene -> [CanvasOp]
sceneToCanvasOps = go defaultStyle
  where
    go _ SceneEmpty = []
    go st (SceneGroup xs) = concatMap (go st) xs
    go st (SceneTransform _ inner) = go st inner
    go st (SceneStyled f inner) = go (f st) inner
    go st (SceneCircle c r) = [OpCircle c r st]
    go st (SceneEllipse c rx ry) = [OpEllipse c rx ry st]
    go st (SceneRect p w h rx) = [OpRect p w h rx st]
    go st (SceneLine a b) = [OpLine a b st]
    go st (ScenePolyline pts) = [OpPolyline pts st]
    go st (SceneQuad p0 p1 p2) = [OpQuad p0 p1 p2 st]
    go st (SceneCubic p0 p1 p2 p3) = [OpCubic p0 p1 p2 p3 st]
    go st (SceneArrow a b) = [OpLine a b st]
    go st (SceneText p txt) = [OpText p txt st]
    go _ (ScenePath _) = []

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y

fmtPt :: Point -> Text
fmtPt (Point px py) = fmtD px <> " " <> fmtD py

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")
