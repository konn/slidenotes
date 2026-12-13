{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Declarative vector graphics and @diagrams-svg@ / @lucid2@ bridges for
-- @slidenotes-frp@. Supports both full @diagrams-lib@ ('Diagram' 'SVG')
-- drawings via 'renderDiagramSvg' / 'renderDiagramCanvas' and lightweight
-- 'Scene' primitives targeting typed @svg-builder@ ('Svg.Element') and HTML5
-- Canvas 2D command streams ('sceneToCanvasOps'). Compiles purely on native
-- GHC and GHC WebAssembly with zero raw HTML/SVG string concatenation.
module Slidenotes.FRP.Scene
  ( -- * Real @diagrams-lib@ / @diagrams-svg@ Bridge
    SlideDiagram
  , renderDiagramSvg
  , renderDiagramCanvas
  , renderDiagramText
  , parseCssColour

    -- * @lucid2@ HTML & Typed SVG Helpers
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
import GHC.Generics (Generic)
import Graphics.Svg ((<<-))
import Graphics.Svg qualified as Svg
import Lucid (Html)
import Lucid qualified
import Numeric (showFFloat)

import Slidenotes.Core.Geometry (Point (..))

--------------------------------------------------------------------------------
-- Real diagrams-lib / diagrams-svg Bridge
--------------------------------------------------------------------------------

-- | Alias for a 2D vector diagram rendered by @diagrams-svg@.
type SlideDiagram = Diagram SVG

-- | Render a @diagrams-lib@ 'SlideDiagram' to a typed @svg-builder@
-- 'Svg.Element' fitted to @(width, height)@.
renderDiagramSvg
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Svg.Element
renderDiagramSvg w h attrs dia =
  let opts =
        DSVG.SVGOptions
          { DSVG._size = D.mkSizeSpec2D (Just w) (Just h)
          , DSVG._svgDefinitions = Nothing
          , DSVG._idPrefix = ""
          , DSVG._svgAttributes = attrs
          , DSVG._generateDoctype = False
          }
   in D.renderDia SVG opts dia

-- | Render a @diagrams-lib@ 'SlideDiagram' locked to a fixed @(0, 0) .. (w, h)@
-- logical viewBox where @diagrams@ coordinate @p2 (x, -y)@ maps 1:1 to browser
-- SVG pixel coordinate @(x, y)@. Ideal for interactive pointer canvases.
renderDiagramCanvas
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Svg.Element
renderDiagramCanvas w h attrs dia =
  let frameBox :: SlideDiagram
      frameBox =
        D.rect w h
          # D.lw D.none
          # D.moveTo (D.p2 (w / 2, -(h / 2)))
      pinned :: SlideDiagram
      pinned = D.withEnvelope frameBox dia
      vbAttr =
        Svg.ViewBox_ <<- ("0 0 " <> fmtD w <> " " <> fmtD h)
   in renderDiagramSvg w h (vbAttr : attrs) pinned

-- | Render a @diagrams-lib@ 'SlideDiagram' to strict 'Text'.
renderDiagramText
  :: Double -> Double -> [Svg.Attribute] -> SlideDiagram -> Text
renderDiagramText w h attrs =
  TL.toStrict . Svg.renderText . renderDiagramSvg w h attrs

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
withStrokeWidth w = SceneStyled (\s -> s{strokeWidth = w})

withOpacity :: Double -> Scene -> Scene
withOpacity o = SceneStyled (\s -> s{opacity = max 0 (min 1 o)})

withDash :: Text -> Scene -> Scene
withDash d = SceneStyled (\s -> s{dashArray = Just d})

withFontSize :: Double -> Scene -> Scene
withFontSize fs = SceneStyled (\s -> s{fontSize = fs})

withTextAnchor :: Text -> Scene -> Scene
withTextAnchor anchor = SceneStyled (\s -> s{textAnchor = anchor})

-- | Render a 'Scene' to a typed @svg-builder@ 'Svg.Element'.
renderSceneElement :: Double -> Double -> Scene -> Svg.Element
renderSceneElement w h scene =
  Svg.svg11_ (arrowDefs <> go defaultStyle scene)
    `Svg.with` [ Svg.Class_ <<- "sn-frp-svg"
               , Svg.ViewBox_ <<- ("0 0 " <> fmtD w <> " " <> fmtD h)
               , Svg.Width_ <<- fmtD w
               , Svg.Height_ <<- fmtD h
               ]
  where
    arrowDefs :: Svg.Element
    arrowDefs =
      Svg.defs_
        []
        ( Svg.marker_
            [ Svg.Id_ <<- "sn-frp-arrow"
            , Svg.ViewBox_ <<- "0 0 10 10"
            , Svg.RefX_ <<- "8.5"
            , Svg.RefY_ <<- "5"
            , Svg.MarkerWidth_ <<- "7"
            , Svg.MarkerHeight_ <<- "7"
            , Svg.Orient_ <<- "auto-start-reverse"
            ]
            ( Svg.path_
                [ Svg.D_ <<- "M 0 1.5 L 9 5 L 0 8.5 z"
                , Svg.Fill_ <<- "context-stroke"
                ]
            )
        )

    go :: Style -> Scene -> Svg.Element
    go _ SceneEmpty = mempty
    go st (SceneGroup xs) = mconcat (map (go st) xs)
    go st (SceneTransform tr inner) =
      Svg.g_ [Svg.Transform_ <<- tr] (go st inner)
    go st (SceneStyled f inner) = go (f st) inner
    go st (SceneCircle c r) =
      Svg.circle_
        ( [ Svg.Cx_ <<- fmtD c.x
          , Svg.Cy_ <<- fmtD c.y
          , Svg.R_ <<- fmtD r
          ]
            <> svgStyleAttrs st
        )
    go st (SceneEllipse c rx ry) =
      Svg.ellipse_
        ( [ Svg.Cx_ <<- fmtD c.x
          , Svg.Cy_ <<- fmtD c.y
          , Svg.Rx_ <<- fmtD rx
          , Svg.Ry_ <<- fmtD ry
          ]
            <> svgStyleAttrs st
        )
    go st (SceneRect p rw rh rx) =
      Svg.rect_
        ( [ Svg.X_ <<- fmtD p.x
          , Svg.Y_ <<- fmtD p.y
          , Svg.Width_ <<- fmtD rw
          , Svg.Height_ <<- fmtD rh
          ]
            <> ([Svg.Rx_ <<- fmtD rx | rx > 0])
            <> svgStyleAttrs st
        )
    go st (SceneLine a b) =
      Svg.line_
        ( [ Svg.X1_ <<- fmtD a.x
          , Svg.Y1_ <<- fmtD a.y
          , Svg.X2_ <<- fmtD b.x
          , Svg.Y2_ <<- fmtD b.y
          ]
            <> svgStyleAttrs st
        )
    go st (ScenePolyline pts) =
      Svg.polyline_
        ( [ Svg.Points_
              <<- T.intercalate " " [fmtD p.x <> "," <> fmtD p.y | p <- pts]
          ]
            <> svgStyleAttrs st
        )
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
    go st (SceneArrow a b) =
      Svg.line_
        ( [ Svg.X1_ <<- fmtD a.x
          , Svg.Y1_ <<- fmtD a.y
          , Svg.X2_ <<- fmtD b.x
          , Svg.Y2_ <<- fmtD b.y
          , Svg.Marker_end_ <<- "url(#sn-frp-arrow)"
          ]
            <> svgStyleAttrs st
        )
    go st (SceneText p txt) =
      Svg.text_
        [ Svg.X_ <<- fmtD p.x
        , Svg.Y_ <<- fmtD p.y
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
        , "c" .= c
        , "r" .= r
        , "style" .= styleJson st
        ]
    OpEllipse c rx ry st ->
      Aeson.object
        [ "op" .= ("ellipse" :: Text)
        , "c" .= c
        , "rx" .= rx
        , "ry" .= ry
        , "style" .= styleJson st
        ]
    OpRect p w h rx st ->
      Aeson.object
        [ "op" .= ("rect" :: Text)
        , "p" .= p
        , "w" .= w
        , "h" .= h
        , "rx" .= rx
        , "style" .= styleJson st
        ]
    OpLine a b st ->
      Aeson.object
        ["op" .= ("line" :: Text), "a" .= a, "b" .= b, "style" .= styleJson st]
    OpPolyline pts st ->
      Aeson.object
        ["op" .= ("polyline" :: Text), "pts" .= pts, "style" .= styleJson st]
    OpQuad p0 p1 p2 st ->
      Aeson.object
        [ "op" .= ("quad" :: Text)
        , "p0" .= p0
        , "p1" .= p1
        , "p2" .= p2
        , "style" .= styleJson st
        ]
    OpCubic p0 p1 p2 p3 st ->
      Aeson.object
        [ "op" .= ("cubic" :: Text)
        , "p0" .= p0
        , "p1" .= p1
        , "p2" .= p2
        , "p3" .= p3
        , "style" .= styleJson st
        ]
    OpText p txt st ->
      Aeson.object
        [ "op" .= ("text" :: Text)
        , "p" .= p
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
fmtPt p = fmtD p.x <> " " <> fmtD p.y

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")
