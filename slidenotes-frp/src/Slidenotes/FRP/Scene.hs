{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Declarative @diagrams@-inspired vector scene DSL that renders cleanly to
-- both crisp inline SVG ('renderSceneSvg') and HTML5 Canvas 2D command streams
-- ('sceneToCanvasOps'). Compiles purely on native GHC and GHC WebAssembly.
module Slidenotes.FRP.Scene
  ( Style (..)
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
  , renderSceneSvg
  , CanvasOp (..)
  , sceneToCanvasOps
  )
where

import Data.Aeson (ToJSON (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Numeric (showFFloat)

import Slidenotes.Core.Geometry (Point (..))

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
withStroke c =
  SceneStyled $ \s ->
    Style
      { stroke = Just c
      , strokeWidth = s.strokeWidth
      , fill = s.fill
      , opacity = s.opacity
      , dashArray = s.dashArray
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withFill :: Text -> Scene -> Scene
withFill c =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = s.strokeWidth
      , fill = Just c
      , opacity = s.opacity
      , dashArray = s.dashArray
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withStrokeWidth :: Double -> Scene -> Scene
withStrokeWidth w =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = w
      , fill = s.fill
      , opacity = s.opacity
      , dashArray = s.dashArray
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withOpacity :: Double -> Scene -> Scene
withOpacity o =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = s.strokeWidth
      , fill = s.fill
      , opacity = max 0 (min 1 o)
      , dashArray = s.dashArray
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withDash :: Text -> Scene -> Scene
withDash d =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = s.strokeWidth
      , fill = s.fill
      , opacity = s.opacity
      , dashArray = Just d
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withFontSize :: Double -> Scene -> Scene
withFontSize fs =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = s.strokeWidth
      , fill = s.fill
      , opacity = s.opacity
      , dashArray = s.dashArray
      , fontSize = fs
      , fontFamily = s.fontFamily
      , textAnchor = s.textAnchor
      }

withTextAnchor :: Text -> Scene -> Scene
withTextAnchor anchor =
  SceneStyled $ \s ->
    Style
      { stroke = s.stroke
      , strokeWidth = s.strokeWidth
      , fill = s.fill
      , opacity = s.opacity
      , dashArray = s.dashArray
      , fontSize = s.fontSize
      , fontFamily = s.fontFamily
      , textAnchor = anchor
      }

-- | Render a 'Scene' to a crisp, self-contained inline @\<svg\>@ element.
renderSceneSvg :: Double -> Double -> Scene -> Text
renderSceneSvg w h scene =
  "<svg class=\"sn-frp-svg\" viewBox=\"0 0 "
    <> fmtD w
    <> " "
    <> fmtD h
    <> "\" width=\"100%\" height=\"100%\" preserveAspectRatio=\"xMidYMid meet\">"
    <> "<defs><marker id=\"sn-frp-arrow\" viewBox=\"0 0 10 10\" refX=\"8.5\" refY=\"5\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto-start-reverse\">"
    <> "<path d=\"M 0 1.5 L 9 5 L 0 8.5 z\" fill=\"context-stroke\"/></marker></defs>"
    <> go defaultStyle scene
    <> "</svg>"
  where
    go :: Style -> Scene -> Text
    go _ SceneEmpty = ""
    go st (SceneGroup xs) = T.concat (map (go st) xs)
    go st (SceneTransform tr inner) =
      "<g transform=\"" <> escapeAttr tr <> "\">" <> go st inner <> "</g>"
    go st (SceneStyled f inner) = go (f st) inner
    go st (SceneCircle p r) =
      "<circle cx=\""
        <> fmtD p.x
        <> "\" cy=\""
        <> fmtD p.y
        <> "\" r=\""
        <> fmtD (max 0 r)
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (SceneEllipse p rx ry) =
      "<ellipse cx=\""
        <> fmtD p.x
        <> "\" cy=\""
        <> fmtD p.y
        <> "\" rx=\""
        <> fmtD (max 0 rx)
        <> "\" ry=\""
        <> fmtD (max 0 ry)
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (SceneRect p rw rh rx) =
      "<rect x=\""
        <> fmtD p.x
        <> "\" y=\""
        <> fmtD p.y
        <> "\" width=\""
        <> fmtD (max 0 rw)
        <> "\" height=\""
        <> fmtD (max 0 rh)
        <> "\""
        <> (if rx > 0 then " rx=\"" <> fmtD rx <> "\"" else "")
        <> styleAttrs st
        <> "/>"
    go st (SceneLine p0 p1) =
      "<line x1=\""
        <> fmtD p0.x
        <> "\" y1=\""
        <> fmtD p0.y
        <> "\" x2=\""
        <> fmtD p1.x
        <> "\" y2=\""
        <> fmtD p1.y
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (ScenePolyline pts) =
      "<polyline points=\""
        <> T.unwords [fmtD p.x <> "," <> fmtD p.y | p <- pts]
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (SceneQuad p0 c p1) =
      "<path d=\"M "
        <> fmtPt p0
        <> " Q "
        <> fmtPt c
        <> " "
        <> fmtPt p1
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (SceneCubic p0 c1 c2 p1) =
      "<path d=\"M "
        <> fmtPt p0
        <> " C "
        <> fmtPt c1
        <> " "
        <> fmtPt c2
        <> " "
        <> fmtPt p1
        <> "\""
        <> styleAttrs st
        <> "/>"
    go st (SceneArrow p0 p1) =
      "<line x1=\""
        <> fmtD p0.x
        <> "\" y1=\""
        <> fmtD p0.y
        <> "\" x2=\""
        <> fmtD p1.x
        <> "\" y2=\""
        <> fmtD p1.y
        <> "\" marker-end=\"url(#sn-frp-arrow)\""
        <> styleAttrs st
        <> "/>"
    go st (SceneText p txt) =
      let fillCol = case st.fill of
            Just f -> f
            Nothing -> maybe "currentColor" id st.stroke
       in "<text x=\""
            <> fmtD p.x
            <> "\" y=\""
            <> fmtD p.y
            <> "\" fill=\""
            <> escapeAttr fillCol
            <> "\" font-size=\""
            <> fmtD st.fontSize
            <> "\" font-family=\""
            <> escapeAttr st.fontFamily
            <> "\" text-anchor=\""
            <> escapeAttr st.textAnchor
            <> "\" dominant-baseline=\"middle\" opacity=\""
            <> fmtD st.opacity
            <> "\">"
            <> escapeXml txt
            <> "</text>"
    go st (ScenePath d) =
      "<path d=\"" <> escapeAttr d <> "\"" <> styleAttrs st <> "/>"

styleAttrs :: Style -> Text
styleAttrs st =
  let parts =
        catMaybes
          [ Just ("fill=\"" <> escapeAttr (maybe "none" id st.fill) <> "\"")
          , Just ("stroke=\"" <> escapeAttr (maybe "none" id st.stroke) <> "\"")
          , Just ("stroke-width=\"" <> fmtD st.strokeWidth <> "\"")
          , if st.opacity < 0.999 then Just ("opacity=\"" <> fmtD st.opacity <> "\"") else Nothing
          , fmap (\d -> "stroke-dasharray=\"" <> escapeAttr d <> "\"") st.dashArray
          ]
   in " " <> T.unwords parts

-- | Low-level Canvas 2D command emitted by 'sceneToCanvasOps' for @Miso.Canvas@.
data CanvasOp
  = OpCircle !Point !Double !Style
  | OpRect !Point !Double !Double !Double !Style
  | OpLine !Point !Point !Bool !Style
  | OpPolyline ![Point] !Style
  | OpText !Point !Text !Style
  deriving stock (Show, Eq, Generic)

instance ToJSON Style where
  toJSON s =
    Aeson.object
      [ "stroke" .= s.stroke
      , "strokeWidth" .= s.strokeWidth
      , "fill" .= s.fill
      , "opacity" .= s.opacity
      , "dashArray" .= s.dashArray
      , "fontSize" .= s.fontSize
      , "fontFamily" .= s.fontFamily
      , "textAnchor" .= s.textAnchor
      ]

instance ToJSON CanvasOp where
  toJSON = \case
    OpCircle p r s ->
      Aeson.object
        ["op" .= ("circle" :: Text), "p" .= p, "r" .= r, "style" .= s]
    OpRect p w h rx s ->
      Aeson.object
        [ "op" .= ("rect" :: Text)
        , "p" .= p
        , "w" .= w
        , "h" .= h
        , "rx" .= rx
        , "style" .= s
        ]
    OpLine p0 p1 isArr s ->
      Aeson.object
        [ "op" .= ("line" :: Text)
        , "p0" .= p0
        , "p1" .= p1
        , "arrow" .= isArr
        , "style" .= s
        ]
    OpPolyline pts s ->
      Aeson.object ["op" .= ("polyline" :: Text), "pts" .= pts, "style" .= s]
    OpText p txt s ->
      Aeson.object
        ["op" .= ("text" :: Text), "p" .= p, "text" .= txt, "style" .= s]

-- | Flatten a 'Scene' into Canvas 2D draw operations for @Miso.Canvas@ rendering.
sceneToCanvasOps :: Scene -> [CanvasOp]
sceneToCanvasOps = go defaultStyle
  where
    go _ SceneEmpty = []
    go st (SceneGroup xs) = concatMap (go st) xs
    go st (SceneTransform _ inner) = go st inner
    go st (SceneStyled f inner) = go (f st) inner
    go st (SceneCircle p r) = [OpCircle p r st]
    go st (SceneEllipse p rx _) = [OpCircle p rx st]
    go st (SceneRect p w h rx) = [OpRect p w h rx st]
    go st (SceneLine p0 p1) = [OpLine p0 p1 False st]
    go st (ScenePolyline pts) = [OpPolyline pts st]
    go st (SceneQuad p0 c p1) = [OpPolyline [p0, c, p1] st]
    go st (SceneCubic p0 c1 c2 p1) = [OpPolyline [p0, c1, c2, p1] st]
    go st (SceneArrow p0 p1) = [OpLine p0 p1 True st]
    go st (SceneText p txt) = [OpText p txt st]
    go _ (ScenePath _) = []

fmtPt :: Point -> Text
fmtPt p = fmtD p.x <> " " <> fmtD p.y

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")

escapeXml :: Text -> Text
escapeXml =
  T.replace "&" "&amp;"
    . T.replace "<" "&lt;"
    . T.replace ">" "&gt;"

escapeAttr :: Text -> Text
escapeAttr = T.replace "\"" "&quot;" . escapeXml
