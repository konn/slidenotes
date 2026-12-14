{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Pure logical-canvas geometry and TikZ-style anchor path computation shared
-- between the browser runtime (@slidenotes-runtime@) and FRP widgets
-- (@slidenotes-frp@). Built on top of @linear@ ('V2', 'Additive', 'Metric',
-- 'Epsilon') and re-exports its core 2D vector and distance operations.
module Slidenotes.Core.Geometry
  ( -- * 2D Points & Re-Exported @linear@ Primitives
    Point2 (.., Point)
  , Point
  , V2 (..)
  , perp
  , angle
  , Additive (..)
  , (*^)
  , (^*)
  , (^/)
  , negated
  , Metric (..)
  , normalize
  , Epsilon (..)

    -- * Rectangles & TikZ-Style Anchor Routing
  , Rect (..)
  , rectCenter
  , AnchorSide (..)
  , parseAnchorSide
  , AnchorRef (..)
  , parseAnchorRef
  , resolveAnchorPoint
  , ArrowHead (..)
  , parseArrowHead
  , ConnectorStyle (..)
  , parseConnectorStyle
  , ElbowMode (..)
  , parseElbowMode
  , ConnectorSpec (..)
  , ConnectorPath (..)
  , computeConnectorPath
  , RingShape (..)
  , parseRingShape
  , RingGeometry (..)
  , computeRingGeometry
  )
where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , withObject
  , (.:)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import GHC.Records (HasField (..))
import Linear.Epsilon (Epsilon (..))
import Linear.Metric (Metric (..), normalize)
import Linear.V2 (V2 (..), angle, perp)
import Linear.Vector (Additive (..), negated, (*^), (^*), (^/))
import Numeric (showFFloat)

-- | 2D vector / point backed by @linear@'s 'V2', with JSON object
-- @{"x": ..., "y": ...}@ encoding and @OverloadedRecordDot@ @.x@/@.y@ fields.
-- Inherits 'Additive', 'Metric' ('distance', 'norm', 'normalize', 'dot'),
-- and 'Epsilon' directly from 'V2'.
newtype Point2 a = Point2
  { unPoint2 :: V2 a
  }
  deriving stock (Show, Eq, Ord, Generic, Functor, Foldable, Traversable)
  deriving newtype
    ( Applicative
    , Additive
    , Metric
    , Epsilon
    , Num
    , Fractional
    , Floating
    )

-- | 2D point in logical slide-canvas coordinates (e.g. @1024x576@).
type Point = Point2 Double

-- | Bidirectional pattern synonym matching @Point x y@ / @Point{x, y}@ over 'V2'.
pattern Point :: a -> a -> Point2 a
pattern Point{x, y} = Point2 (V2 x y)

{-# COMPLETE Point #-}

instance HasField "x" (Point2 a) a where
  getField (Point2 (V2 px _)) = px

instance HasField "y" (Point2 a) a where
  getField (Point2 (V2 _ py)) = py

instance ToJSON a => ToJSON (Point2 a) where
  toJSON (Point2 (V2 px py)) = Aeson.object ["x" .= px, "y" .= py]

instance FromJSON a => FromJSON (Point2 a) where
  parseJSON = withObject "Point" $ \o ->
    Point <$> o .: "x" <*> o .: "y"

-- | Axis-aligned bounding rectangle in logical slide-canvas coordinates.
data Rect = Rect
  { x :: !Double
  , y :: !Double
  , w :: !Double
  , h :: !Double
  }
  deriving stock (Show, Eq, Ord, Generic)

instance ToJSON Rect where
  toJSON r = Aeson.object ["x" .= r.x, "y" .= r.y, "w" .= r.w, "h" .= r.h]

instance FromJSON Rect where
  parseJSON = withObject "Rect" $ \o ->
    Rect <$> o .: "x" <*> o .: "y" <*> o .: "w" <*> o .: "h"

-- | Center point of a 'Rect'.
rectCenter :: Rect -> Point
rectCenter r = Point{x = r.x + r.w / 2, y = r.y + r.h / 2}

-- | TikZ-inspired anchor compass position on a target element's bounding box.
data AnchorSide
  = AnchorAuto
  | AnchorCenter
  | AnchorNorth
  | AnchorSouth
  | AnchorEast
  | AnchorWest
  | AnchorNorthEast
  | AnchorNorthWest
  | AnchorSouthEast
  | AnchorSouthWest
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

-- | Parse an anchor side suffix such as @north@, @s@, @ne@, @bottom-left@.
parseAnchorSide :: Text -> Maybe AnchorSide
parseAnchorSide raw = case T.toLower (T.strip raw) of
  "auto" -> Just AnchorAuto
  "center" -> Just AnchorCenter
  "c" -> Just AnchorCenter
  "north" -> Just AnchorNorth
  "n" -> Just AnchorNorth
  "top" -> Just AnchorNorth
  "t" -> Just AnchorNorth
  "south" -> Just AnchorSouth
  "s" -> Just AnchorSouth
  "bottom" -> Just AnchorSouth
  "b" -> Just AnchorSouth
  "east" -> Just AnchorEast
  "e" -> Just AnchorEast
  "right" -> Just AnchorEast
  "r" -> Just AnchorEast
  "west" -> Just AnchorWest
  "w" -> Just AnchorWest
  "left" -> Just AnchorWest
  "l" -> Just AnchorWest
  "north-east" -> Just AnchorNorthEast
  "northeast" -> Just AnchorNorthEast
  "ne" -> Just AnchorNorthEast
  "tr" -> Just AnchorNorthEast
  "north-west" -> Just AnchorNorthWest
  "northwest" -> Just AnchorNorthWest
  "nw" -> Just AnchorNorthWest
  "tl" -> Just AnchorNorthWest
  "south-east" -> Just AnchorSouthEast
  "southeast" -> Just AnchorSouthEast
  "se" -> Just AnchorSouthEast
  "br" -> Just AnchorSouthEast
  "south-west" -> Just AnchorSouthWest
  "southwest" -> Just AnchorSouthWest
  "sw" -> Just AnchorSouthWest
  "bl" -> Just AnchorSouthWest
  _ -> Nothing

-- | Reference to a named DOM / KaTeX anchor plus an optional compass side, e.g.
-- @#lhs.south@ or @note.west@.
data AnchorRef = AnchorRef
  { target :: !Text
  , side :: !AnchorSide
  }
  deriving stock (Show, Eq, Ord, Generic)

-- | Parse @#id.side@, @#id:side@, or @id@ into an 'AnchorRef'.
parseAnchorRef :: Text -> Maybe AnchorRef
parseAnchorRef raw =
  let stripped = T.strip raw
      withoutHash = fromMaybeText stripped (T.stripPrefix "#" stripped)
   in if T.null withoutHash
        then Nothing
        else case splitLastSide "." withoutHash of
          Just ref -> Just ref
          Nothing ->
            case splitLastSide ":" withoutHash of
              Just ref -> Just ref
              Nothing -> Just AnchorRef{target = withoutHash, side = AnchorAuto}
  where
    fromMaybeText d Nothing = d
    fromMaybeText _ (Just v) = v

    splitLastSide sep txt =
      case T.breakOnEnd sep txt of
        ("", _) -> Nothing
        (prefixWithSep, suffix) ->
          let base = T.dropEnd (T.length sep) prefixWithSep
           in case parseAnchorSide suffix of
                Just side
                  | not (T.null base) -> Just AnchorRef{target = base, side}
                _ -> Nothing

-- | Resolve an anchor side on @src@ (using @peer@ when @side == AnchorAuto@),
-- padded outward by @pad@ logical pixels.
resolveAnchorPoint :: AnchorSide -> Double -> Rect -> Rect -> Point
resolveAnchorPoint side pad src peer =
  let effective = case side of
        AnchorAuto -> pickAutoSide src peer
        other -> other
      cx = src.x + src.w / 2
      cy = src.y + src.h / 2
      leftX = src.x - pad
      rightX = src.x + src.w + pad
      topY = src.y - pad
      botY = src.y + src.h + pad
   in case effective of
        AnchorAuto -> Point cx cy
        AnchorCenter -> Point cx cy
        AnchorNorth -> Point cx topY
        AnchorSouth -> Point cx botY
        AnchorEast -> Point rightX cy
        AnchorWest -> Point leftX cy
        AnchorNorthEast -> Point rightX topY
        AnchorNorthWest -> Point leftX topY
        AnchorSouthEast -> Point rightX botY
        AnchorSouthWest -> Point leftX botY

pickAutoSide :: Rect -> Rect -> AnchorSide
pickAutoSide src peer =
  let s = rectCenter src
      p = rectCenter peer
      dx = p.x - s.x
      dy = p.y - s.y
   in if abs dx >= abs dy
        then if dx >= 0 then AnchorEast else AnchorWest
        else if dy >= 0 then AnchorSouth else AnchorNorth

-- | Arrowhead placement along a connector path.
data ArrowHead
  = ArrowNone
  | ArrowEnd
  | ArrowStart
  | ArrowBoth
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

parseArrowHead :: Text -> ArrowHead
parseArrowHead raw = case T.toLower (T.strip raw) of
  "none" -> ArrowNone
  "false" -> ArrowNone
  "start" -> ArrowStart
  "both" -> ArrowBoth
  _ -> ArrowEnd

-- | Visual line style of a connector.
data ConnectorStyle
  = StyleSolid
  | StyleDashed
  | StyleDotted
  | StyleBrace
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

parseConnectorStyle :: Text -> ConnectorStyle
parseConnectorStyle raw = case T.toLower (T.strip raw) of
  "dashed" -> StyleDashed
  "dotted" -> StyleDotted
  "brace" -> StyleBrace
  _ -> StyleSolid

-- | Orthogonal elbow routing preference.
data ElbowMode
  = ElbowNone
  | ElbowHV
  | ElbowVH
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

parseElbowMode :: Text -> ElbowMode
parseElbowMode raw = case T.toLower (T.strip raw) of
  "hv" -> ElbowHV
  "vh" -> ElbowVH
  _ -> ElbowNone

-- | Declarative specification of a TikZ-style connector between two anchors.
data ConnectorSpec = ConnectorSpec
  { fromRef :: !AnchorRef
  , toRef :: !AnchorRef
  , bendDeg :: !Double
  , outAngleDeg :: !(Maybe Double)
  , inAngleDeg :: !(Maybe Double)
  , elbow :: !ElbowMode
  , arrow :: !ArrowHead
  , style :: !ConnectorStyle
  , pad :: !Double
  }
  deriving stock (Show, Eq, Generic)

-- | Computed SVG geometry for rendering a connector and its optional label.
data ConnectorPath = ConnectorPath
  { svgD :: !Text
  , start :: !Point
  , end :: !Point
  , labelPos :: !Point
  }
  deriving stock (Show, Eq, Generic)

-- | Compute the SVG path string (@d@) and midpoint label coordinate between two
-- measured anchor bounding boxes.
computeConnectorPath :: ConnectorSpec -> Rect -> Rect -> ConnectorPath
computeConnectorPath spec fromRect toRect =
  let p0 = resolveAnchorPoint spec.fromRef.side spec.pad fromRect toRect
      p1 = resolveAnchorPoint spec.toRef.side spec.pad toRect fromRect
   in case spec.style of
        StyleBrace -> bracePath p0 p1
        _ -> case spec.elbow of
          ElbowHV ->
            let corner = Point{x = p1.x, y = p0.y}
                d =
                  "M "
                    <> fmtPt p0
                    <> " L "
                    <> fmtPt corner
                    <> " L "
                    <> fmtPt p1
             in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = corner}
          ElbowVH ->
            let corner = Point{x = p0.x, y = p1.y}
                d =
                  "M "
                    <> fmtPt p0
                    <> " L "
                    <> fmtPt corner
                    <> " L "
                    <> fmtPt p1
             in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = corner}
          ElbowNone ->
            case (spec.outAngleDeg, spec.inAngleDeg) of
              (Just outDeg, Just inDeg) ->
                cubicAnglePath p0 p1 outDeg inDeg
              _
                | abs spec.bendDeg < 1e-6 ->
                    let mid =
                          Point{x = (p0.x + p1.x) / 2, y = (p0.y + p1.y) / 2}
                        d = "M " <> fmtPt p0 <> " L " <> fmtPt p1
                     in ConnectorPath
                          { svgD = d
                          , start = p0
                          , end = p1
                          , labelPos = mid
                          }
                | otherwise ->
                    quadraticBendPath p0 p1 spec.bendDeg

quadraticBendPath :: Point -> Point -> Double -> ConnectorPath
quadraticBendPath p0 p1 bendDeg =
  let v = p1 ^-^ p0
      len = norm v
      mid0 = 0.5 *^ (p0 ^+^ p1)
      -- Unit normal vector perpendicular to p0 -> p1
      n =
        if nearZero len
          then Point 0 (-1)
          else Point2 (perp (v.unPoint2 ^/ len))
      rad = bendDeg * pi / 180
      offset = len * 0.5 * tan (max (-1.2) (min 1.2 (rad * 0.5)))
      ctrl = mid0 ^+^ offset *^ n
      -- Quadratic Bezier midpoint at t = 0.5: 0.25*p0 + 0.5*ctrl + 0.25*p1
      mid = 0.25 *^ p0 ^+^ 0.5 *^ ctrl ^+^ 0.25 *^ p1
      d = "M " <> fmtPt p0 <> " Q " <> fmtPt ctrl <> " " <> fmtPt p1
   in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = mid}

cubicAnglePath :: Point -> Point -> Double -> Double -> ConnectorPath
cubicAnglePath p0 p1 outDeg inDeg =
  let d = max 24 (distance p0 p1 * 0.35)
      outRad = outDeg * pi / 180
      inRad = inDeg * pi / 180
      -- TikZ uses standard math angles (counter-clockwise from +x; SVG y is down)
      c1 = p0 ^+^ Point (d * cos outRad) (-(d * sin outRad))
      c2 = p1 ^+^ Point (d * cos inRad) (-(d * sin inRad))
      mid = 0.125 *^ p0 ^+^ 0.375 *^ c1 ^+^ 0.375 *^ c2 ^+^ 0.125 *^ p1
      svgStr =
        "M "
          <> fmtPt p0
          <> " C "
          <> fmtPt c1
          <> " "
          <> fmtPt c2
          <> " "
          <> fmtPt p1
   in ConnectorPath{svgD = svgStr, start = p0, end = p1, labelPos = mid}

bracePath :: Point -> Point -> ConnectorPath
bracePath p0 p1 =
  let v = p1 ^-^ p0
      len = max 1 (norm v)
      n = Point2 (perp (v.unPoint2 ^/ len))
      amp = min 18 (max 8 (len * 0.08))
      q1 = p0 ^+^ 0.25 *^ v ^+^ amp *^ n
      tip = p0 ^+^ 0.5 *^ v ^+^ (amp * 1.9) *^ n
      q3 = p0 ^+^ 0.75 *^ v ^+^ amp *^ n
      d =
        "M "
          <> fmtPt p0
          <> " Q "
          <> fmtPt q1
          <> " "
          <> fmtPt tip
          <> " Q "
          <> fmtPt q3
          <> " "
          <> fmtPt p1
   in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = tip}

-- | Shape for an anchor highlight ring (@.ring@).
data RingShape
  = RingEllipse
  | RingRect
  | RingUnderline
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

parseRingShape :: Text -> RingShape
parseRingShape raw = case T.toLower (T.strip raw) of
  "rect" -> RingRect
  "rounded" -> RingRect
  "round" -> RingRect
  "box" -> RingRect
  "underline" -> RingUnderline
  _ -> RingEllipse

-- | Padded SVG geometry around an anchor target.
data RingGeometry = RingGeometry
  { bounds :: !Rect
  , shape :: !RingShape
  , svgD :: !Text
  }
  deriving stock (Show, Eq, Generic)

-- | Compute padded SVG path geometry for highlighting a target bounding box.
computeRingGeometry :: RingShape -> Double -> Rect -> RingGeometry
computeRingGeometry shape pad r =
  let p = max 0 pad
      b = Rect{x = r.x - p, y = r.y - p, w = r.w + 2 * p, h = r.h + 2 * p}
      d = case shape of
        RingUnderline ->
          let yBot = b.y + b.h
           in "M "
                <> fmtNum b.x
                <> " "
                <> fmtNum yBot
                <> " L "
                <> fmtNum (b.x + b.w)
                <> " "
                <> fmtNum yBot
        RingRect ->
          let rx = min 10 (min (b.w / 4) (b.h / 4))
           in roundedRectPath b rx
        RingEllipse ->
          let cx = b.x + b.w / 2
              cy = b.y + b.h / 2
              rx = max 2 (b.w / 2)
              ry = max 2 (b.h / 2)
           in "M "
                <> fmtNum (cx - rx)
                <> " "
                <> fmtNum cy
                <> " A "
                <> fmtNum rx
                <> " "
                <> fmtNum ry
                <> " 0 1 0 "
                <> fmtNum (cx + rx)
                <> " "
                <> fmtNum cy
                <> " A "
                <> fmtNum rx
                <> " "
                <> fmtNum ry
                <> " 0 1 0 "
                <> fmtNum (cx - rx)
                <> " "
                <> fmtNum cy
   in RingGeometry{bounds = b, shape, svgD = d}

roundedRectPath :: Rect -> Double -> Text
roundedRectPath b r =
  let x0 = b.x
      y0 = b.y
      x1 = b.x + b.w
      y1 = b.y + b.h
   in "M "
        <> fmtNum (x0 + r)
        <> " "
        <> fmtNum y0
        <> " H "
        <> fmtNum (x1 - r)
        <> " Q "
        <> fmtNum x1
        <> " "
        <> fmtNum y0
        <> " "
        <> fmtNum x1
        <> " "
        <> fmtNum (y0 + r)
        <> " V "
        <> fmtNum (y1 - r)
        <> " Q "
        <> fmtNum x1
        <> " "
        <> fmtNum y1
        <> " "
        <> fmtNum (x1 - r)
        <> " "
        <> fmtNum y1
        <> " H "
        <> fmtNum (x0 + r)
        <> " Q "
        <> fmtNum x0
        <> " "
        <> fmtNum y1
        <> " "
        <> fmtNum x0
        <> " "
        <> fmtNum (y1 - r)
        <> " V "
        <> fmtNum (y0 + r)
        <> " Q "
        <> fmtNum x0
        <> " "
        <> fmtNum y0
        <> " "
        <> fmtNum (x0 + r)
        <> " "
        <> fmtNum y0
        <> " Z"

fmtPt :: Point -> Text
fmtPt p = fmtNum p.x <> " " <> fmtNum p.y

fmtNum :: Double -> Text
fmtNum v = T.pack (showFFloat (Just 2) v "")
