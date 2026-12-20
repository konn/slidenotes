{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Pure logical-canvas geometry and TikZ-style anchor path computation shared
-- between the browser runtime (@slidenotes-runtime@) and FRP widgets
-- (@slidenotes-frp@). Built directly on @linear@'s affine 'LA.Point' ('V2'
-- 'Double') — the same point type used by @diagrams-lib@ — and re-exports
-- @linear@'s 2D vector, affine, metric, cross-product, and epsilon operations.
module Slidenotes.Core.Geometry
  ( -- * 2D Points & Re-Exported @linear@ Primitives
    Point
  , pattern Point
  , pattern P
  , pointX
  , pointY
  , pointToJSON
  , parsePointJSON
  , V2 (..)
  , R1 (..)
  , R2 (..)
  , perp
  , angle
  , crossZ
  , Affine (..)
  , distanceA
  , qdA
  , Additive (..)
  , (*^)
  , (^*)
  , (^/)
  , negated
  , Metric (..)
  , normalize
  , Epsilon (..)

    -- * 2D Segment, Polyline & Partition Geometry
  , unitOr
  , trimSegment
  , polyArcLength
  , pointToSegmentDist
  , segmentsIntersect
  , segmentIntersection
  , findSelfIntersectionLoop
  , PartitionObstacles (..)
  , PartitionConfig (..)
  , defaultPartitionConfig
  , escapeToRectFrame
  , walkRectFrameClockwise
  , closeStrokeToPolygon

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
  , Value
  , withObject
  , (.:)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Linear.Affine (Affine (..), distanceA, qdA, pattern P)
import Linear.Affine qualified as LA
import Linear.Epsilon (Epsilon (..))
import Linear.Metric (Metric (..), normalize)
import Linear.V2
  ( R1 (..)
  , R2 (..)
  , V2 (..)
  , angle
  , crossZ
  , perp
  )
import Linear.Vector (Additive (..), negated, (*^), (^*), (^/))
import Numeric (showFFloat)

-- | 2D point in logical slide-canvas coordinates (e.g. @1024x576@), directly
-- aliased to @linear@'s affine @'LA.Point' 'V2' 'Double'@ (identical to
-- @diagrams-lib@'s @P2 Double@).
type Point = LA.Point V2 Double

-- | Bidirectional pattern synonym matching @Point x y@ over @P (V2 x y)@.
pattern Point :: Double -> Double -> Point
pattern Point x y = P (V2 x y)

{-# COMPLETE Point #-}

-- | Extract the X coordinate of a 2D 'Point'.
pointX :: Point -> Double
pointX (Point x _) = x

-- | Extract the Y coordinate of a 2D 'Point'.
pointY :: Point -> Double
pointY (Point _ y) = y

-- | Encode a 'Point' as JSON @{"x": ..., "y": ...}@ without orphan instances.
pointToJSON :: Point -> Value
pointToJSON (Point px py) = Aeson.object ["x" .= px, "y" .= py]

-- | Decode a JSON @{"x": ..., "y": ...}@ object into a 'Point'.
parsePointJSON :: Value -> Parser Point
parsePointJSON = withObject "Point" $ \o ->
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
rectCenter r = Point (r.x + r.w / 2) (r.y + r.h / 2)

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
  let V2 dx dy = rectCenter peer .-. rectCenter src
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
  let p0@(Point x0 y0) =
        resolveAnchorPoint spec.fromRef.side spec.pad fromRect toRect
      p1@(Point x1 y1) =
        resolveAnchorPoint spec.toRef.side spec.pad toRect fromRect
   in case spec.style of
        StyleBrace -> bracePath p0 p1
        _ -> case spec.elbow of
          ElbowHV ->
            let corner = Point x1 y0
                d =
                  "M "
                    <> fmtPt p0
                    <> " L "
                    <> fmtPt corner
                    <> " L "
                    <> fmtPt p1
             in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = corner}
          ElbowVH ->
            let corner = Point x0 y1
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
                | nearZero spec.bendDeg ->
                    let mid = p0 .+^ 0.5 *^ (p1 .-. p0)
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
  let v = p1 .-. p0
      len = norm v
      mid0 = p0 .+^ 0.5 *^ v
      -- Unit normal vector perpendicular to p0 -> p1
      n =
        if nearZero len
          then V2 0 (-1)
          else perp (v ^/ len)
      rad = bendDeg * pi / 180
      offset = len * 0.5 * tan (max (-1.2) (min 1.2 (rad * 0.5)))
      ctrl = mid0 .+^ offset *^ n
      -- Quadratic Bezier midpoint at t = 0.5: 0.25*p0 + 0.5*ctrl + 0.25*p1
      mid = p0 .+^ (0.5 *^ (ctrl .-. p0) ^+^ 0.25 *^ v)
      d = "M " <> fmtPt p0 <> " Q " <> fmtPt ctrl <> " " <> fmtPt p1
   in ConnectorPath{svgD = d, start = p0, end = p1, labelPos = mid}

cubicAnglePath :: Point -> Point -> Double -> Double -> ConnectorPath
cubicAnglePath p0 p1 outDeg inDeg =
  let d = max 24 (distanceA p0 p1 * 0.35)
      V2 ox oy = angle (outDeg * pi / 180)
      V2 ix iy = angle (inDeg * pi / 180)
      -- TikZ uses standard math angles (counter-clockwise from +x; SVG y is down)
      c1 = p0 .+^ d *^ V2 ox (-oy)
      c2 = p1 .+^ d *^ V2 ix (-iy)
      mid =
        p0
          .+^ ( 0.375 *^ (c1 .-. p0)
                  ^+^ 0.375 *^ (c2 .-. p0)
                  ^+^ 0.125 *^ (p1 .-. p0)
              )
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
  let v = p1 .-. p0
      len = max 1 (norm v)
      n = perp (v ^/ len)
      amp = min 18 (max 8 (len * 0.08))
      q1 = p0 .+^ (0.25 *^ v ^+^ amp *^ n)
      tip = p0 .+^ (0.5 *^ v ^+^ (amp * 1.9) *^ n)
      q3 = p0 .+^ (0.75 *^ v ^+^ amp *^ n)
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
fmtPt (Point px py) = fmtNum px <> " " <> fmtNum py

fmtNum :: Double -> Text
fmtNum v = T.pack (showFFloat (Just 2) v "")

--------------------------------------------------------------------------------
-- 2D Segment, Polyline & Partition Geometry (Built on linear)
--------------------------------------------------------------------------------

-- | Normalize a 2D vector via @linear@'s 'normalize', returning @fallback@
-- when the vector is 'nearZero'.
unitOr :: V2 Double -> V2 Double -> V2 Double
unitOr v fallback
  | nearZero v = fallback
  | otherwise = normalize v

-- | Trim @startTrim@ from the start point and @endTrim@ from the end point
-- along the segment direction. Leaves degenerate ('nearZero') segments intact.
trimSegment :: Double -> Double -> Point -> Point -> (Point, Point)
trimSegment startTrim endTrim p0 p1 =
  let v = p1 .-. p0
   in if nearZero v
        then (p0, p1)
        else
          let dir = normalize v
           in (p0 .+^ startTrim *^ dir, p1 .-^ endTrim *^ dir)

-- | Total Euclidean arc length of a polyline via @linear@'s 'distanceA'.
polyArcLength :: [Point] -> Double
polyArcLength pts = sum (zipWith distanceA pts (drop 1 pts))

-- | Shortest Euclidean distance from point @pt@ to closed line segment @ab@.
pointToSegmentDist :: Point -> Point -> Point -> Double
pointToSegmentDist pt a b =
  let ab = b .-. a
      lenSq = quadrance ab
   in if nearZero lenSq
        then distanceA pt a
        else
          let t = max 0 (min 1 (dot (pt .-. a) ab / lenSq))
           in distanceA pt (a .+^ t *^ ab)

-- | Closed segment intersection test between @ab@ and @cd@, including
-- endpoint touches and collinear overlaps.
segmentsIntersect :: Point -> Point -> Point -> Point -> Bool
segmentsIntersect a b c d =
  let r = b .-. a
      s = d .-. c
      denom = crossZ r s
      qp = c .-. a
   in if nearZero denom
        then
          pointToSegmentDist c a b < 1e-6
            || pointToSegmentDist d a b < 1e-6
            || pointToSegmentDist a c d < 1e-6
            || pointToSegmentDist b c d < 1e-6
        else
          let t = crossZ qp s / denom
              u = crossZ qp r / denom
           in t >= -1e-6 && t <= 1 + 1e-6 && u >= -1e-6 && u <= 1 + 1e-6

-- | Strict proper intersection point of open line segments @ab@ and @cd@
-- (excludes parallel/collinear cases and shared endpoints).
segmentIntersection :: Point -> Point -> Point -> Point -> Maybe Point
segmentIntersection a b c d =
  let r = b .-. a
      s = d .-. c
      denom = crossZ r s
   in if nearZero denom
        then Nothing
        else
          let qp = c .-. a
              t = crossZ qp s / denom
              u = crossZ qp r / denom
           in if t > 1e-6 && t < 1 - 1e-6 && u > 1e-6 && u < 1 - 1e-6
                then Just (a .+^ t *^ r)
                else Nothing

-- | Detect the first self-intersecting lasso loop inside a polyline and
-- extract its closed sub-polygon.
findSelfIntersectionLoop :: [Point] -> Maybe [Point]
findSelfIntersectionLoop pts =
  let segs = zip [0 :: Int ..] (zip pts (drop 1 pts))
      hits =
        [ q : take (j - i) (drop (i + 1) pts)
        | (i, (a, b)) <- segs
        , (j, (c, d)) <- segs
        , j >= i + 2
        , Just q <- [segmentIntersection a b c d]
        ]
   in listToMaybe hits

-- | Canvas obstacles that an open partition stroke's cardinal escape ray to
-- the exterior bounding rectangle must clear.
data PartitionObstacles = PartitionObstacles
  { frame :: !Rect
    -- ^ Exterior bounding rectangle to escape to.
  , segments :: ![(Point, Point)]
    -- ^ Line segments (e.g. graph edges) that escape rays must not intersect.
  , circles :: ![(Point, Double)]
    -- ^ Circular obstacles @(center, radius)@ (e.g. vertices) that escape rays
    -- must stay outside.
  }
  deriving stock (Show, Eq, Generic)

-- | Thresholds for closing a freehand stroke into a partition polygon.
data PartitionConfig = PartitionConfig
  { closeLoopDist :: !Double
    -- ^ Maximum endpoint gap to treat a stroke as a closed loop.
  , minLoopArcLength :: !Double
    -- ^ Minimum arc length for a closed or self-intersecting loop.
  }
  deriving stock (Show, Eq, Generic)

-- | Default thresholds (@closeLoopDist = 32@, @minLoopArcLength = 70@).
defaultPartitionConfig :: PartitionConfig
defaultPartitionConfig =
  PartitionConfig
    { closeLoopDist = 32
    , minLoopArcLength = 70
    }

-- | Find the shortest unobstructed cardinal escape ray (up/right/down/left)
-- from @p@ to @obs.frame@ that clears all obstacle segments, obstacle circles,
-- and non-incident stroke segments. Returns @(framePoint, perimeterParam)@
-- where @perimeterParam@ is in @[0, 4)@ clockwise from the top-left corner.
escapeToRectFrame
  :: PartitionObstacles
  -> Point
  -> [(Point, Point)]
  -> Maybe (Point, Double)
escapeToRectFrame obs p@(Point px py) otherStrokeSegs =
  let xMin = obs.frame.x
      xMax = obs.frame.x + obs.frame.w
      yMin = obs.frame.y
      yMax = obs.frame.y + obs.frame.h
      wF = max 1e-6 obs.frame.w
      hF = max 1e-6 obs.frame.h
      clampX = max xMin (min xMax px)
      clampY = max yMin (min yMax py)
      candidates =
        [ (py - yMin, (Point clampX yMin, (clampX - xMin) / wF))
        , (xMax - px, (Point xMax clampY, 1 + (clampY - yMin) / hF))
        , (yMax - py, (Point clampX yMax, 2 + (xMax - clampX) / wF))
        , (px - xMin, (Point xMin clampY, 3 + (yMax - clampY) / hF))
        ]
      clearCandidates =
        [ cand
        | cand@(_, (q, _)) <- candidates
        , rayIsClear obs p q otherStrokeSegs
        ]
   in case clearCandidates of
        [] -> Nothing
        (c : cs) -> Just (snd (foldl pickCloser c cs))
  where
    pickCloser best@(d0, _) cand@(d1, _) = if d1 < d0 then cand else best

rayIsClear :: PartitionObstacles -> Point -> Point -> [(Point, Point)] -> Bool
rayIsClear obs p q otherStrokeSegs =
  all (\(a, b) -> not (segmentsIntersect p q a b)) obs.segments
    && all (\(c, rad) -> pointToSegmentDist c p q >= rad) obs.circles
    && all (\(a, b) -> not (segmentsIntersect p q a b)) otherStrokeSegs

-- | Exterior corners of @r@ visited when walking clockwise from perimeter
-- parameter @tFrom@ to @tTo@ (modulo 4, starting from top-left = 0).
walkRectFrameClockwise :: Rect -> Double -> Double -> [Point]
walkRectFrameClockwise r tFrom tTo =
  let xMin = r.x
      xMax = r.x + r.w
      yMin = r.y
      yMax = r.y + r.h
      corners =
        [ (1.0, Point xMax yMin)
        , (2.0, Point xMax yMax)
        , (3.0, Point xMin yMax)
        , (4.0, Point xMin yMin)
        ]
      dist = wrap4 (tTo - tFrom)
      relCorners =
        [ (d, pt)
        | (tc, pt) <- corners
        , let d = wrap4 (tc - tFrom)
        , d > 1e-9 && d < dist - 1e-9
        ]
   in map snd (sortOn fst relCorners)
  where
    wrap4 v
      | v < 0 = wrap4 (v + 4)
      | v >= 4 = wrap4 (v - 4)
      | otherwise = v

-- | Close a freehand stroke into a partition polygon strictly from the drawn
-- geometry without extrapolating rays into the interior:
--
--   1. If the endpoints lie within @cfg.closeLoopDist@ and arc length is at
--      least @cfg.minLoopArcLength@, return the stroke as a closed polygon.
--   2. If the stroke self-intersects with loop arc length at least
--      @cfg.minLoopArcLength@, return the extracted self-intersection loop.
--   3. Otherwise, require both endpoints to escape cleanly to @obs.frame@ via
--      'escapeToRectFrame' and close along the frame perimeter clockwise.
closeStrokeToPolygon
  :: PartitionConfig -> PartitionObstacles -> [Point] -> Maybe [Point]
closeStrokeToPolygon cfg obs pts =
  case (pts, reverse pts) of
    (p0 : _, pN : _) ->
      let arcLen = polyArcLength pts
       in if distanceA p0 pN <= cfg.closeLoopDist
            && arcLen >= cfg.minLoopArcLength
            then Just pts
            else case findSelfIntersectionLoop pts of
              Just loopPts
                | polyArcLength loopPts >= cfg.minLoopArcLength -> Just loopPts
              _ -> do
                let allSegs = zip pts (drop 1 pts)
                    otherStartSegs = drop 1 allSegs
                    otherEndSegs = dropLast allSegs
                (projStart, tStart) <- escapeToRectFrame obs p0 otherStartSegs
                (projEnd, tEnd) <- escapeToRectFrame obs pN otherEndSegs
                let perimeterCorners =
                      walkRectFrameClockwise obs.frame tEnd tStart
                pure ([projStart] <> pts <> [projEnd] <> perimeterCorners)
    _ -> Nothing

dropLast :: [a] -> [a]
dropLast [] = []
dropLast [_] = []
dropLast (x : xs) = x : dropLast xs
