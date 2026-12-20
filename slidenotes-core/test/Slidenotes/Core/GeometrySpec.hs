module Slidenotes.Core.GeometrySpec
  ( test_geometry
  )
where

import Data.Text qualified as T
import Test.Falsify (Gen, assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Geometry

genRect :: Gen Rect
genRect = do
  x <- fromIntegral <$> Gen.inRange (Range.inclusive (0 :: Int, 900))
  y <- fromIntegral <$> Gen.inRange (Range.inclusive (0 :: Int, 500))
  w <- fromIntegral <$> Gen.inRange (Range.inclusive (10 :: Int, 200))
  h <- fromIntegral <$> Gen.inRange (Range.inclusive (10 :: Int, 120))
  pure Rect{x, y, w, h}

test_geometry :: TestTree
test_geometry =
  testGroup
    "Slidenotes.Core.Geometry"
    [ testCase "parseAnchorRef parses #id.side, id:side, and bare ids" $ do
        parseAnchorRef "#lhs.south"
          @?= Just AnchorRef{target = "lhs", side = AnchorSouth}
        parseAnchorRef "#note.nw"
          @?= Just AnchorRef{target = "note", side = AnchorNorthWest}
        parseAnchorRef "build-out:bottom"
          @?= Just AnchorRef{target = "build-out", side = AnchorSouth}
        parseAnchorRef "#expr:top"
          @?= Just AnchorRef{target = "expr", side = AnchorNorth}
        parseAnchorRef "box1"
          @?= Just AnchorRef{target = "box1", side = AnchorAuto}
        parseAnchorRef "" @?= Nothing
    , testCase "parseRingShape supports rounded, rect, underline, and ellipse" $ do
        parseRingShape "rounded" @?= RingRect
        parseRingShape "rect" @?= RingRect
        parseRingShape "underline" @?= RingUnderline
        parseRingShape "ellipse" @?= RingEllipse
    , testProperty "AnchorNorth lies above AnchorSouth for every Rect" $ do
        r <- gen genRect
        let n = resolveAnchorPoint AnchorNorth 0 r r
            s = resolveAnchorPoint AnchorSouth 0 r r
        assert $ P.lt .$ ("north.y", pointY n) .$ ("south.y", pointY s)
    , testProperty "computeConnectorPath always emits a valid SVG M-prefixed path" $ do
        r1 <- gen genRect
        r2 <- gen genRect
        bend <- fromIntegral <$> gen (Gen.inRange (Range.inclusive (-45 :: Int, 45)))
        let spec =
              ConnectorSpec
                { fromRef = AnchorRef "a" AnchorAuto
                , toRef = AnchorRef "b" AnchorAuto
                , bendDeg = bend
                , outAngleDeg = Nothing
                , inAngleDeg = Nothing
                , elbow = ElbowNone
                , arrow = ArrowEnd
                , style = StyleSolid
                , pad = 4
                }
            cp = computeConnectorPath spec r1 r2
        assert $
          P.satisfies ("startsWithM", T.isPrefixOf "M ")
            .$ ("svgD", cp.svgD)
    , testCase "computeRingGeometry expands bounds symmetrically by pad" $ do
        let rg = computeRingGeometry RingEllipse 6 Rect{x = 100, y = 200, w = 80, h = 40}
        rg.bounds @?= Rect{x = 94, y = 194, w = 92, h = 52}
        assertBool "ellipse uses SVG arc" (" A " `T.isInfixOf` rg.svgD)
    , testCase "Point is Linear.Affine.Point V2 Double supporting affine, metric, crossZ, dot, and nearZero" $ do
        let a = Point 3 4
            b = Point 0 0
            v = a .-. b
        distance a b @?= 5
        distanceA a b @?= 5
        qdA a b @?= 25
        norm v @?= 5
        quadrance v @?= 25
        dot v (V2 1 2) @?= 11
        crossZ (V2 1 0) (V2 0 1) @?= 1
        nearZero (V2 0 0 :: V2 Double) @?= True
        (a .+^ V2 1 2) @?= Point 4 6
        (P (V2 3 4)) @?= a
    , testCase "2D segment distance, intersection, trimming, and loop detection" $ do
        pointToSegmentDist (Point 5 3) (Point 0 0) (Point 10 0) @?= 3
        pointToSegmentDist (Point 13 4) (Point 0 0) (Point 10 0) @?= 5
        pointToSegmentDist (Point 3 4) (Point 0 0) (Point 0 0) @?= 5
        segmentsIntersect (Point 0 0) (Point 10 10) (Point 0 10) (Point 10 0) @?= True
        segmentsIntersect (Point 0 0) (Point 10 0) (Point 5 0) (Point 15 0) @?= True
        segmentsIntersect (Point 0 0) (Point 4 0) (Point 6 0) (Point 10 0) @?= False
        segmentIntersection (Point 0 0) (Point 10 10) (Point 0 10) (Point 10 0)
          @?= Just (Point 5 5)
        segmentIntersection (Point 0 0) (Point 10 0) (Point 10 0) (Point 10 10)
          @?= Nothing
        trimSegment 2 3 (Point 0 0) (Point 10 0) @?= (Point 2 0, Point 7 0)
        unitOr (V2 0 0) (V2 1 0) @?= V2 1 0
        polyArcLength [Point 0 0, Point 3 4, Point 3 14] @?= 15
        let lasso = [Point 0 5, Point 10 5, Point 10 0, Point 5 0, Point 5 10]
        assertBool "finds self-intersection loop" (findSelfIntersectionLoop lasso /= Nothing)
    , testCase "closeStrokeToPolygon closes unobstructed strokes and rejects trapped endpoints" $ do
        let obs =
              PartitionObstacles
                { frame = Rect{x = -20, y = -20, w = 140, h = 140}
                , segments = [(Point 20 50, Point 80 50)]
                , circles = [(Point 20 50, 10), (Point 80 50, 10)]
                }
            clearStroke = [Point 50 10, Point 50 90]
            trappedBox =
              PartitionObstacles
                { frame = Rect{x = -20, y = -20, w = 140, h = 140}
                , segments =
                    [ (Point 10 10, Point 90 10)
                    , (Point 90 10, Point 90 90)
                    , (Point 90 90, Point 10 90)
                    , (Point 10 90, Point 10 10)
                    ]
                , circles = []
                }
        assertBool
          "clear stroke closes to polygon"
          (closeStrokeToPolygon defaultPartitionConfig obs clearStroke /= Nothing)
        closeStrokeToPolygon defaultPartitionConfig trappedBox [Point 40 40, Point 60 60]
          @?= Nothing
    ]
