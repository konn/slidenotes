{-# LANGUAGE ApplicativeDo, DeriveGeneric, DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms                                  #-}

-- | Custom interactive Dunai FRP widgets for the CDCL SAT Solver lecture deck.
-- All vector figures (implication graphs, cuts, 1-UIP resolution graph, 4×4
-- Sudoku grid) are constructed with @diagrams-lib@ + @diagrams-svg@,
-- interactive hoverable AST nodes with typed @svg-builder@, and all HTML
-- controls/cards with @lucid2@ (zero raw HTML/SVG string concatenation).
module CDCL.Widgets
  ( -- * Implication Graph & Cut Validation
    ImplicationNode (..)
  , CutInvalidReason (..)
  , CutAnalysis (..)
  , CutVerdict (..)
  , multistageNodes
  , multistageEdges
  , presetCutA
  , presetCutB
  , presetCutC
  , presetCut2UIP
  , judgeImplicationCut

    -- * Deck Widget Registry & Factories
  , cdclCutDemoMSF
  , cdclResolutionDemoMSF
  , tseitinCnfDemoMSF
  , renderCDCLSmallGraph
  , renderSudokuGrid4x4
  , cdclWidgets
  )
where

import           Control.Monad              (when)
import           Data.Colour                (Colour)
import           Data.Colour.SRGB           (sRGB24)
import           Data.DList                 (DList)
import qualified Data.DList                 as DL
import           Data.DList.DNonEmpty       (DNonEmpty)
import qualified Data.DList.DNonEmpty       as DNE
import           Data.Foldable              (toList)
import           Data.List                  (intersperse)
import           Data.List.NonEmpty         (NonEmpty (..))
import           Data.Map.Strict            (Map)
import qualified Data.Map.Strict            as Map
import           Data.Maybe                 (listToMaybe)
import           Data.MonadicStreamFunction (arr)
import           Data.Set                   (Set)
import qualified Data.Set                   as Set
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Diagrams.Prelude           ((#))
import qualified Diagrams.Prelude           as D
import           GHC.Generics               (Generic)
import           Graphics.Svg               ((<<-))
import qualified Graphics.Svg               as Svg
import           Lucid                      (Html)
import qualified Lucid                      as L
import           Lucid.Base                 (makeAttributes)
import           Numeric                    (showFFloat)
import           Validation                 (Validation (..), validation)

import Control.Monad.Trans.State.Strict (get, modify')
import Slidenotes.Core.Geometry         (Point, V2 (..), crossZ, distanceA, dot,
                                         nearZero, normalize, pattern Point,
                                         pointX, pointY, quadrance, (*^), (.+^),
                                         (.-.), (.-^))
import Slidenotes.FRP.Scene             (SlideDiagram, SvgFit (..),
                                         SvgOptions (..), canvasMoveTo,
                                         canvasPt, canvasSvgOptions,
                                         diagramText, interactiveSvgOptions,
                                         parseCssColour, renderDiagram,
                                         renderDiagramHtml, renderHtml,
                                         svgCanvasElement, svgCanvasHtml,
                                         svgToHtml)
import Slidenotes.FRP.StepCanvas        (statefulWidget)
import Slidenotes.FRP.Types             (ThemePalette (..), WidgetEvent (..),
                                         WidgetFrame (..), WidgetMSF,
                                         WidgetProps (..))
import Slidenotes.FRP.Widgets           (WidgetRegistry, defaultWidgetRegistry)

--------------------------------------------------------------------------------
-- Implication Graph Model & Pure Cut Validator
--------------------------------------------------------------------------------

-- | A vertex in a CDCL implication graph.
data ImplicationNode = ImplicationNode
  { lit        :: !Int
  , label      :: !Text
  , level      :: !Int
  , isDecision :: !Bool
  , isConflict :: !Bool
  , pos        :: !Point
  }
  deriving stock (Show, Eq, Generic)

-- | Why a user-drawn curve does not form a valid conflict cut.
data CutInvalidReason
  = CutSplitsConflict
  | CutExcludesDecision ![Int]
  | CutHasBackwardEdge ![(Int, Int)]
  | CutNoCrossing
  deriving stock (Show, Eq, Generic)

-- | Detailed analysis of a valid implication-graph cut.
data CutAnalysis = CutAnalysis
  { reasonNodes   :: ![Int]
  , conflictNodes :: ![Int]
  , frontierNodes :: ![Int]
  , crossingEdges :: ![(Int, Int)]
  , learnedClause :: ![Int]
  , isAsserting   :: !Bool
  , isFirstUIP    :: !Bool
  , uipLiteral    :: !(Maybe Int)
  , backjumpLevel :: !(Maybe Int)
  }
  deriving stock (Show, Eq, Generic)

-- | Verdict produced by 'judgeImplicationCut'. Invalid cuts accumulate all
-- violated cut conditions in a 'NonEmpty' list via 'Validation' + 'DNonEmpty'.
data CutVerdict
  = CutEmpty
  | CutTooShort
  | CutIncomplete
  | CutInvalid !(NonEmpty CutInvalidReason)
  | CutValid !CutAnalysis
  deriving stock (Show, Eq, Generic)

-- | The 13 vertices of the multi-stage backtrack implication graph.
multistageNodes :: [ImplicationNode]
multistageNodes =
  [ ImplicationNode 1 "1" 1 True False (Point 68 46)
  , ImplicationNode 2 "2" 2 True False (Point 68 244)
  , ImplicationNode 3 "3" 3 True False (Point 68 146)
  , ImplicationNode 4 "4" 4 True False (Point 162 98)
  , ImplicationNode 5 "5" 4 False False (Point 236 56)
  , ImplicationNode (-6) "¬6" 4 False False (Point 236 158)
  , ImplicationNode 7 "7" 4 False False (Point 322 108)
  , ImplicationNode 8 "8" 4 False False (Point 402 62)
  , ImplicationNode 9 "9" 4 False False (Point 402 168)
  , ImplicationNode 10 "10" 4 False False (Point 484 122)
  , ImplicationNode 11 "11" 4 False False (Point 554 72)
  , ImplicationNode 12 "12" 4 False True (Point 596 146)
  , ImplicationNode (-12) "¬12" 4 False True (Point 556 232)
  ]

-- | The 17 directed implication edges of the multi-stage backtrack example.
multistageEdges :: [(Int, Int)]
multistageEdges =
  [ (1, 5)
  , (1, 7)
  , (2, 5)
  , (2, -12)
  , (3, 5)
  , (3, -6)
  , (4, 5)
  , (4, -6)
  , (5, 7)
  , (-6, 7)
  , (7, 8)
  , (7, 9)
  , (8, 10)
  , (9, 10)
  , (10, -12)
  , (10, 11)
  , (11, 12)
  ]

multistageNodeMap :: Map Int ImplicationNode
multistageNodeMap = Map.fromList [(n.lit, n) | n <- multistageNodes]

-- | Preset curve for Cut A: learned clause @(-1, -2, -3, -4)@.
presetCutA :: [Point]
presetCutA =
  [ Point 198 14
  , Point 198 110
  , Point 196 205
  , Point 196 296
  ]

-- | Preset curve for Cut B: learned clause @(-2, -7, -8)@ (non-UIP).
presetCutB :: [Point]
presetCutB =
  [ Point 446 14
  , Point 444 96
  , Point 392 124
  , Point 358 156
  , Point 354 296
  ]

-- | Preset curve for Cut C (1-UIP): learned clause @(-2, -10)@.
presetCutC :: [Point]
presetCutC =
  [ Point 520 14
  , Point 520 130
  , Point 518 220
  , Point 518 296
  ]

-- | Preset curve for the 2-UIP cut at vertex 7: learned clause @(-2, -7)@.
presetCut2UIP :: [Point]
presetCut2UIP =
  [ Point 362 14
  , Point 362 150
  , Point 362 296
  ]

-- | Judge whether a freehand stroke in the @640x310@ canvas forms a valid
-- conflict cut of the multi-stage implication graph, using ONLY the drawn
-- stroke: either a closed/self-intersecting loop, or an open curve whose
-- endpoints both lie in the graph's unbounded exterior face (i.e. each
-- endpoint has a clear cardinal escape ray to the canvas border that hits no
-- graph edge, no vertex, and no other stroke segment). Returns 'CutIncomplete'
-- if an open stroke stops trapped inside the graph, and accumulates all
-- violated cut invariants via 'Validation' over 'DNonEmpty'.
judgeImplicationCut :: [Point] -> CutVerdict
judgeImplicationCut pts = case validateStroke pts of
  Left verdict -> verdict
  Right () ->
    case buildPartitionPolygon pts of
      Nothing -> CutIncomplete
      Just poly ->
        let (splitsConflict, reasonSet, conflictSet) = partitionVertices poly
         in validation
              (CutInvalid . DNE.toNonEmpty)
              (CutValid . analyzeValidCut reasonSet conflictSet)
              (validatePartition splitsConflict reasonSet conflictSet)

validateStroke :: [Point] -> Either CutVerdict ()
validateStroke [] = Left CutEmpty
validateStroke [_] = Left CutTooShort
validateStroke pts =
  when (polyArcLength pts < 24) (Left CutTooShort)

partitionVertices :: [Point] -> (Bool, Set Int, Set Int)
partitionVertices poly =
  let sideOf = pointInPolygon poly
      side12 = maybe False (sideOf . (.pos)) (Map.lookup 12 multistageNodeMap)
      sideNeg12 =
        maybe False (sideOf . (.pos)) (Map.lookup (-12) multistageNodeMap)
      splitsConflict = side12 /= sideNeg12
      conflictSet =
        Set.fromList
          [ n.lit
          | n <- multistageNodes
          , sideOf n.pos == side12
          ]
      reasonSet =
        Set.fromList
          [ n.lit
          | n <- multistageNodes
          , not (Set.member n.lit conflictSet)
          ]
   in (splitsConflict, reasonSet, conflictSet)

-- | Independent partition validity checks composed via @ApplicativeDo@ over
-- @Validation (DNonEmpty CutInvalidReason)@ so every violation is collected.
validatePartition
  :: Bool
  -> Set Int
  -> Set Int
  -> Validation (DNonEmpty CutInvalidReason) [(Int, Int)]
validatePartition splitsConflict reasonSet conflictSet = do
  validateConflictTogether splitsConflict
  validateNoExcludedDecisions conflictSet
  validateNoBackwardEdges reasonSet conflictSet
  crossing <- validateCrossingEdges reasonSet conflictSet
  pure crossing

validateConflictTogether :: Bool -> Validation (DNonEmpty CutInvalidReason) ()
validateConflictTogether splitsConflict =
  if splitsConflict
    then Failure (DNE.singleton CutSplitsConflict)
    else Success ()

validateNoExcludedDecisions
  :: Set Int -> Validation (DNonEmpty CutInvalidReason) ()
validateNoExcludedDecisions conflictSet =
  let excluded =
        [ n.lit
        | n <- multistageNodes
        , n.isDecision
        , Set.member n.lit conflictSet
        ]
   in if null excluded
        then Success ()
        else Failure (DNE.singleton (CutExcludesDecision excluded))

validateNoBackwardEdges
  :: Set Int -> Set Int -> Validation (DNonEmpty CutInvalidReason) ()
validateNoBackwardEdges reasonSet conflictSet =
  let backward =
        [ (u, v)
        | (u, v) <- multistageEdges
        , Set.member u conflictSet
        , Set.member v reasonSet
        ]
   in if null backward
        then Success ()
        else Failure (DNE.singleton (CutHasBackwardEdge backward))

validateCrossingEdges
  :: Set Int -> Set Int -> Validation (DNonEmpty CutInvalidReason) [(Int, Int)]
validateCrossingEdges reasonSet conflictSet =
  let crossing =
        [ (u, v)
        | (u, v) <- multistageEdges
        , Set.member u reasonSet
        , Set.member v conflictSet
        ]
   in if null crossing
        then Failure (DNE.singleton CutNoCrossing)
        else Success crossing

analyzeValidCut :: Set Int -> Set Int -> [(Int, Int)] -> CutAnalysis
analyzeValidCut reasonSet conflictSet crossing =
  let frontierSet = Set.fromList (map fst crossing)
      frontier =
        [ n.lit
        | n <- multistageNodes
        , Set.member n.lit frontierSet
        ]
      lvl4Frontier =
        [ n.lit
        | n <- multistageNodes
        , Set.member n.lit frontierSet
        , n.level == 4
        ]
      (isAssert, uipLit, bjLvl) = case lvl4Frontier of
        [u] ->
          let otherLvls =
                [ n.level
                | n <- multistageNodes
                , Set.member n.lit frontierSet
                , n.lit /= u
                ]
              targetLvl = foldl max 0 otherLvls
           in (True, Just u, Just targetLvl)
        _ -> (False, Nothing, Nothing)
   in CutAnalysis
        { reasonNodes =
            [ n.lit
            | n <- multistageNodes
            , Set.member n.lit reasonSet
            ]
        , conflictNodes =
            [ n.lit
            | n <- multistageNodes
            , Set.member n.lit conflictSet
            ]
        , frontierNodes = frontier
        , crossingEdges = crossing
        , learnedClause = map negate frontier
        , isAsserting = isAssert
        , isFirstUIP = isAssert && uipLit == Just 10
        , uipLiteral = uipLit
        , backjumpLevel = bjLvl
        }

-- | Build a closed partition polygon strictly from the drawn curve without
-- extrapolating tangent rays into the graph interior:
--
--   1. If the stroke forms a closed loop (endpoints within 32px, or a
--      self-intersecting lasso of perimeter >= 70px), use that exact loop.
--   2. Otherwise, check whether BOTH endpoints lie in the graph's unbounded
--      exterior face by testing for an unobstructed cardinal escape ray
--      (up/right/down/left) to the exterior frame @[-50, 690] x [-50, 360]@
--      that intersects zero graph edges, zero vertices, and zero non-incident
--      stroke segments.
--   3. If either endpoint is still trapped inside the graph, return 'Nothing'
--      ('CutIncomplete').
buildPartitionPolygon :: [Point] -> Maybe [Point]
buildPartitionPolygon pts =
  case (pts, reverse pts) of
    (p0 : _, pN : _) ->
      let arcLen = polyArcLength pts
       in if distanceA p0 pN <= 32 && arcLen >= 70
            then Just pts
            else case findSelfIntersectionLoop pts of
              Just loopPts | polyArcLength loopPts >= 70 -> Just loopPts
              _ -> do
                let allSegs = zip pts (drop 1 pts)
                    otherStartSegs = drop 1 allSegs
                    otherEndSegs = dropLast allSegs
                (projStart, tStart) <- escapeToOuterFrame p0 otherStartSegs
                (projEnd, tEnd) <- escapeToOuterFrame pN otherEndSegs
                let perimeterCorners = walkOuterFrameClockwise tEnd tStart
                pure ([projStart] <> pts <> [projEnd] <> perimeterCorners)
    _ -> Nothing

dropLast :: [a] -> [a]
dropLast []       = []
dropLast [_]      = []
dropLast (x : xs) = x : dropLast xs

-- | Full center-to-center segments of the 17 static implication-graph edges,
-- used for exact exterior-face ray clearance checks.
multistageEdgeSegments :: [(Point, Point)]
multistageEdgeSegments =
  [ (uNode.pos, vNode.pos)
  | (u, v) <- multistageEdges
  , Just uNode <- [Map.lookup u multistageNodeMap]
  , Just vNode <- [Map.lookup v multistageNodeMap]
  ]

-- | Find the shortest unobstructed cardinal escape ray from an endpoint @p@
-- to the exterior frame @[-50, 690] x [-50, 360]@ that hits NO graph edge,
-- NO graph vertex (radius 19px), and NO non-incident segment of the user's
-- drawn stroke. Returns @(framePoint, clockwisePerimeterParam)@.
escapeToOuterFrame :: Point -> [(Point, Point)] -> Maybe (Point, Double)
escapeToOuterFrame p@(Point px py) otherStrokeSegs =
  let xMin = -50 :: Double
      xMax = 690 :: Double
      yMin = -50 :: Double
      yMax = 360 :: Double
      wF = xMax - xMin
      hF = yMax - yMin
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
        , rayIsClear p q otherStrokeSegs
        ]
   in case clearCandidates of
        []       -> Nothing
        (c : cs) -> Just (snd (foldl pickCloser c cs))
  where
    pickCloser best@(d0, _) cand@(d1, _) = if d1 < d0 then cand else best

rayIsClear :: Point -> Point -> [(Point, Point)] -> Bool
rayIsClear p q otherStrokeSegs =
  all (\(a, b) -> not (segmentsIntersect p q a b)) multistageEdgeSegments
    && all (\n -> pointToSegmentDist n.pos p q >= 19.0) multistageNodes
    && all (\(a, b) -> not (segmentsIntersect p q a b)) otherStrokeSegs

-- | Euclidean distance from point @pt@ to line segment @ab@.
pointToSegmentDist :: Point -> Point -> Point -> Double
pointToSegmentDist pt a b =
  let ab = b .-. a
      lenSq = quadrance ab
   in if nearZero lenSq
        then distanceA pt a
        else
          let t = max 0 (min 1 (dot (pt .-. a) ab / lenSq))
           in distanceA pt (a .+^ t *^ ab)

-- | Closed segment intersection test (including endpoint / collinear touches
-- along the segment span).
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

-- | Exterior corners of @[-50, 690] x [-50, 360]@ visited when walking
-- clockwise from perimeter parameter @tFrom@ to @tTo@ (mod 4).
walkOuterFrameClockwise :: Double -> Double -> [Point]
walkOuterFrameClockwise tFrom tTo =
  let corners =
        [ (1.0, Point 690 (-50))
        , (2.0, Point 690 360)
        , (3.0, Point (-50) 360)
        , (4.0, Point (-50) (-50))
        ]
      dist = wrap4 (tTo - tFrom)
      relCorners =
        [ (d, pt)
        | (tc, pt) <- corners
        , let d = wrap4 (tc - tFrom)
        , d > 1e-9 && d < dist - 1e-9
        ]
   in map snd (sortByFst relCorners)
  where
    wrap4 v
      | v < 0 = wrap4 (v + 4)
      | v >= 4 = wrap4 (v - 4)
      | otherwise = v

    sortByFst [] = []
    sortByFst (x : xs) =
      sortByFst [y | y <- xs, fst y <= fst x]
        <> [x]
        <> sortByFst [y | y <- xs, fst y > fst x]

-- | Detect a self-intersecting lasso loop inside a freehand polyline and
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

-- | Strict proper intersection point of two line segments @ab@ and @cd@.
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

unitOr :: V2 Double -> V2 Double -> V2 Double
unitOr v fallback
  | nearZero v = fallback
  | otherwise = normalize v

polyArcLength :: [Point] -> Double
polyArcLength pts = sum (zipWith distanceA pts (drop 1 pts))

pointInPolygon :: [Point] -> Point -> Bool
pointInPolygon [] _ = False
pointInPolygon [_] _ = False
pointInPolygon poly@(pFirst : _) pt =
  let edges = zip poly (drop 1 poly <> [pFirst])
      crossings = length (filter (rayCrosses pt) edges)
   in odd crossings
  where
    rayCrosses (Point qx qy) (Point ax ay, Point bx by) =
      let condY = (ay > qy) /= (by > qy)
          denom = by - ay
          xCross = ax + (qy - ay) * (bx - ax) / denom
       in condY && not (nearZero denom) && qx < xCross

--------------------------------------------------------------------------------
-- Demo 1: Interactive Freehand Cut Playground (CDCLCutDemo)
--------------------------------------------------------------------------------

data CutDemoState = CutDemoState
  { stroke       :: !(DList Point)
  , lastPt       :: !(Maybe Point)
  , drawing      :: !Bool
  , activePreset :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

presetCutState :: [Point] -> Maybe Text -> CutDemoState
presetCutState pts mName =
  CutDemoState
    { stroke = DL.fromList pts
    , lastPt = listToMaybe (reverse pts)
    , drawing = False
    , activePreset = mName
    }

-- | Interactive freehand implication-graph Cut playground built with typed
-- @svg-builder@ (for low-latency 60fps pointer dragging in Wasm) + @lucid2@.
cdclCutDemoMSF :: WidgetProps -> WidgetMSF Text
cdclCutDemoMSF wp =
  let initialPreset = Map.lookup "preset" wp.props
      initStroke = case initialPreset of
        Just "A"    -> presetCutA
        Just "B"    -> presetCutB
        Just "C"    -> presetCutC
        Just "2UIP" -> presetCut2UIP
        _           -> presetCutC
      initSt =
        presetCutState
          initStroke
          ( case initialPreset of
              Nothing -> Just "C"
              other   -> other
          )
   in statefulWidget initSt $ \frame -> do
        modify' (\st0 -> foldl applyCutEvent st0 frame.events)
        st1 <- get
        pure (renderHtml (renderCutDemoHtml frame.palette st1))

applyCutEvent :: CutDemoState -> WidgetEvent -> CutDemoState
applyCutEvent st = \case
  WEPointerDown p ->
    CutDemoState
      { stroke = DL.singleton p
      , lastPt = Just p
      , drawing = True
      , activePreset = Nothing
      }
  WEPointerMove p
    | st.drawing ->
        case st.lastPt of
          Just prev | distanceA prev p < 4 -> st
          _ ->
            st
              { stroke = DL.snoc st.stroke p
              , lastPt = Just p
              }
    | otherwise -> st
  WEPointerUp ->
    st{drawing = False}
  WEAction act -> case act of
    "preset-A"    -> presetCutState presetCutA (Just "A")
    "preset-B"    -> presetCutState presetCutB (Just "B")
    "preset-C"    -> presetCutState presetCutC (Just "C")
    "preset-2UIP" -> presetCutState presetCut2UIP (Just "2UIP")
    "clear"       -> CutDemoState DL.empty Nothing False Nothing
    _             -> st
  WEHover _ -> st

renderCutDemoHtml :: ThemePalette -> CutDemoState -> Html ()
renderCutDemoHtml pal st = do
  let strokePts = DL.toList st.stroke
      verdict = judgeImplicationCut strokePts
      svgOpts =
        (interactiveSvgOptions 640 310)
          { fit = SvgFitWidth (Just 232)
          , cssClass = "sn-cdcl-svg sn-cdcl-drawable"
          , ariaLabel = Just "CDCL 含意グラフ カット実験"
          }
  L.div_ [L.class_ "sn-cdcl-widget sn-cdcl-cut-demo"] $ do
    L.div_ [L.class_ "sn-cdcl-toolbar"] $ do
      L.span_ [L.class_ "sn-cdcl-hint"] "ドラッグで自由にカットを描画 / プリセット:"
      L.div_ [L.class_ "sn-cdcl-btn-group"] $ do
        presetBtn "A" "Cut A"
        presetBtn "B" "Cut B (非UIP)"
        presetBtn "2UIP" "2-UIP (7)"
        presetBtn "C" "Cut C (1-UIP)"
        L.button_
          [ L.type_ "button"
          , L.class_ "sn-w-btn sn-btn-ghost"
          , makeAttributes "data-sn-action" "clear"
          ]
          "クリア"
    svgCanvasHtml svgOpts (buildCutSvgBody pal strokePts verdict)
    renderCutVerdictCard verdict
  where
    presetBtn :: Text -> Text -> Html ()
    presetBtn key lbl =
      let activeCls =
            if st.activePreset == Just key then " sn-btn-active" else ""
       in L.button_
            [ L.type_ "button"
            , L.class_ ("sn-w-btn" <> activeCls)
            , makeAttributes "data-sn-action" ("preset-" <> key)
            ]
            (L.toHtml lbl)

-- | Precomputed trimmed endpoints for the 17 static implication-graph edges
-- so interactive dragging avoids redundant geometry work per frame.
data CutEdgeGeom = CutEdgeGeom
  { edgeKey :: !(Int, Int)
  , startPt :: !Point
  , endPt   :: !Point
  }

multistageEdgeGeoms :: [CutEdgeGeom]
multistageEdgeGeoms =
  [ let p0 = uNode.pos
        p1 = vNode.pos
        dir = unitOr (p1 .-. p0) (V2 1 0)
     in CutEdgeGeom
          { edgeKey = e
          , startPt = p0 .+^ 20 *^ dir
          , endPt = p1 .-^ 22 *^ dir
          }
  | e@(u, v) <- multistageEdges
  , Just uNode <- [Map.lookup u multistageNodeMap]
  , Just vNode <- [Map.lookup v multistageNodeMap]
  ]

buildCutSvgBody :: ThemePalette -> [Point] -> CutVerdict -> Svg.Element
buildCutSvgBody pal strokePts verdict =
  let (conflictSet, frontierSet, crossingSet, backwardSet) = case verdict of
        CutValid ca ->
          ( Set.fromList ca.conflictNodes
          , Set.fromList ca.frontierNodes
          , Set.fromList ca.crossingEdges
          , Set.empty
          )
        CutInvalid reasons ->
          let bads =
                [ e
                | CutHasBackwardEdge es <- toList reasons
                , e <- es
                ]
           in (Set.empty, Set.empty, Set.empty, Set.fromList bads)
        _ -> (Set.empty, Set.empty, Set.empty, Set.empty)
      strokeCol = case verdict of
        CutValid ca
          | ca.isFirstUIP -> pal.green
          | ca.isAsserting -> pal.purple
          | otherwise -> pal.amber
        CutInvalid _ -> pal.red
        CutIncomplete -> pal.amber
        _ -> pal.purple
      arrowMarker :: Text -> Text -> Svg.Element
      arrowMarker mid col =
        Svg.marker_
          [ Svg.Id_ <<- mid
          , Svg.ViewBox_ <<- "0 0 10 10"
          , Svg.RefX_ <<- "8.5"
          , Svg.RefY_ <<- "5"
          , Svg.MarkerWidth_ <<- "6.5"
          , Svg.MarkerHeight_ <<- "6.5"
          , Svg.Orient_ <<- "auto-start-reverse"
          ]
          ( Svg.path_
              [ Svg.D_ <<- "M 0 1.2 L 9.2 5 L 0 8.8 Z"
              , Svg.Fill_ <<- col
              ]
              :: Svg.Element
          )
      defsEl =
        Svg.defs_
          []
          ( arrowMarker "sn-cut-arr-muted" pal.muted
              <> arrowMarker "sn-cut-arr-cross" pal.purple
              <> arrowMarker "sn-cut-arr-bad" pal.red
          )
      bgFrame =
        Svg.rect_
          [ Svg.X_ <<- "4"
          , Svg.Y_ <<- "4"
          , Svg.Width_ <<- "632"
          , Svg.Height_ <<- "302"
          , Svg.Rx_ <<- "12"
          , Svg.Fill_ <<- pal.surface
          , Svg.Stroke_ <<- pal.border
          , Svg.Stroke_width_ <<- "1.2"
          ]
      legend =
        Svg.text_
          [ Svg.X_ <<- "18"
          , Svg.Y_ <<- "22"
          , Svg.Font_size_ <<- "11"
          , Svg.Fill_ <<- pal.muted
          ]
          (Svg.toElement ("黒: 過去の決定 (L1〜L3) ／ 白: 現レベル (L4, 4が決定) ／ 赤: 矛盾 (12, ¬12)" :: Text))
      renderEdge eg =
        let isBad = Set.member eg.edgeKey backwardSet
            isCross = Set.member eg.edgeKey crossingSet
            (col, sw, markerUrl, dashAttrs)
              | isBad =
                  ( pal.red
                  , "3.2"
                  , "url(#sn-cut-arr-bad)"
                  , [Svg.Stroke_dasharray_ <<- "5 3"]
                  )
              | isCross = (pal.purple, "2.8", "url(#sn-cut-arr-cross)", [])
              | otherwise = (pal.muted, "1.6", "url(#sn-cut-arr-muted)", [])
         in Svg.line_
              ( [ Svg.X1_ <<- fmtD (pointX eg.startPt)
                , Svg.Y1_ <<- fmtD (pointY eg.startPt)
                , Svg.X2_ <<- fmtD (pointX eg.endPt)
                , Svg.Y2_ <<- fmtD (pointY eg.endPt)
                , Svg.Stroke_ <<- col
                , Svg.Stroke_width_ <<- sw
                , Svg.Marker_end_ <<- markerUrl
                ]
                  <> dashAttrs
              )
      edgesEl = mconcat (map renderEdge multistageEdgeGeoms)
      curveEl =
        case strokePts of
          (_ : _ : _) ->
            let ptsTxt =
                  T.unwords
                    [fmtD px <> "," <> fmtD py | Point px py <- strokePts]
                openEndMarkers =
                  case (verdict, strokePts, reverse strokePts) of
                    (CutIncomplete, p0 : _, pN : _) ->
                      let allSegs = zip strokePts (drop 1 strokePts)
                          trappedPts =
                            [ ep
                            | (ep, otherSegs) <-
                                [(p0, drop 1 allSegs), (pN, dropLast allSegs)]
                            , escapeToOuterFrame ep otherSegs == Nothing
                            ]
                       in mconcat
                            [ Svg.circle_
                                [ Svg.Cx_ <<- fmtD ex
                                , Svg.Cy_ <<- fmtD ey
                                , Svg.R_ <<- "5"
                                , Svg.Fill_ <<- pal.bg
                                , Svg.Stroke_ <<- pal.amber
                                , Svg.Stroke_width_ <<- "2.5"
                                ]
                            | Point ex ey <- trappedPts
                            ]
                    _ -> mempty
             in Svg.polyline_
                  [ Svg.Points_ <<- ptsTxt
                  , Svg.Fill_ <<- "none"
                  , Svg.Stroke_ <<- strokeCol
                  , Svg.Stroke_width_ <<- "3.5"
                  , Svg.Stroke_linecap_ <<- "round"
                  , Svg.Stroke_linejoin_ <<- "round"
                  , Svg.Stroke_dasharray_ <<- "8 5"
                  ]
                  <> openEndMarkers
          _ -> mempty
      renderNode n =
        let isConflictSide = Set.member n.lit conflictSet
            isFrontier = Set.member n.lit frontierSet
            (fillCol, strokeNodeCol, txtCol)
              | n.isConflict = (pal.red, pal.red, "#ffffff")
              | n.level < 4 = (pal.fg, pal.fg, pal.bg)
              | isConflictSide = ("#fff1f2", pal.red, pal.fg)
              | otherwise =
                  (pal.bg, if n.isDecision then pal.accent else pal.fg, pal.fg)
            Point nx ny = n.pos
            cx = fmtD nx
            cy = fmtD ny
            halo =
              if isFrontier
                then
                  Svg.circle_
                    [ Svg.Cx_ <<- cx
                    , Svg.Cy_ <<- cy
                    , Svg.R_ <<- "24"
                    , Svg.Fill_ <<- pal.amber
                    , Svg.Fill_opacity_ <<- "0.35"
                    , Svg.Stroke_ <<- pal.amber
                    , Svg.Stroke_width_ <<- "2"
                    ]
                else mempty
            body =
              Svg.circle_
                [ Svg.Cx_ <<- cx
                , Svg.Cy_ <<- cy
                , Svg.R_ <<- "18.5"
                , Svg.Fill_ <<- fillCol
                , Svg.Stroke_ <<- strokeNodeCol
                , Svg.Stroke_width_ <<- if n.isDecision then "2.6" else "1.8"
                ]
                <> Svg.text_
                  [ Svg.X_ <<- cx
                  , Svg.Y_ <<- fmtD (ny + 4.5)
                  , Svg.Text_anchor_ <<- "middle"
                  , Svg.Font_size_ <<- "13.5"
                  , Svg.Font_weight_ <<- "700"
                  , Svg.Fill_ <<- txtCol
                  ]
                  (Svg.toElement n.label)
            lvlBadge =
              if n.isDecision
                then
                  Svg.text_
                    [ Svg.X_ <<- cx
                    , Svg.Y_ <<- fmtD (ny + 32)
                    , Svg.Text_anchor_ <<- "middle"
                    , Svg.Font_size_ <<- "10"
                    , Svg.Fill_ <<- pal.muted
                    ]
                    (Svg.toElement ("L" <> T.pack (show n.level)))
                else mempty
         in halo <> body <> lvlBadge
      nodesEl = mconcat (map renderNode multistageNodes)
   in defsEl <> bgFrame <> legend <> edgesEl <> curveEl <> nodesEl

renderCutVerdictCard :: CutVerdict -> Html ()
renderCutVerdictCard = \case
  CutEmpty ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"]
      "グラフ上に線をドラッグして原因側と矛盾側を分断してみてください。"
  CutTooShort ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"]
      "もう少し長い線を引いてグラフを横断させてください。"
  CutIncomplete ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-incomplete"] $ do
      L.span_ [L.class_ "sn-badge sn-badge-warn"] "… カット未完成"
      " "
      L.span_
        "まだ完成していません。線の両端がグラフの外側（辺・頂点の外）へ抜けるまで伸ばすか、閉じたループにしてください。"
  CutInvalid (reason :| []) ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-invalid"] $ do
      L.span_ [L.class_ "sn-badge sn-badge-bad"] "✗ カット不成立"
      " "
      L.span_ (renderInvalidReason reason)
  CutInvalid reasons ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-invalid"] $ do
      L.span_
        [L.class_ "sn-badge sn-badge-bad"]
        (L.toHtml ("✗ カット不成立（" <> T.pack (show (length reasons)) <> " 件の違反）"))
      L.ul_ [L.class_ "sn-cdcl-error-list"] $
        mapM_ (L.li_ . renderInvalidReason) (toList reasons)
  CutValid ca ->
    let (badgeCls, badgeText)
          | ca.isFirstUIP = ("sn-badge-best", "★ 1-UIP 学習節（最適単位節）" :: Text)
          | ca.isAsserting = ("sn-badge-uip", "✓ UIP 単位節")
          | otherwise = ("sn-badge-warn", "△ 有効なカット（非単位節・非 UIP）")
     in L.div_ [L.class_ "sn-cdcl-status sn-status-valid"] $ do
          L.div_ [L.class_ "sn-cdcl-status-row"] $ do
            L.span_ [L.class_ ("sn-badge " <> badgeCls)] (L.toHtml badgeText)
            L.span_ [L.class_ "sn-cdcl-clause-label"] $ do
              "学習節: "
              L.span_ [L.class_ "sn-clause-pill"] $ do
                "("
                commaList (map litHtml ca.learnedClause)
                ")"
          L.div_ [L.class_ "sn-cdcl-status-sub"] $ do
            case (ca.uipLiteral, ca.backjumpLevel) of
              (Just u, Just lvl) -> do
                "Backjump 先: "
                L.strong_ (L.toHtml ("レベル " <> T.pack (show lvl)))
                " → "
                litHtml (negate u)
                " を単位伝播！"
              _ ->
                "レベル 4 のリテラルが 2 個以上残るため、Backjump 直後に単位節になりません。"
            "（境界頂点: "
            commaList (map litHtml ca.frontierNodes)
            "）"

renderInvalidReason :: CutInvalidReason -> Html ()
renderInvalidReason = \case
  CutSplitsConflict -> do
    "矛盾対 "
    L.strong_ "12"
    " と "
    L.strong_ "¬12"
    " が同じ側（衝突側）に入っていません。"
  CutExcludesDecision lits -> do
    "決定リテラル（"
    commaList (map litHtml lits)
    "）が衝突側に入っています（原因側に残す必要あり）。"
  CutHasBackwardEdge edges -> do
    "衝突側→原因側の逆向き辺（"
    commaList
      [ litHtml u >> " → " >> litHtml v
      | (u, v) <- take 3 edges
      ]
    "）があります。"
  CutNoCrossing ->
    "原因側と衝突側を跨ぐ辺がありません。"

--------------------------------------------------------------------------------
-- Demo 2: 1-UIP Iterative Resolution Animation (CDCLResolutionDemo)
--------------------------------------------------------------------------------

data ResDemoState = ResDemoState
  { step      :: !Int
  , lastClick :: !Int
  }
  deriving stock (Show, Eq)

-- | Animated 5-step walkthrough of iterative resolution deriving the 1-UIP
-- learned clause @(-2, -10)@, built with @diagrams-lib@ + @lucid2@.
cdclResolutionDemoMSF :: WidgetProps -> WidgetMSF Text
cdclResolutionDemoMSF _wp =
  statefulWidget (ResDemoState 0 0) $ \frame -> do
    modify' $ \st0 ->
      let stAfterClick =
            if frame.click /= st0.lastClick
              then ResDemoState (clampStep frame.click) frame.click
              else st0
       in foldl applyResEvent stAfterClick frame.events
    st1 <- get
    pure (renderHtml (renderResolutionDemoHtml frame.palette st1.step))

clampStep :: Int -> Int
clampStep n = max 0 (min 4 n)

applyResEvent :: ResDemoState -> WidgetEvent -> ResDemoState
applyResEvent st = \case
  WEAction "prev" -> st{step = clampStep (st.step - 1)}
  WEAction "next" -> st{step = clampStep (st.step + 1)}
  WEAction "step-0" -> st{step = 0}
  WEAction "step-1" -> st{step = 1}
  WEAction "step-2" -> st{step = 2}
  WEAction "step-3" -> st{step = 3}
  WEAction "step-4" -> st{step = 4}
  _ -> st

renderResolutionDemoHtml :: ThemePalette -> Int -> Html ()
renderResolutionDemoHtml pal step = do
  let graphEl =
        renderDiagram
          ( (canvasSvgOptions 640 310)
              { fit = SvgFitWidth (Just 250)
              , cssClass = "sn-cdcl-svg sn-cdcl-res-svg"
              , ariaLabel = Just "1-UIP 導出アニメーション"
              }
          )
          (buildResolutionDiagram pal step)
      stepPill :: Int -> Text -> Html ()
      stepPill idx lbl =
        let cls = if step == idx then " sn-btn-active" else ""
         in L.button_
              [ L.type_ "button"
              , L.class_ ("sn-w-btn" <> cls)
              , makeAttributes "data-sn-action" ("step-" <> T.pack (show idx))
              ]
              (L.toHtml (lbl :: Text))
  L.div_ [L.class_ "sn-cdcl-widget sn-cdcl-res-demo"] $ do
    L.div_ [L.class_ "sn-cdcl-toolbar"] $
      L.div_ [L.class_ "sn-cdcl-btn-group"] $ do
        L.button_
          [L.type_ "button", L.class_ "sn-w-btn", makeAttributes "data-sn-action" "prev"]
          "← 前"
        stepPill 0 "0. 矛盾"
        stepPill 1 "1. 導出① (12)"
        stepPill 2 "2. L4 が2個"
        stepPill 3 "3. 導出② (11)"
        stepPill 4 "4. 1-UIP 完成"
        L.button_
          [L.type_ "button", L.class_ "sn-w-btn", makeAttributes "data-sn-action" "next"]
          "次 →"
    L.div_ [L.class_ "sn-cdcl-res-grid"] $ do
      L.div_ [L.class_ "sn-cdcl-res-graph"] (svgToHtml graphEl)
      L.div_ [L.class_ "sn-cdcl-res-steps"] (renderResolutionPanel step)

buildResolutionDiagram :: ThemePalette -> Int -> SlideDiagram
buildResolutionDiagram pal step =
  let highlightedNodes :: Map Int (Colour Double)
      highlightedNodes = case step of
        0 -> Map.fromList [(12, parseCssColour pal.red), (-12, parseCssColour pal.red)]
        1 ->
          Map.fromList
            [ (12, parseCssColour pal.red)
            , (-12, parseCssColour pal.red)
            , (11, parseCssColour pal.amber)
            , (10, parseCssColour pal.amber)
            , (2, parseCssColour pal.amber)
            ]
        2 ->
          Map.fromList
            [ (2, parseCssColour pal.amber)
            , (10, parseCssColour pal.amber)
            , (11, parseCssColour pal.amber)
            ]
        3 ->
          Map.fromList
            [ (11, parseCssColour pal.red)
            , (2, parseCssColour pal.amber)
            , (10, parseCssColour pal.green)
            ]
        _ ->
          Map.fromList
            [ (2, parseCssColour pal.green)
            , (10, parseCssColour pal.green)
            ]
      highlightedEdges :: Set (Int, Int)
      highlightedEdges = case step of
        0 -> Set.fromList [(2, -12), (10, -12), (11, 12)]
        1 -> Set.fromList [(2, -12), (10, -12), (11, 12)]
        2 -> Set.fromList [(10, 11), (10, -12), (2, -12)]
        3 -> Set.fromList [(10, 11), (10, -12), (2, -12)]
        _ -> Set.fromList [(2, -12), (10, -12), (10, 11)]
      bgFrame =
        D.roundedRect 632 302 12
          # D.fc (parseCssColour pal.surface)
          # D.lc (parseCssColour pal.border)
          # D.lwL 1.2
          # D.moveTo (D.p2 (320, -155))
      edgesDia =
        mconcat
          [ diagGraphEdge pal (Set.member e highlightedEdges) False uNode vNode
          | e@(u, v) <- multistageEdges
          , Just uNode <- [Map.lookup u multistageNodeMap]
          , Just vNode <- [Map.lookup v multistageNodeMap]
          ]
      uipCutLine =
        if step >= 4
          then
            D.fromVertices (map toDiagPt presetCutC)
              # D.lc (parseCssColour pal.green)
              # D.lwL 3.5
              # D.dashingL [8, 5] 0
          else mempty
      nodesDia =
        mconcat
          [ diagResNode pal (Map.lookup n.lit highlightedNodes) n
          | n <- multistageNodes
          ]
   in nodesDia <> uipCutLine <> edgesDia <> bgFrame

renderResolutionPanel :: Int -> Html ()
renderResolutionPanel step = do
  resCard
    (if step == 0 then "sn-res-current" else "sn-res-done")
    "開始: 矛盾節 & 12 の理由節"
    $ do
      clauseHtml [litChip False (-2), litChip False (-10), litChip (step == 1) (-12)]
      L.span_ [L.class_ "sn-res-op"] "＋"
      clauseHtml [litChip (step == 1) 12, litChip False (-11)]
  if step >= 1
    then
      resCard
        (if step == 1 || step == 2 then "sn-res-current" else "sn-res-done")
        "導出①: 12 と ¬12 を消去"
        $ do
          L.div_ [L.class_ "sn-res-rule"] $ do
            clauseHtml [litChip False (-2), litChip False (-10), litChip True (-12)]
            " × "
            clauseHtml [litChip False (-11), litChip True 12]
            L.hr_ [L.class_ "sn-res-bar"]
            clauseHtml
              [ litChip False (-2)
              , litChip (step >= 2) (-10)
              , litChip (step >= 2) (-11)
              ]
          if step == 2
            then
              L.div_ [L.class_ "sn-res-note"] $ do
                "レベル 4 のリテラルが "
                L.strong_ "2 個"
                "（¬10, ¬11）→ まだ 1-UIP ではない！直近の 11 を展開"
            else pure ()
    else pure ()
  if step >= 3
    then
      resCard
        (if step == 3 || step == 4 then "sn-res-current" else "sn-res-done")
        "導出②: 11 の理由節 (¬10, 11) で 11 を消去"
        $ do
          L.div_ [L.class_ "sn-res-rule"] $ do
            clauseHtml [litChip False (-2), litChip False (-10), litChip True (-11)]
            " × "
            clauseHtml [litChip False (-10), litChip True 11]
            L.hr_ [L.class_ "sn-res-bar"]
            L.div_ [L.class_ "sn-res-final"] $
              clauseHtml [litChipSuccess (-2), litChipSuccess (-10)]
          if step >= 4
            then
              L.div_ [L.class_ "sn-res-note sn-res-success"] $ do
                "★ レベル 4 は "
                L.strong_ "¬10 のみ 1 個"
                " → 1-UIP 学習節完成！レベル 2 へ Backjump し ¬10 を伝播"
            else pure ()
    else pure ()
  where
    resCard :: Text -> Text -> Html () -> Html ()
    resCard activeCls title body =
      L.div_ [L.class_ ("sn-res-card " <> activeCls)] $ do
        L.div_ [L.class_ "sn-res-title"] (L.toHtml (title :: Text))
        L.div_ [L.class_ "sn-res-body"] body

clauseHtml :: [Html ()] -> Html ()
clauseHtml chips =
  L.span_ [L.class_ "sn-res-clause"] $ do
    "("
    commaList chips
    ")"

litChip :: Bool -> Int -> Html ()
litChip pivot l =
  L.span_
    [L.class_ ("sn-lit-chip" <> if pivot then " sn-lit-pivot" else "")]
    (litHtml l)

litChipSuccess :: Int -> Html ()
litChipSuccess l = L.span_ [L.class_ "sn-lit-chip sn-lit-uip"] (litHtml l)

--------------------------------------------------------------------------------
-- Demo 3: Interactive Tseitin AST <-> CNF Bidirectional Hover (TseitinCnfDemo)
--------------------------------------------------------------------------------

data TseitinState = TseitinState
  { hovered :: !(Maybe Text)
  , pinned  :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

-- | Interactive Tseitin transformation explorer for @¬(P ∧ Q) ∨ R@, built
-- with typed @svg-builder@ (for per-node @data-sn-hover@ / @data-sn-action@)
-- and @lucid2@.
tseitinCnfDemoMSF :: WidgetProps -> WidgetMSF Text
tseitinCnfDemoMSF _wp =
  statefulWidget (TseitinState Nothing Nothing) $ \frame -> do
    modify' (\st0 -> foldl applyTseitinEvent st0 frame.events)
    st1 <- get
    let active = case st1.hovered of
          Just h  -> Just h
          Nothing -> st1.pinned
    pure (renderHtml (renderTseitinDemoHtml frame.palette active st1.pinned))

applyTseitinEvent :: TseitinState -> WidgetEvent -> TseitinState
applyTseitinEvent st = \case
  WEHover mId -> st{hovered = mId}
  WEAction act ->
    case T.stripPrefix "pin:" act of
      Just nid ->
        if st.pinned == Just nid
          then st{pinned = Nothing}
          else st{pinned = Just nid}
      Nothing ->
        if act == "clear" then TseitinState Nothing Nothing else st
  _ -> st

data TseitinNodeSpec = TseitinNodeSpec
  { nid       :: !Text
  , title     :: !Text
  , symbol    :: !Text
  , pos       :: !Point
  , colorKey  :: !Text
  , equivDesc :: !Text
  }

tseitinNodes :: [TseitinNodeSpec]
tseitinNodes =
  [ TseitinNodeSpec "n0" "n₀" "∨" (Point 148 50) "green" "ルート真 + n₀ ↔ (n₁ ∨ R)"
  , TseitinNodeSpec "n1" "n₁" "¬" (Point 88 128) "blue" "n₁ ↔ ¬n₂"
  , TseitinNodeSpec "R" "R" "R" (Point 212 128) "purple" "命題変数 R（n₀ ↔ n₁ ∨ R に出現）"
  , TseitinNodeSpec "n2" "n₂" "∧" (Point 88 206) "amber" "n₂ ↔ (P ∧ Q)"
  , TseitinNodeSpec "P" "P" "P" (Point 46 278) "purple" "命題変数 P（n₂ ↔ P ∧ Q に出現）"
  , TseitinNodeSpec "Q" "Q" "Q" (Point 130 278) "purple" "命題変数 Q（n₂ ↔ P ∧ Q に出現）"
  ]

tseitinEdges :: [(Text, Text)]
tseitinEdges =
  [ ("n0", "n1")
  , ("n0", "R")
  , ("n1", "n2")
  , ("n2", "P")
  , ("n2", "Q")
  ]

data TseitinClauseGroup = TseitinClauseGroup
  { owner     :: !Text
  , equivText :: !Text
  , clauses   :: ![(Text, [Text])]
  }

tseitinClauseGroups :: [TseitinClauseGroup]
tseitinClauseGroups =
  [ TseitinClauseGroup
      "n0"
      "ルート & n₀ ↔ (n₁ ∨ R)"
      [ ("n₀", ["n0"])
      , ("(¬n₀ ∨ n₁ ∨ R)", ["n0", "n1", "R"])
      , ("(¬n₁ ∨ n₀)", ["n0", "n1"])
      , ("(¬R ∨ n₀)", ["n0", "R"])
      ]
  , TseitinClauseGroup
      "n1"
      "n₁ ↔ ¬n₂"
      [ ("(¬n₁ ∨ ¬n₂)", ["n1", "n2"])
      , ("(n₁ ∨ n₂)", ["n1", "n2"])
      ]
  , TseitinClauseGroup
      "n2"
      "n₂ ↔ (P ∧ Q)"
      [ ("(¬n₂ ∨ P)", ["n2", "P"])
      , ("(¬n₂ ∨ Q)", ["n2", "Q"])
      , ("(¬P ∨ ¬Q ∨ n₂)", ["n2", "P", "Q"])
      ]
  ]

renderTseitinAstSvg :: ThemePalette -> Maybe Text -> Svg.Element
renderTseitinAstSvg pal active =
  let nodeMap = Map.fromList [(n.nid, n) | n <- tseitinNodes]
      resolveColor key = case key of
        "green"  -> pal.green
        "blue"   -> pal.blue
        "amber"  -> pal.amber
        "purple" -> pal.purple
        _        -> pal.accent
      bgRect =
        Svg.rect_
          [ Svg.X_ <<- "4"
          , Svg.Y_ <<- "4"
          , Svg.Width_ <<- "268"
          , Svg.Height_ <<- "304"
          , Svg.Rx_ <<- "12"
          , Svg.Fill_ <<- pal.surface
          , Svg.Stroke_ <<- pal.border
          , Svg.Stroke_width_ <<- "1.2"
          ]
      hintTxt =
        Svg.text_
          [ Svg.X_ <<- "16"
          , Svg.Y_ <<- "24"
          , Svg.Font_size_ <<- "11"
          , Svg.Fill_ <<- pal.muted
          ]
          (Svg.toElement ("ノードにマウスオーバー（クリックで固定）" :: Text))
      edgeEls =
        mconcat
          [ let isHi = active == Just u || active == Just v
             in Svg.line_
                  [ Svg.X1_ <<- fmtD (pointX nu.pos)
                  , Svg.Y1_ <<- fmtD (pointY nu.pos)
                  , Svg.X2_ <<- fmtD (pointX nv.pos)
                  , Svg.Y2_ <<- fmtD (pointY nv.pos)
                  , Svg.Stroke_ <<- (if isHi then pal.accent else pal.border)
                  , Svg.Stroke_width_ <<- (if isHi then "3" else "2")
                  ]
          | (u, v) <- tseitinEdges
          , Just nu <- [Map.lookup u nodeMap]
          , Just nv <- [Map.lookup v nodeMap]
          ]
      nodeEls =
        mconcat
          [ let isActive = active == Just n.nid
                col = resolveColor n.colorKey
                fillCol = if isActive then col else pal.bg
                txtCol = if isActive then "#ffffff" else pal.fg
                rad = if n.nid `elem` ["P", "Q", "R"] then "20" else "22"
                Point nx ny = n.pos
                halo =
                  if isActive
                    then
                      Svg.circle_
                        [ Svg.Cx_ <<- fmtD nx
                        , Svg.Cy_ <<- fmtD ny
                        , Svg.R_ <<- "28"
                        , Svg.Fill_ <<- col
                        , Svg.Fill_opacity_ <<- "0.22"
                        ]
                    else mempty
                subTag =
                  if n.nid /= n.symbol
                    then
                      Svg.text_
                        [ Svg.X_ <<- fmtD (nx + 27)
                        , Svg.Y_ <<- fmtD (ny + 5)
                        , Svg.Font_size_ <<- "13"
                        , Svg.Font_weight_ <<- "700"
                        , Svg.Fill_ <<- col
                        ]
                        (Svg.toElement n.title)
                    else mempty
             in Svg.g_
                  [ Svg.Class_ <<- "sn-ts-node"
                  , Svg.makeAttribute "data-sn-hover" n.nid
                  , Svg.makeAttribute "data-sn-action" ("pin:" <> n.nid)
                  , Svg.Style_ <<- "cursor:pointer"
                  ]
                  ( halo
                      <> Svg.circle_
                        [ Svg.Cx_ <<- fmtD nx
                        , Svg.Cy_ <<- fmtD ny
                        , Svg.R_ <<- rad
                        , Svg.Fill_ <<- fillCol
                        , Svg.Stroke_ <<- col
                        , Svg.Stroke_width_ <<- (if isActive then "3" else "2")
                        ]
                      <> Svg.text_
                        [ Svg.X_ <<- fmtD nx
                        , Svg.Y_ <<- fmtD (ny + 6)
                        , Svg.Text_anchor_ <<- "middle"
                        , Svg.Font_size_ <<- "17"
                        , Svg.Font_weight_ <<- "700"
                        , Svg.Fill_ <<- txtCol
                        ]
                        (Svg.toElement n.symbol)
                      <> subTag
                  )
          | n <- tseitinNodes
          ]
   in svgCanvasElement
        ( (canvasSvgOptions 276 312)
            { fit = SvgFitWidth (Just 280)
            , cssClass = "sn-ts-svg"
            , ariaLabel = Just "Tseitin 構文木"
            }
        )
        (bgRect <> hintTxt <> edgeEls <> nodeEls)

renderTseitinDemoHtml
  :: ThemePalette -> Maybe Text -> Maybe Text -> Html ()
renderTseitinDemoHtml pal active pinned = do
  let nodeMap = Map.fromList [(n.nid, n) | n <- tseitinNodes]
      groupHtml :: TseitinClauseGroup -> Html ()
      groupHtml g =
        let groupActive = active == Just g.owner
            clauseChip :: (Text, [Text]) -> Html ()
            clauseChip (txt, refs) =
              let litHit = case active of
                    Just a  -> a == g.owner || a `elem` refs
                    Nothing -> False
                  dimmed = case active of
                    Just _  -> not litHit
                    Nothing -> False
                  cls =
                    "sn-ts-clause"
                      <> (if litHit then " sn-ts-clause-hi" else "")
                      <> (if dimmed then " sn-ts-clause-dim" else "")
               in L.span_
                    [ L.class_ cls
                    , makeAttributes "data-sn-hover" g.owner
                    , makeAttributes "data-sn-action" ("pin:" <> g.owner)
                    ]
                    (L.toHtml txt)
         in L.div_
              [ L.class_ ("sn-ts-group" <> if groupActive then " sn-ts-group-hi" else "")
              , makeAttributes "data-sn-hover" g.owner
              , makeAttributes "data-sn-action" ("pin:" <> g.owner)
              ]
              $ do
                L.div_ [L.class_ "sn-ts-group-head"] $
                  L.span_ [L.class_ "sn-ts-owner"] (L.toHtml g.equivText)
                L.div_ [L.class_ "sn-ts-clauses"] $
                  sequence_
                    ( intersperse
                        (L.span_ [L.class_ "sn-ts-and"] " ∧ ")
                        (map clauseChip g.clauses)
                    )
  L.div_ [L.class_ "sn-cdcl-widget sn-ts-demo"] $ do
    L.div_ [L.class_ "sn-ts-grid"] $ do
      L.div_ [L.class_ "sn-ts-ast"] (svgToHtml (renderTseitinAstSvg pal active))
      L.div_ [L.class_ "sn-ts-cnf"] $ do
        L.div_ [L.class_ "sn-ts-cnf-title"] "対応する CNF 節（全 9 節）"
        mapM_ groupHtml tseitinClauseGroups
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"] $
      case active >>= (`Map.lookup` nodeMap) of
        Just n -> do
          "選択中 "
          L.strong_ (L.toHtml (n.title <> " (" <> n.symbol <> ")"))
          ": "
          L.toHtml n.equivDesc
          maybe (pure ()) (const (L.toHtml ("（クリックで固定解除）" :: Text))) pinned
        Nothing ->
          "各ノードまたは CNF の節にカーソルを合わせると、Tseitin 変換の対応関係がハイライトされます。"

--------------------------------------------------------------------------------
-- Supporting Diagrams Built with diagrams-lib + diagrams-svg
--------------------------------------------------------------------------------

-- | Small 6-node implication graph for @(-1, 2)(3, 4)(-5, -6)(-2, -5, 6)@,
-- built with @diagrams-lib@ + @diagrams-svg@.
renderCDCLSmallGraph :: WidgetProps -> WidgetFrame -> Text
renderCDCLSmallGraph wp frame =
  let pal = frame.palette
      showCut = Map.lookup "cut" wp.props == Just "true"
      nodes :: [ImplicationNode]
      nodes =
        [ ImplicationNode 3 "3" 2 True False (Point 76 64)
        , ImplicationNode 5 "5" 4 True False (Point 200 64)
        , ImplicationNode 6 "6" 4 False True (Point 324 64)
        , ImplicationNode 1 "1" 1 True False (Point 76 176)
        , ImplicationNode 2 "2" 4 False False (Point 200 176)
        , ImplicationNode (-6) "¬6" 4 False True (Point 324 176)
        ]
      nMap = Map.fromList [(n.lit, n) | n <- nodes]
      edges = [(5, 6), (1, 2), (2, 6), (2, -6)]
      crossing = Set.fromList [(5, 6), (1, 2)]
      bgFrame =
        D.roundedRect 392 232 12
          # D.fc (parseCssColour pal.surface)
          # D.lc (parseCssColour pal.border)
          # D.lwL 1.2
          # D.moveTo (D.p2 (200, -120))
      edgesDia =
        mconcat
          [ diagGraphEdge pal (showCut && Set.member e crossing) False uN vN
          | e@(u, v) <- edges
          , Just uN <- [Map.lookup u nMap]
          , Just vN <- [Map.lookup v nMap]
          ]
      cutDia =
        if showCut
          then
            D.fromVertices [D.p2 (262, -20), D.p2 (138, -220)]
              # D.lc (parseCssColour pal.purple)
              # D.lwL 3.5
              # D.dashingL [8, 5] 0
              <> diagramText "reason side"
                # D.fontSizeL 12
                # D.fc (parseCssColour pal.purple)
                # canvasMoveTo 58 124
              <> diagramText "conflict side"
                # D.fontSizeL 12
                # D.fc (parseCssColour pal.red)
                # canvasMoveTo 332 124
          else mempty
      nodesDia =
        mconcat
          [ diagCutNode
              pal
              (showCut && n.lit `elem` [2, 6, -6])
              (showCut && n.lit `elem` [1, 5])
              n
          | n <- nodes
          ]
      dia = nodesDia <> cutDia <> edgesDia <> bgFrame
   in renderHtml $
        renderDiagramHtml
          ( (canvasSvgOptions 400 240)
              { fit = SvgFitBox (Just 390) (Just 240)
              , cssClass = "sn-cdcl-svg sn-cdcl-small-svg"
              , ariaLabel = Just "含意グラフの例"
              }
          )
          dia

-- | 4×4 Sudoku variable grid (@d_11@ .. @d_44@) with 2×2 block borders,
-- built with @diagrams-lib@ + @diagrams-svg@.
renderSudokuGrid4x4 :: WidgetProps -> WidgetFrame -> Text
renderSudokuGrid4x4 _wp frame =
  let pal = frame.palette
      cellSize = 52 :: Double
      ox = 20 :: Double
      oy = 16 :: Double
      fgCol = parseCssColour pal.fg
      bdCol = parseCssColour pal.border
      bgCol = parseCssColour pal.bg
      bgSq =
        D.rect (4 * cellSize) (4 * cellSize)
          # D.fc bgCol
          # D.lw D.none
          # D.moveTo (D.p2 (ox + 2 * cellSize, -(oy + 2 * cellSize)))
      gridLines =
        mconcat
          [ let p = fromIntegral i * cellSize
                isBold = i `mod` 2 == 0
                sw = if isBold then 3 else 1.2
                col = if isBold then fgCol else bdCol
                vLine =
                  D.fromVertices
                    [D.p2 (ox + p, -oy), D.p2 (ox + p, -(oy + 4 * cellSize))]
                    # D.lc col
                    # D.lwL sw
                hLine =
                  D.fromVertices
                    [D.p2 (ox, -(oy + p)), D.p2 (ox + 4 * cellSize, -(oy + p))]
                    # D.lc col
                    # D.lwL sw
             in vLine <> hLine
          | i <- [0 .. 4 :: Int]
          ]
      cellLabels =
        mconcat
          [ let cx = ox + (fromIntegral c + 0.5) * cellSize
                cy = oy + (fromIntegral r + 0.52) * cellSize
                lbl = "d" <> show (r + 1) <> show (c + 1)
             in diagramText (T.pack lbl)
                  # D.fontSizeL 16
                  # D.fc fgCol
                  # canvasMoveTo cx cy
          | r <- [0 .. 3 :: Int]
          , c <- [0 .. 3 :: Int]
          ]
      dia = cellLabels <> gridLines <> bgSq
   in renderHtml $
        renderDiagramHtml
          ( (canvasSvgOptions 248 240)
              { fit = SvgFitBox (Just 230) (Just 240)
              , cssClass = "sn-sudoku-svg"
              , ariaLabel = Just "4x4 数独盤面"
              }
          )
          dia

-- | Full widget registry for the standalone CDCL deck (built-ins + CDCL demos).
cdclWidgets :: WidgetRegistry
cdclWidgets =
  Map.union
    ( Map.fromList
        [ ("CDCLCutDemo", cdclCutDemoMSF)
        , ("CDCLResolutionDemo", cdclResolutionDemoMSF)
        , ("TseitinCnfDemo", tseitinCnfDemoMSF)
        , ("CDCLSmallGraph", \wp -> arr (renderCDCLSmallGraph wp))
        , ("SudokuGrid4x4", \wp -> arr (renderSudokuGrid4x4 wp))
        ]
    )
    defaultWidgetRegistry

--------------------------------------------------------------------------------
-- Shared diagrams-lib & lucid2 Helpers
--------------------------------------------------------------------------------

toDiagPt :: Point -> D.P2 Double
toDiagPt (Point x y) = canvasPt x y

diagGraphEdge
  :: ThemePalette
  -> Bool
  -> Bool
  -> ImplicationNode
  -> ImplicationNode
  -> SlideDiagram
diagGraphEdge pal isCross isBad u v =
  let (col, sw, dashed)
        | isBad = (parseCssColour pal.red, 3.2, True)
        | isCross = (parseCssColour pal.purple, 2.8, False)
        | otherwise = (parseCssColour pal.muted, 1.6, False)
      baseShaft = mempty # D.lc col # D.lwL sw
      shaftSty = if dashed then baseShaft # D.dashingL [5, 3] 0 else baseShaft
      opts =
        D.with
          { D._headLength = D.local 9
          , D._headGap = D.local 21
          , D._tailGap = D.local 20
          , D._shaftStyle = shaftSty
          , D._headStyle = mempty # D.fc col # D.lc col
          }
   in D.arrowBetween' opts (toDiagPt u.pos) (toDiagPt v.pos)

diagCutNode
  :: ThemePalette -> Bool -> Bool -> ImplicationNode -> SlideDiagram
diagCutNode pal isConflictSide isFrontier n =
  let white = sRGB24 0xff 0xff 0xff
      softRose = sRGB24 0xff 0xf1 0xf2
      (fillCol, strokeCol, txtCol)
        | n.isConflict = (parseCssColour pal.red, parseCssColour pal.red, white)
        | n.level < 4 =
            (parseCssColour pal.fg, parseCssColour pal.fg, parseCssColour pal.bg)
        | isConflictSide =
            (softRose, parseCssColour pal.red, parseCssColour pal.fg)
        | otherwise =
            ( parseCssColour pal.bg
            , parseCssColour (if n.isDecision then pal.accent else pal.fg)
            , parseCssColour pal.fg
            )
      halo =
        if isFrontier
          then
            D.circle 24
              # D.fc (parseCssColour pal.amber)
              # D.opacity 0.35
              # D.lc (parseCssColour pal.amber)
              # D.lwL 2
          else mempty
      body =
        diagramText n.label
          # D.fontSizeL 13.5
          # D.bold
          # D.fc txtCol
          <> D.circle 18.5
            # D.fc fillCol
            # D.lc strokeCol
            # D.lwL (if n.isDecision then 2.6 else 1.8)
      lvlBadge =
        if n.isDecision
          then
            diagramText ("L" <> T.pack (show n.level))
              # D.fontSizeL 10
              # D.fc (parseCssColour pal.muted)
              # canvasMoveTo 0 29
          else mempty
   in (body <> halo <> lvlBadge) # D.moveTo (toDiagPt n.pos)

diagResNode
  :: ThemePalette -> Maybe (Colour Double) -> ImplicationNode -> SlideDiagram
diagResNode pal mHighlight n =
  let white = sRGB24 0xff 0xff 0xff
      paleRose = sRGB24 0xfe 0xe2 0xe2
      (fillCol, strokeCol, txtCol) = case mHighlight of
        Just hiCol -> (hiCol, hiCol, white)
        Nothing
          | n.isConflict ->
              (paleRose, parseCssColour pal.red, parseCssColour pal.red)
          | n.level < 4 ->
              (parseCssColour pal.fg, parseCssColour pal.fg, parseCssColour pal.bg)
          | otherwise ->
              ( parseCssColour pal.bg
              , parseCssColour (if n.isDecision then pal.accent else pal.fg)
              , parseCssColour pal.fg
              )
      halo = case mHighlight of
        Just hiCol ->
          D.circle 24.5
            # D.fc hiCol
            # D.opacity 0.25
            # D.lw D.none
        Nothing -> mempty
      body =
        diagramText n.label
          # D.fontSizeL 13.5
          # D.bold
          # D.fc txtCol
          <> D.circle 18.5
            # D.fc fillCol
            # D.lc strokeCol
            # D.lwL (if n.isDecision then 2.5 else 1.8)
   in (body <> halo) # D.moveTo (toDiagPt n.pos)

litHtml :: Int -> Html ()
litHtml n
  | n < 0 = L.span_ [L.class_ "sn-lit-bar"] (L.toHtml (show (abs n)))
  | otherwise = L.toHtml (show n)

commaList :: [Html ()] -> Html ()
commaList = sequence_ . intersperse ", "

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 1) v "")
