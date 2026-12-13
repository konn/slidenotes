{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Interactive CDCL SAT solver presentation widgets (implication-graph
-- freehand Cut playground, animated 1-UIP iterative resolution, bidirectional
-- Tseitin AST-to-CNF hover explorer, plus static helper diagrams).
--
-- All geometry, cut validation, learned-clause derivation, resolution steps,
-- and Tseitin clause mappings are 100% pure Haskell compiled to both native
-- GHC (for unit/property tests) and WebAssembly (for live slides).
module Slidenotes.FRP.CDCL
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

    -- * Interactive Dunai Widgets
  , cdclCutDemoMSF
  , cdclResolutionDemoMSF
  , tseitinCnfDemoMSF
  , renderCDCLSmallGraph
  , renderSudokuGrid4x4
  , cdclWidgetRegistry
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonadicStreamFunction (arr)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Numeric (showFFloat)

import Slidenotes.Core.Geometry (Point (..))
import Slidenotes.FRP.StepCanvas (statefulWidget)
import Slidenotes.FRP.Types
  ( ThemePalette (..)
  , WidgetEvent (..)
  , WidgetFrame (..)
  , WidgetMSF
  , WidgetProps (..)
  )

--------------------------------------------------------------------------------
-- Implication Graph Model & Pure Cut Validator
--------------------------------------------------------------------------------

-- | A vertex in a CDCL implication graph.
data ImplicationNode = ImplicationNode
  { lit :: !Int
  , label :: !Text
  , level :: !Int
  , isDecision :: !Bool
  , isConflict :: !Bool
  , pos :: !Point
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
  { reasonNodes :: ![Int]
  , conflictNodes :: ![Int]
  , frontierNodes :: ![Int]
  , crossingEdges :: ![(Int, Int)]
  , learnedClause :: ![Int]
  , isAsserting :: !Bool
  , isFirstUIP :: !Bool
  , uipLiteral :: !(Maybe Int)
  , backjumpLevel :: !(Maybe Int)
  }
  deriving stock (Show, Eq, Generic)

-- | Verdict produced by 'judgeImplicationCut'.
data CutVerdict
  = CutEmpty
  | CutTooShort
  | CutInvalid !CutInvalidReason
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

-- | Preset curve for Cut A: learned clause @(\\bar 1, \\bar 2, \\bar 3, \\bar 4)@.
presetCutA :: [Point]
presetCutA =
  [ Point 198 14
  , Point 198 110
  , Point 196 205
  , Point 196 296
  ]

-- | Preset curve for Cut B: learned clause @(\\bar 2, \\bar 7, \\bar 8)@ (non-UIP).
presetCutB :: [Point]
presetCutB =
  [ Point 446 14
  , Point 444 96
  , Point 392 124
  , Point 358 156
  , Point 354 296
  ]

-- | Preset curve for Cut C (1-UIP): learned clause @(\\bar 2, \\overline{10})@.
presetCutC :: [Point]
presetCutC =
  [ Point 520 14
  , Point 520 130
  , Point 518 220
  , Point 518 296
  ]

-- | Preset curve for the 2-UIP cut at vertex 7: learned clause @(\\bar 2, \\bar 7)@.
presetCut2UIP :: [Point]
presetCut2UIP =
  [ Point 362 14
  , Point 362 150
  , Point 362 296
  ]

-- | Classify whether a freehand curve (in the @640x310@ graph canvas) forms a
-- valid conflict cut of the multi-stage implication graph, and if so compute
-- its frontier, learned clause, UIP status, and backjump level.
judgeImplicationCut :: [Point] -> CutVerdict
judgeImplicationCut [] = CutEmpty
judgeImplicationCut [_] = CutTooShort
judgeImplicationCut pts
  | polyArcLength pts < 24 = CutTooShort
  | otherwise =
      let poly = buildPartitionPolygon pts
          sideOf p = pointInPolygon poly p
          side12 =
            maybe False (sideOf . (.pos)) (Map.lookup 12 multistageNodeMap)
          sideNeg12 =
            maybe False (sideOf . (.pos)) (Map.lookup (-12) multistageNodeMap)
       in if side12 /= sideNeg12
            then CutInvalid CutSplitsConflict
            else
              let conflictSet =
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
                  excludedDecisions =
                    [ n.lit
                    | n <- multistageNodes
                    , n.isDecision
                    , Set.member n.lit conflictSet
                    ]
                  backwardEdges =
                    [ (u, v)
                    | (u, v) <- multistageEdges
                    , Set.member u conflictSet
                    , Set.member v reasonSet
                    ]
                  crossing =
                    [ (u, v)
                    | (u, v) <- multistageEdges
                    , Set.member u reasonSet
                    , Set.member v conflictSet
                    ]
               in if not (null excludedDecisions)
                    then CutInvalid (CutExcludesDecision excludedDecisions)
                    else
                      if not (null backwardEdges)
                        then CutInvalid (CutHasBackwardEdge backwardEdges)
                        else
                          if null crossing
                            then CutInvalid CutNoCrossing
                            else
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
                                          targetLvl = foldl' max 0 otherLvls
                                       in (True, Just u, Just targetLvl)
                                    _ -> (False, Nothing, Nothing)
                                  learned = map negate frontier
                               in CutValid
                                    CutAnalysis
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
                                      , learnedClause = learned
                                      , isAsserting = isAssert
                                      , isFirstUIP =
                                          isAssert && uipLit == Just 10
                                      , uipLiteral = uipLit
                                      , backjumpLevel = bjLvl
                                      }

-- | Turn an open or nearly-closed polyline into a simple closed polygon that
-- cleanly partitions the @640x310@ graph plane into two sides.
buildPartitionPolygon :: [Point] -> [Point]
buildPartitionPolygon pts =
  case (pts, reverse pts) of
    (p0 : _, pN : _) ->
      let arcLen = polyArcLength pts
       in if dist p0 pN < 44 && arcLen > 140
            then pts
            else
              let center = Point 320 155
                  bigR = 2400
                  pAfterStart = firstFarPoint p0 18 pts pN
                  pBeforeEnd = firstFarPoint pN 18 (reverse pts) p0
                  dirStart = normalizeVec (subPt p0 pAfterStart) (Point 0 (-1))
                  dirEnd = normalizeVec (subPt pN pBeforeEnd) (Point 0 1)
                  farStart = addPt p0 (scalePt bigR dirStart)
                  farEnd = addPt pN (scalePt bigR dirEnd)
                  aEnd = atan2 (farEnd.y - center.y) (farEnd.x - center.x)
                  aStart = atan2 (farStart.y - center.y) (farStart.x - center.x)
                  delta = normalizePositiveAngle (aStart - aEnd)
                  steps = 16 :: Int
                  arcPts =
                    [ let t = fromIntegral i / fromIntegral steps
                          ang = aEnd + t * delta
                       in Point
                            (center.x + bigR * cos ang)
                            (center.y + bigR * sin ang)
                    | i <- [1 .. steps - 1]
                    ]
               in [farStart] <> pts <> [farEnd] <> arcPts
    _ -> pts

firstFarPoint :: Point -> Double -> [Point] -> Point -> Point
firstFarPoint origin minDist xs fallback =
  case dropWhile (\p -> dist origin p < minDist) xs of
    (p : _) -> p
    [] -> fallback

normalizePositiveAngle :: Double -> Double
normalizePositiveAngle a
  | a <= 0 = a + 2 * pi
  | a > 2 * pi = a - 2 * pi
  | otherwise = a

polyArcLength :: [Point] -> Double
polyArcLength [] = 0
polyArcLength [_] = 0
polyArcLength (p0 : rest) =
  snd (foldl' (\(prev, acc) cur -> (cur, acc + dist prev cur)) (p0, 0) rest)

dist :: Point -> Point -> Double
dist a b = sqrt ((a.x - b.x) ** 2 + (a.y - b.y) ** 2)

addPt :: Point -> Point -> Point
addPt a b = Point (a.x + b.x) (a.y + b.y)

subPt :: Point -> Point -> Point
subPt a b = Point (a.x - b.x) (a.y - b.y)

scalePt :: Double -> Point -> Point
scalePt s p = Point (s * p.x) (s * p.y)

normalizeVec :: Point -> Point -> Point
normalizeVec v fallback =
  let len = sqrt (v.x * v.x + v.y * v.y)
   in if len < 1e-6 then fallback else Point (v.x / len) (v.y / len)

-- | Standard even-odd ray-casting point-in-polygon test.
pointInPolygon :: [Point] -> Point -> Bool
pointInPolygon [] _ = False
pointInPolygon [_] _ = False
pointInPolygon poly@(pFirst : _) pt =
  let edges = zip poly (drop 1 poly <> [pFirst])
      crossings = length (filter (rayCrosses pt) edges)
   in odd crossings
  where
    rayCrosses q (a, b) =
      let condY = (a.y > q.y) /= (b.y > q.y)
          denom = b.y - a.y
          xCross = a.x + (q.y - a.y) * (b.x - a.x) / denom
       in condY && abs denom > 1e-12 && q.x < xCross

--------------------------------------------------------------------------------
-- Demo 1: Interactive Freehand Cut Playground (CDCLCutDemo)
--------------------------------------------------------------------------------

data CutDemoState = CutDemoState
  { stroke :: ![Point]
  , drawing :: !Bool
  , activePreset :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

-- | Interactive freehand implication-graph Cut playground.
-- Supports mouse/touch freehand drawing on the SVG canvas plus preset buttons
-- (@Cut A@, @Cut B@, @Cut C (1-UIP)@, @2-UIP (7)@, and @クリア@).
cdclCutDemoMSF :: WidgetProps -> WidgetMSF Text
cdclCutDemoMSF wp =
  let initialPreset = Map.lookup "preset" wp.props
      initStroke = case initialPreset of
        Just "A" -> presetCutA
        Just "B" -> presetCutB
        Just "C" -> presetCutC
        Just "2UIP" -> presetCut2UIP
        _ -> presetCutC
      initSt =
        CutDemoState
          { stroke = initStroke
          , drawing = False
          , activePreset = case initialPreset of
              Nothing -> Just "C"
              other -> other
          }
   in statefulWidget initSt $ \frame st0 ->
        let st1 = foldl' applyCutEvent st0 frame.events
         in (renderCutDemo frame.palette st1, st1)

applyCutEvent :: CutDemoState -> WidgetEvent -> CutDemoState
applyCutEvent st = \case
  WEPointerDown p ->
    CutDemoState{stroke = [p], drawing = True, activePreset = Nothing}
  WEPointerMove p
    | st.drawing ->
        let nextStroke = case reverse st.stroke of
              (lastP : _) | dist lastP p < 4 -> st.stroke
              _ -> st.stroke <> [p]
         in st{stroke = nextStroke}
    | otherwise -> st
  WEPointerUp ->
    st{drawing = False}
  WEAction act -> case act of
    "preset-A" -> CutDemoState presetCutA False (Just "A")
    "preset-B" -> CutDemoState presetCutB False (Just "B")
    "preset-C" -> CutDemoState presetCutC False (Just "C")
    "preset-2UIP" -> CutDemoState presetCut2UIP False (Just "2UIP")
    "clear" -> CutDemoState [] False Nothing
    _ -> st
  WEHover _ -> st

renderCutDemo :: ThemePalette -> CutDemoState -> Text
renderCutDemo pal st =
  let verdict = judgeImplicationCut st.stroke
      (reasonSet, conflictSet, frontierSet, crossingSet, backwardSet) =
        case verdict of
          CutValid ca ->
            ( Set.fromList ca.reasonNodes
            , Set.fromList ca.conflictNodes
            , Set.fromList ca.frontierNodes
            , Set.fromList ca.crossingEdges
            , Set.empty
            )
          CutInvalid (CutHasBackwardEdge bads) ->
            (Set.empty, Set.empty, Set.empty, Set.empty, Set.fromList bads)
          _ -> (Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)
      strokeColor = case verdict of
        CutValid ca
          | ca.isFirstUIP -> pal.green
          | ca.isAsserting -> pal.purple
          | otherwise -> pal.amber
        CutInvalid _ -> pal.red
        _ -> pal.purple
      svgEdges =
        T.concat
          [ renderGraphEdge
              pal
              (Set.member e crossingSet)
              (Set.member e backwardSet)
              uNode
              vNode
          | e@(u, v) <- multistageEdges
          , Just uNode <- [Map.lookup u multistageNodeMap]
          , Just vNode <- [Map.lookup v multistageNodeMap]
          ]
      svgNodes =
        T.concat
          [ renderCutNode
              pal
              (Set.member n.lit reasonSet)
              (Set.member n.lit conflictSet)
              (Set.member n.lit frontierSet)
              n
          | n <- multistageNodes
          ]
      svgCurve =
        if length st.stroke >= 2
          then
            "<path class=\"sn-cdcl-cut-stroke\" d=\""
              <> polylinePathD st.stroke
              <> "\" fill=\"none\" stroke=\""
              <> strokeColor
              <> "\" stroke-width=\"3.5\" stroke-dasharray=\"8 5\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
          else ""
      presetBtn key lbl =
        let activeCls =
              if st.activePreset == Just key then " sn-btn-active" else ""
         in "<button type=\"button\" class=\"sn-w-btn"
              <> activeCls
              <> "\" data-sn-action=\"preset-"
              <> key
              <> "\">"
              <> lbl
              <> "</button>"
      controlsHtml =
        "<div class=\"sn-cdcl-toolbar\">"
          <> "<span class=\"sn-cdcl-hint\">ドラッグで自由にカットを描画 / プリセット:</span>"
          <> "<div class=\"sn-cdcl-btn-group\">"
          <> presetBtn "A" "Cut A"
          <> presetBtn "B" "Cut B (非UIP)"
          <> presetBtn "2UIP" "2-UIP (7)"
          <> presetBtn "C" "Cut C (1-UIP)"
          <> "<button type=\"button\" class=\"sn-w-btn sn-btn-ghost\" data-sn-action=\"clear\">クリア</button>"
          <> "</div></div>"
      svgHtml =
        "<svg class=\"sn-cdcl-svg sn-cdcl-drawable\" data-sn-canvas=\"1\" viewBox=\"0 0 640 310\" role=\"img\" aria-label=\"CDCL 含意グラフ カット実験\">"
          <> svgArrowDefs pal
          <> "<rect x=\"4\" y=\"4\" width=\"632\" height=\"302\" rx=\"12\" fill=\""
          <> pal.surface
          <> "\" stroke=\""
          <> pal.border
          <> "\" stroke-width=\"1.2\"/>"
          <> "<text x=\"18\" y=\"24\" font-size=\"11\" fill=\""
          <> pal.muted
          <> "\">黒: 過去の決定レベル (L1〜L3) ／ 白: 現レベル (L4, 4が決定) ／ 赤: 矛盾 (12, ¬12)</text>"
          <> svgEdges
          <> svgCurve
          <> svgNodes
          <> "</svg>"
      statusHtml = renderCutVerdictCard verdict
   in "<div class=\"sn-cdcl-widget sn-cdcl-cut-demo\">"
        <> controlsHtml
        <> svgHtml
        <> statusHtml
        <> "</div>"

renderCutVerdictCard :: CutVerdict -> Text
renderCutVerdictCard = \case
  CutEmpty ->
    "<div class=\"sn-cdcl-status sn-status-idle\">グラフ上に線をドラッグして原因側と矛盾側を分断してみてください。</div>"
  CutTooShort ->
    "<div class=\"sn-cdcl-status sn-status-idle\">もう少し長い線を引いてグラフを横断させてください。</div>"
  CutInvalid reason ->
    let msg = case reason of
          CutSplitsConflict ->
            "矛盾対 <strong>12</strong> と <strong>¬12</strong> が同じ側（衝突側）に入っていません。"
          CutExcludesDecision lits ->
            "決定リテラル（"
              <> T.intercalate ", " (map renderLitHtml lits)
              <> "）が衝突側に入ってしまっています。決定頂点は原因側に残してください。"
          CutHasBackwardEdge edges ->
            "衝突側から原因側への逆向き辺（"
              <> T.intercalate
                ", "
                [ renderLitHtml u <> " → " <> renderLitHtml v
                | (u, v) <- take 3 edges
                ]
              <> "）があります。有向カットではありません。"
          CutNoCrossing ->
            "原因側と衝突側を跨ぐ辺がありません。グラフの辺を横切るように線を引いてください。"
     in "<div class=\"sn-cdcl-status sn-status-invalid\">"
          <> "<span class=\"sn-badge sn-badge-bad\">✗ カット不成立</span> "
          <> "<span>"
          <> msg
          <> "</span></div>"
  CutValid ca ->
    let (badgeCls, badgeText)
          | ca.isFirstUIP = ("sn-badge-best", "★ 1-UIP 学習節（最適単位節）")
          | ca.isAsserting = ("sn-badge-uip", "✓ UIP 単位節")
          | otherwise = ("sn-badge-warn", "△ 有効なカット（非単位節・非 UIP）")
        clauseHtml =
          "<span class=\"sn-clause-pill\">("
            <> T.intercalate ", " (map renderLitHtml ca.learnedClause)
            <> ")</span>"
        bjText = case (ca.uipLiteral, ca.backjumpLevel) of
          (Just u, Just lvl) ->
            "Backjump 先: <strong>レベル "
              <> T.pack (show lvl)
              <> "</strong> → "
              <> renderLitHtml (negate u)
              <> " を単位伝播！"
          _ ->
            "レベル 4 のリテラルが 2 個以上残るため、Backjump 直後に単位節になりません。"
     in "<div class=\"sn-cdcl-status sn-status-valid\">"
          <> "<div class=\"sn-cdcl-status-row\">"
          <> "<span class=\"sn-badge "
          <> badgeCls
          <> "\">"
          <> badgeText
          <> "</span>"
          <> "<span class=\"sn-cdcl-clause-label\">学習節: "
          <> clauseHtml
          <> "</span></div>"
          <> "<div class=\"sn-cdcl-status-sub\">"
          <> bjText
          <> "（境界頂点: "
          <> T.intercalate ", " (map renderLitHtml ca.frontierNodes)
          <> "）</div></div>"

--------------------------------------------------------------------------------
-- Demo 2: 1-UIP Iterative Resolution Animation (CDCLResolutionDemo)
--------------------------------------------------------------------------------

data ResDemoState = ResDemoState
  { step :: !Int
  , lastClick :: !Int
  }
  deriving stock (Show, Eq)

-- | Animated 5-step walkthrough of iterative resolution deriving the 1-UIP
-- learned clause @(\\bar 2, \\overline{10})@, synchronized with both slide
-- clicks and interactive step buttons.
cdclResolutionDemoMSF :: WidgetProps -> WidgetMSF Text
cdclResolutionDemoMSF _wp =
  statefulWidget (ResDemoState 0 0) $ \frame st0 ->
    let stAfterClick =
          if frame.click /= st0.lastClick
            then ResDemoState (clampStep frame.click) frame.click
            else st0
        st1 = foldl' applyResEvent stAfterClick frame.events
     in (renderResolutionDemo frame.palette st1.step, st1)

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

renderResolutionDemo :: ThemePalette -> Int -> Text
renderResolutionDemo pal step =
  let highlightedNodes :: Map Int Text
      highlightedNodes = case step of
        0 -> Map.fromList [(12, pal.red), (-12, pal.red)]
        1 ->
          Map.fromList
            [ (12, pal.red)
            , (-12, pal.red)
            , (11, pal.amber)
            , (10, pal.amber)
            , (2, pal.amber)
            ]
        2 -> Map.fromList [(2, pal.amber), (10, pal.amber), (11, pal.amber)]
        3 -> Map.fromList [(11, pal.red), (2, pal.amber), (10, pal.green)]
        _ -> Map.fromList [(2, pal.green), (10, pal.green)]
      highlightedEdges :: Set (Int, Int)
      highlightedEdges = case step of
        0 -> Set.fromList [(2, -12), (10, -12), (11, 12)]
        1 -> Set.fromList [(2, -12), (10, -12), (11, 12)]
        2 -> Set.fromList [(10, 11), (10, -12), (2, -12)]
        3 -> Set.fromList [(10, 11), (10, -12), (2, -12)]
        _ -> Set.fromList [(2, -12), (10, -12), (10, 11)]
      svgEdges =
        T.concat
          [ renderGraphEdge
              pal
              (Set.member e highlightedEdges)
              False
              uNode
              vNode
          | e@(u, v) <- multistageEdges
          , Just uNode <- [Map.lookup u multistageNodeMap]
          , Just vNode <- [Map.lookup v multistageNodeMap]
          ]
      svgNodes =
        T.concat
          [ renderResNode pal (Map.lookup n.lit highlightedNodes) n
          | n <- multistageNodes
          ]
      uipCutLine =
        if step >= 4
          then
            "<path class=\"sn-cdcl-cut-stroke\" d=\""
              <> polylinePathD presetCutC
              <> "\" fill=\"none\" stroke=\""
              <> pal.green
              <> "\" stroke-width=\"3.5\" stroke-dasharray=\"8 5\"/>"
          else ""
      graphSvg =
        "<svg class=\"sn-cdcl-svg sn-cdcl-res-svg\" viewBox=\"0 0 640 310\" role=\"img\" aria-label=\"1-UIP 導出アニメーション\">"
          <> svgArrowDefs pal
          <> "<rect x=\"4\" y=\"4\" width=\"632\" height=\"302\" rx=\"12\" fill=\""
          <> pal.surface
          <> "\" stroke=\""
          <> pal.border
          <> "\" stroke-width=\"1.2\"/>"
          <> svgEdges
          <> uipCutLine
          <> svgNodes
          <> "</svg>"
      stepPill idx lbl =
        let cls = if step == idx then " sn-btn-active" else ""
         in "<button type=\"button\" class=\"sn-w-btn"
              <> cls
              <> "\" data-sn-action=\"step-"
              <> T.pack (show idx)
              <> "\">"
              <> lbl
              <> "</button>"
      controlsHtml =
        "<div class=\"sn-cdcl-toolbar\">"
          <> "<div class=\"sn-cdcl-btn-group\">"
          <> "<button type=\"button\" class=\"sn-w-btn\" data-sn-action=\"prev\">← 前</button>"
          <> stepPill 0 "0. 矛盾"
          <> stepPill 1 "1. 導出① (12)"
          <> stepPill 2 "2. L4 が2個"
          <> stepPill 3 "3. 導出② (11)"
          <> stepPill 4 "4. 1-UIP 完成"
          <> "<button type=\"button\" class=\"sn-w-btn\" data-sn-action=\"next\">次 →</button>"
          <> "</div></div>"
      derivationHtml = renderResolutionPanel step
   in "<div class=\"sn-cdcl-widget sn-cdcl-res-demo\">"
        <> controlsHtml
        <> "<div class=\"sn-cdcl-res-grid\">"
        <> "<div class=\"sn-cdcl-res-graph\">"
        <> graphSvg
        <> "</div>"
        <> "<div class=\"sn-cdcl-res-steps\">"
        <> derivationHtml
        <> "</div></div></div>"

renderResolutionPanel :: Int -> Text
renderResolutionPanel step =
  let card activeCls title body =
        "<div class=\"sn-res-card "
          <> activeCls
          <> "\"><div class=\"sn-res-title\">"
          <> title
          <> "</div><div class=\"sn-res-body\">"
          <> body
          <> "</div></div>"
      c0 =
        card
          (if step == 0 then "sn-res-current" else "sn-res-done")
          "開始: 矛盾節 &amp; 12 の理由節"
          ( clauseBox
              [ litChip False (-2)
              , litChip False (-10)
              , litChip (step == 1) (-12)
              ]
              <> "<span class=\"sn-res-op\">＋</span>"
              <> clauseBox [litChip (step == 1) 12, litChip False (-11)]
          )
      c1 =
        if step >= 1
          then
            card
              ( if step == 1 || step == 2
                  then "sn-res-current"
                  else "sn-res-done"
              )
              "導出①: 12 と ¬12 を消去"
              ( "<div class=\"sn-res-rule\">"
                  <> clauseBox
                    [ litChip False (-2)
                    , litChip False (-10)
                    , litChip True (-12)
                    ]
                  <> " &nbsp;×&nbsp; "
                  <> clauseBox [litChip False (-11), litChip True 12]
                  <> "<hr class=\"sn-res-bar\"/>"
                  <> clauseBox
                    [ litChip False (-2)
                    , litChip (step >= 2) (-10)
                    , litChip (step >= 2) (-11)
                    ]
                  <> "</div>"
                  <> ( if step == 2
                         then
                           "<div class=\"sn-res-note\">レベル 4 のリテラルが <strong>2 個</strong>（¬10, ¬11）→ まだ 1-UIP ではない！直近の 11 を展開</div>"
                         else ""
                     )
              )
          else ""
      c2 =
        if step >= 3
          then
            card
              ( if step == 3 || step == 4
                  then "sn-res-current"
                  else "sn-res-done"
              )
              "導出②: 11 の理由節 (¬10, 11) で 11 を消去"
              ( "<div class=\"sn-res-rule\">"
                  <> clauseBox
                    [ litChip False (-2)
                    , litChip False (-10)
                    , litChip True (-11)
                    ]
                  <> " &nbsp;×&nbsp; "
                  <> clauseBox [litChip False (-10), litChip True 11]
                  <> "<hr class=\"sn-res-bar\"/>"
                  <> "<div class=\"sn-res-final\">"
                  <> clauseBox [litChipSuccess (-2), litChipSuccess (-10)]
                  <> "</div></div>"
                  <> ( if step >= 4
                         then
                           "<div class=\"sn-res-note sn-res-success\">★ レベル 4 は <strong>¬10 のみ 1 個</strong> → 1-UIP 学習節完成！レベル 2 へ Backjump し ¬10 を伝播</div>"
                         else ""
                     )
              )
          else ""
   in c0 <> c1 <> c2

clauseBox :: [Text] -> Text
clauseBox chips =
  "<span class=\"sn-res-clause\">(" <> T.intercalate ", " chips <> ")</span>"

litChip :: Bool -> Int -> Text
litChip pivot l =
  "<span class=\"sn-lit-chip"
    <> (if pivot then " sn-lit-pivot" else "")
    <> "\">"
    <> renderLitHtml l
    <> "</span>"

litChipSuccess :: Int -> Text
litChipSuccess l =
  "<span class=\"sn-lit-chip sn-lit-uip\">" <> renderLitHtml l <> "</span>"

--------------------------------------------------------------------------------
-- Demo 3: Interactive Tseitin AST <-> CNF Bidirectional Hover (TseitinCnfDemo)
--------------------------------------------------------------------------------

data TseitinState = TseitinState
  { hovered :: !(Maybe Text)
  , pinned :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

-- | Interactive Tseitin transformation explorer for @¬(P ∧ Q) ∨ R@.
-- Hovering (or clicking to pin) any AST node highlights its corresponding
-- Tseitin equivalence and CNF clauses; hovering any CNF clause highlights its
-- originating AST node.
tseitinCnfDemoMSF :: WidgetProps -> WidgetMSF Text
tseitinCnfDemoMSF _wp =
  statefulWidget (TseitinState Nothing Nothing) $ \frame st0 ->
    let st1 = foldl' applyTseitinEvent st0 frame.events
        active = case st1.hovered of
          Just h -> Just h
          Nothing -> st1.pinned
     in (renderTseitinDemo frame.palette active st1.pinned, st1)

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
  { nid :: !Text
  , title :: !Text
  , symbol :: !Text
  , pos :: !Point
  , colorKey :: !Text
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
  { owner :: !Text
  , equivText :: !Text
  , clauses :: ![(Text, [Text])]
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

renderTseitinDemo :: ThemePalette -> Maybe Text -> Maybe Text -> Text
renderTseitinDemo pal active pinned =
  let nodeMap = Map.fromList [(n.nid, n) | n <- tseitinNodes]
      resolveColor key = case key of
        "green" -> pal.green
        "blue" -> pal.blue
        "amber" -> pal.amber
        "purple" -> pal.purple
        _ -> pal.accent
      edgeSvg =
        T.concat
          [ let isHi = active == Just u || active == Just v
                stroke = if isHi then pal.accent else pal.border
                sw = if isHi then "3" else "2"
             in "<line x1=\""
                  <> fmtD nu.pos.x
                  <> "\" y1=\""
                  <> fmtD nu.pos.y
                  <> "\" x2=\""
                  <> fmtD nv.pos.x
                  <> "\" y2=\""
                  <> fmtD nv.pos.y
                  <> "\" stroke=\""
                  <> stroke
                  <> "\" stroke-width=\""
                  <> sw
                  <> "\"/>"
          | (u, v) <- tseitinEdges
          , Just nu <- [Map.lookup u nodeMap]
          , Just nv <- [Map.lookup v nodeMap]
          ]
      nodeSvg =
        T.concat
          [ let isActive = active == Just n.nid
                col = resolveColor n.colorKey
                fill = if isActive then col else pal.bg
                txtCol = if isActive then "#ffffff" else pal.fg
                r = if n.nid `elem` ["P", "Q", "R"] then "20" else "22"
                halo =
                  if isActive
                    then
                      "<circle cx=\""
                        <> fmtD n.pos.x
                        <> "\" cy=\""
                        <> fmtD n.pos.y
                        <> "\" r=\"28\" fill=\""
                        <> col
                        <> "\" fill-opacity=\"0.22\"/>"
                    else ""
                subTag =
                  if n.nid /= n.symbol
                    then
                      "<text x=\""
                        <> fmtD (n.pos.x + 27)
                        <> "\" y=\""
                        <> fmtD (n.pos.y + 5)
                        <> "\" font-size=\"13\" font-weight=\"700\" fill=\""
                        <> col
                        <> "\">"
                        <> n.title
                        <> "</text>"
                    else ""
             in "<g class=\"sn-ts-node\" data-sn-hover=\""
                  <> n.nid
                  <> "\" data-sn-action=\"pin:"
                  <> n.nid
                  <> "\" style=\"cursor:pointer\">"
                  <> halo
                  <> "<circle cx=\""
                  <> fmtD n.pos.x
                  <> "\" cy=\""
                  <> fmtD n.pos.y
                  <> "\" r=\""
                  <> r
                  <> "\" fill=\""
                  <> fill
                  <> "\" stroke=\""
                  <> col
                  <> "\" stroke-width=\""
                  <> (if isActive then "3" else "2")
                  <> "\"/>"
                  <> "<text x=\""
                  <> fmtD n.pos.x
                  <> "\" y=\""
                  <> fmtD (n.pos.y + 6)
                  <> "\" text-anchor=\"middle\" font-size=\"17\" font-weight=\"700\" fill=\""
                  <> txtCol
                  <> "\">"
                  <> n.symbol
                  <> "</text>"
                  <> subTag
                  <> "</g>"
          | n <- tseitinNodes
          ]
      astSvg =
        "<svg class=\"sn-ts-svg\" viewBox=\"0 0 276 312\" role=\"img\" aria-label=\"Tseitin 構文木\">"
          <> "<rect x=\"4\" y=\"4\" width=\"268\" height=\"304\" rx=\"12\" fill=\""
          <> pal.surface
          <> "\" stroke=\""
          <> pal.border
          <> "\" stroke-width=\"1.2\"/>"
          <> "<text x=\"16\" y=\"24\" font-size=\"11\" fill=\""
          <> pal.muted
          <> "\">ノードにマウスオーバー（クリックで固定）</text>"
          <> edgeSvg
          <> nodeSvg
          <> "</svg>"
      groupHtml g =
        let groupActive = active == Just g.owner
            clauseChip (txt, refs) =
              let litHit = case active of
                    Just a -> a == g.owner || a `elem` refs
                    Nothing -> False
                  dimmed = case active of
                    Just _ -> not litHit
                    Nothing -> False
                  cls =
                    "sn-ts-clause"
                      <> (if litHit then " sn-ts-clause-hi" else "")
                      <> (if dimmed then " sn-ts-clause-dim" else "")
               in "<span class=\""
                    <> cls
                    <> "\" data-sn-hover=\""
                    <> g.owner
                    <> "\" data-sn-action=\"pin:"
                    <> g.owner
                    <> "\">"
                    <> txt
                    <> "</span>"
         in "<div class=\"sn-ts-group"
              <> (if groupActive then " sn-ts-group-hi" else "")
              <> "\" data-sn-hover=\""
              <> g.owner
              <> "\" data-sn-action=\"pin:"
              <> g.owner
              <> "\">"
              <> "<div class=\"sn-ts-group-head\">"
              <> "<span class=\"sn-ts-owner\">"
              <> g.equivText
              <> "</span></div>"
              <> "<div class=\"sn-ts-clauses\">"
              <> T.intercalate
                "<span class=\"sn-ts-and\"> ∧ </span>"
                (map clauseChip g.clauses)
              <> "</div></div>"
      infoText = case active >>= (`Map.lookup` nodeMap) of
        Just n ->
          "選択中 <strong>"
            <> n.title
            <> " ("
            <> n.symbol
            <> ")</strong>: "
            <> n.equivDesc
            <> maybe "" (const "（クリックで固定解除）") pinned
        Nothing ->
          "各ノードまたは CNF の節にカーソルを合わせると、Tseitin 変換の対応関係がハイライトされます。"
   in "<div class=\"sn-cdcl-widget sn-ts-demo\">"
        <> "<div class=\"sn-ts-grid\">"
        <> "<div class=\"sn-ts-ast\">"
        <> astSvg
        <> "</div>"
        <> "<div class=\"sn-ts-cnf\">"
        <> "<div class=\"sn-ts-cnf-title\">対応する CNF 節（全 9 節）</div>"
        <> T.concat (map groupHtml tseitinClauseGroups)
        <> "</div></div>"
        <> "<div class=\"sn-cdcl-status sn-status-idle\">"
        <> infoText
        <> "</div></div>"

--------------------------------------------------------------------------------
-- Static Helper Diagrams: Small 6-Node Implication Graph & 4x4 Sudoku Grid
--------------------------------------------------------------------------------

-- | Small 6-node implication graph used on Slides 13–14 (optionally with the
-- illustrative purple cut line when @cut="true"@).
renderCDCLSmallGraph :: WidgetProps -> WidgetFrame -> Text
renderCDCLSmallGraph wp frame =
  let pal = frame.palette
      showCut = Map.lookup "cut" wp.props == Just "true"
      nodes :: [ImplicationNode]
      nodes =
        [ ImplicationNode 1 "1" 1 True False (Point 68 58)
        , ImplicationNode 2 "2" 2 True False (Point 68 184)
        , ImplicationNode 3 "3" 3 True False (Point 192 58)
        , ImplicationNode 4 "4" 3 False False (Point 192 184)
        , ImplicationNode 5 "5" 3 False True (Point 332 58)
        , ImplicationNode (-5) "¬5" 3 False True (Point 332 184)
        ]
      nMap = Map.fromList [(n.lit, n) | n <- nodes]
      edges = [(1, 3), (2, 4), (2, -5), (3, 4), (3, 5), (4, 5)]
      crossing = Set.fromList [(2, 4), (2, -5), (3, 4), (3, 5)]
      cutSvg =
        if showCut
          then
            "<path d=\"M 250 18 C 232 95 142 125 130 226\" fill=\"none\" stroke=\""
              <> pal.purple
              <> "\" stroke-width=\"3.5\" stroke-dasharray=\"8 5\"/>"
              <> "<text x=\"18\" y=\"222\" font-size=\"12\" font-weight=\"700\" fill=\""
              <> pal.purple
              <> "\">原因側</text>"
              <> "<text x=\"288\" y=\"222\" font-size=\"12\" font-weight=\"700\" fill=\""
              <> pal.red
              <> "\">矛盾側</text>"
          else ""
   in "<svg class=\"sn-cdcl-svg sn-cdcl-small-svg\" viewBox=\"0 0 400 240\" role=\"img\" aria-label=\"含意グラフの例\">"
        <> svgArrowDefs pal
        <> "<rect x=\"4\" y=\"4\" width=\"392\" height=\"232\" rx=\"12\" fill=\""
        <> pal.surface
        <> "\" stroke=\""
        <> pal.border
        <> "\" stroke-width=\"1.2\"/>"
        <> T.concat
          [ renderGraphEdge pal (showCut && Set.member e crossing) False uN vN
          | e@(u, v) <- edges
          , Just uN <- [Map.lookup u nMap]
          , Just vN <- [Map.lookup v nMap]
          ]
        <> cutSvg
        <> T.concat
          [ renderCutNode
              pal
              (showCut && n.lit `elem` [1, 2, 3])
              (showCut && n.lit `elem` [4, 5, -5])
              (showCut && n.lit `elem` [2, 3])
              n
          | n <- nodes
          ]
        <> "</svg>"

-- | 4×4 Sudoku grid diagram matching the bonus slide in the CDCL deck.
renderSudokuGrid4x4 :: WidgetProps -> WidgetFrame -> Text
renderSudokuGrid4x4 _wp frame =
  let pal = frame.palette
      cells :: [((Int, Int), Int)]
      cells =
        [ ((0, 1), 1)
        , ((0, 2), 4)
        , ((1, 0), 3)
        , ((1, 3), 2)
        , ((2, 1), 3)
        , ((2, 3), 1)
        , ((3, 0), 1)
        , ((3, 2), 3)
        ]
      cellSize = 52 :: Double
      ox = 20 :: Double
      oy = 16 :: Double
      gridLines =
        T.concat
          [ let p = fromIntegral i * cellSize
                sw = if i `mod` 2 == 0 then "3" else "1.2"
                col = if i `mod` 2 == 0 then pal.fg else pal.border
             in "<line x1=\""
                  <> fmtD (ox + p)
                  <> "\" y1=\""
                  <> fmtD oy
                  <> "\" x2=\""
                  <> fmtD (ox + p)
                  <> "\" y2=\""
                  <> fmtD (oy + 4 * cellSize)
                  <> "\" stroke=\""
                  <> col
                  <> "\" stroke-width=\""
                  <> sw
                  <> "\"/>"
                  <> "<line x1=\""
                  <> fmtD ox
                  <> "\" y1=\""
                  <> fmtD (oy + p)
                  <> "\" x2=\""
                  <> fmtD (ox + 4 * cellSize)
                  <> "\" y2=\""
                  <> fmtD (oy + p)
                  <> "\" stroke=\""
                  <> col
                  <> "\" stroke-width=\""
                  <> sw
                  <> "\"/>"
          | i <- [0 .. 4 :: Int]
          ]
      nums =
        T.concat
          [ let cx = ox + (fromIntegral c + 0.5) * cellSize
                cy = oy + (fromIntegral r + 0.65) * cellSize
             in "<text x=\""
                  <> fmtD cx
                  <> "\" y=\""
                  <> fmtD cy
                  <> "\" text-anchor=\"middle\" font-size=\"24\" font-weight=\"700\" fill=\""
                  <> pal.accent
                  <> "\">"
                  <> T.pack (show v)
                  <> "</text>"
          | ((r, c), v) <- cells
          ]
   in "<svg class=\"sn-sudoku-svg\" viewBox=\"0 0 248 240\" role=\"img\" aria-label=\"4x4 数独盤面\">"
        <> "<rect x=\""
        <> fmtD ox
        <> "\" y=\""
        <> fmtD oy
        <> "\" width=\""
        <> fmtD (4 * cellSize)
        <> "\" height=\""
        <> fmtD (4 * cellSize)
        <> "\" fill=\""
        <> pal.bg
        <> "\"/>"
        <> gridLines
        <> nums
        <> "</svg>"

-- | Registry containing all CDCL & Sudoku interactive/static widgets.
cdclWidgetRegistry :: Map Text (WidgetProps -> WidgetMSF Text)
cdclWidgetRegistry =
  Map.fromList
    [ ("CDCLCutDemo", cdclCutDemoMSF)
    , ("CDCLResolutionDemo", cdclResolutionDemoMSF)
    , ("TseitinCnfDemo", tseitinCnfDemoMSF)
    , ("CDCLSmallGraph", \wp -> arr (renderCDCLSmallGraph wp))
    , ("SudokuGrid4x4", \wp -> arr (renderSudokuGrid4x4 wp))
    ]

--------------------------------------------------------------------------------
-- Shared SVG Rendering Helpers
--------------------------------------------------------------------------------

svgArrowDefs :: ThemePalette -> Text
svgArrowDefs pal =
  "<defs>"
    <> markerDef "sn-cdcl-arr" pal.muted
    <> markerDef "sn-cdcl-arr-hi" pal.purple
    <> markerDef "sn-cdcl-arr-bad" pal.red
    <> "</defs>"
  where
    markerDef mid col =
      "<marker id=\""
        <> mid
        <> "\" viewBox=\"0 0 10 10\" refX=\"9\" refY=\"5\" markerWidth=\"6.5\" markerHeight=\"6.5\" orient=\"auto-start-reverse\">"
        <> "<path d=\"M 0 1.5 L 10 5 L 0 8.5 z\" fill=\""
        <> col
        <> "\"/></marker>"

renderGraphEdge
  :: ThemePalette
  -> Bool
  -> Bool
  -> ImplicationNode
  -> ImplicationNode
  -> Text
renderGraphEdge pal isCross isBad u v =
  let nodeR = 19.5
      dv = subPt v.pos u.pos
      dir = normalizeVec dv (Point 1 0)
      p1 = addPt u.pos (scalePt nodeR dir)
      p2 = subPt v.pos (scalePt (nodeR + 3) dir)
      (col, sw, marker, dash)
        | isBad =
            ( pal.red
            , "3.2"
            , "url(#sn-cdcl-arr-bad)"
            , " stroke-dasharray=\"5 3\""
            )
        | isCross = (pal.purple, "2.8", "url(#sn-cdcl-arr-hi)", "")
        | otherwise = (pal.muted, "1.6", "url(#sn-cdcl-arr)", "")
   in "<line x1=\""
        <> fmtD p1.x
        <> "\" y1=\""
        <> fmtD p1.y
        <> "\" x2=\""
        <> fmtD p2.x
        <> "\" y2=\""
        <> fmtD p2.y
        <> "\" stroke=\""
        <> col
        <> "\" stroke-width=\""
        <> sw
        <> "\""
        <> dash
        <> " marker-end=\""
        <> marker
        <> "\"/>"

renderCutNode
  :: ThemePalette -> Bool -> Bool -> Bool -> ImplicationNode -> Text
renderCutNode pal _isReason isConflictSide isFrontier n =
  let (fill, stroke, txtCol)
        | n.isConflict = (pal.red, pal.red, "#ffffff")
        | n.level < 4 = (pal.fg, pal.fg, pal.bg)
        | isConflictSide = ("#fff1f2", pal.red, pal.fg)
        | otherwise =
            (pal.bg, if n.isDecision then pal.accent else pal.fg, pal.fg)
      halo =
        if isFrontier
          then
            "<circle cx=\""
              <> fmtD n.pos.x
              <> "\" cy=\""
              <> fmtD n.pos.y
              <> "\" r=\"24\" fill=\""
              <> pal.amber
              <> "\" fill-opacity=\"0.35\" stroke=\""
              <> pal.amber
              <> "\" stroke-width=\"2\"/>"
          else ""
      lvlBadge =
        if n.isDecision
          then
            "<text x=\""
              <> fmtD n.pos.x
              <> "\" y=\""
              <> fmtD (n.pos.y + 31)
              <> "\" text-anchor=\"middle\" font-size=\"10\" font-weight=\"600\" fill=\""
              <> pal.muted
              <> "\">L"
              <> T.pack (show n.level)
              <> "</text>"
          else ""
   in "<g>"
        <> halo
        <> "<circle cx=\""
        <> fmtD n.pos.x
        <> "\" cy=\""
        <> fmtD n.pos.y
        <> "\" r=\"18.5\" fill=\""
        <> fill
        <> "\" stroke=\""
        <> stroke
        <> "\" stroke-width=\""
        <> (if n.isDecision then "2.6" else "1.8")
        <> "\"/>"
        <> "<text x=\""
        <> fmtD n.pos.x
        <> "\" y=\""
        <> fmtD (n.pos.y + 5)
        <> "\" text-anchor=\"middle\" font-size=\"13.5\" font-weight=\"700\" fill=\""
        <> txtCol
        <> "\">"
        <> n.label
        <> "</text>"
        <> lvlBadge
        <> "</g>"

renderResNode :: ThemePalette -> Maybe Text -> ImplicationNode -> Text
renderResNode pal mHighlight n =
  let (fill, stroke, txtCol) = case mHighlight of
        Just hiCol -> (hiCol, hiCol, "#ffffff")
        Nothing
          | n.isConflict -> ("#fee2e2", pal.red, pal.red)
          | n.level < 4 -> (pal.fg, pal.fg, pal.bg)
          | otherwise ->
              (pal.bg, if n.isDecision then pal.accent else pal.fg, pal.fg)
      halo = case mHighlight of
        Just hiCol ->
          "<circle cx=\""
            <> fmtD n.pos.x
            <> "\" cy=\""
            <> fmtD n.pos.y
            <> "\" r=\"24.5\" fill=\""
            <> hiCol
            <> "\" fill-opacity=\"0.25\"/>"
        Nothing -> ""
   in "<g>"
        <> halo
        <> "<circle cx=\""
        <> fmtD n.pos.x
        <> "\" cy=\""
        <> fmtD n.pos.y
        <> "\" r=\"18.5\" fill=\""
        <> fill
        <> "\" stroke=\""
        <> stroke
        <> "\" stroke-width=\""
        <> (if n.isDecision then "2.5" else "1.8")
        <> "\"/>"
        <> "<text x=\""
        <> fmtD n.pos.x
        <> "\" y=\""
        <> fmtD (n.pos.y + 5)
        <> "\" text-anchor=\"middle\" font-size=\"13.5\" font-weight=\"700\" fill=\""
        <> txtCol
        <> "\">"
        <> n.label
        <> "</text></g>"

renderLitHtml :: Int -> Text
renderLitHtml n
  | n < 0 = "<span class=\"sn-lit-bar\">" <> T.pack (show (abs n)) <> "</span>"
  | otherwise = T.pack (show n)

polylinePathD :: [Point] -> Text
polylinePathD [] = ""
polylinePathD (p0 : rest) =
  "M "
    <> fmtD p0.x
    <> " "
    <> fmtD p0.y
    <> T.concat [" L " <> fmtD p.x <> " " <> fmtD p.y | p <- rest]

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 1) v "")
