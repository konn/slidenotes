{-# LANGUAGE DeriveGeneric, DerivingStrategies #-}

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

import           Data.Colour                (Colour)
import           Data.Colour.SRGB           (sRGB24)
import           Data.List                  (intersperse)
import           Data.Map.Strict            (Map)
import qualified Data.Map.Strict            as Map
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

import Slidenotes.Core.Geometry  (Point (..))
import Slidenotes.FRP.Scene      (SlideDiagram, parseCssColour,
                                  renderDiagramCanvas, renderHtml, svgToHtml)
import Slidenotes.FRP.StepCanvas (statefulWidget)
import Slidenotes.FRP.Types      (ThemePalette (..), WidgetEvent (..),
                                  WidgetFrame (..), WidgetMSF, WidgetProps (..))
import Slidenotes.FRP.Widgets    (WidgetRegistry, defaultWidgetRegistry)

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
-- conflict cut of the multi-stage implication graph, returning its frontier,
-- learned clause, UIP classification, and backjump level.
judgeImplicationCut :: [Point] -> CutVerdict
judgeImplicationCut [] = CutEmpty
judgeImplicationCut [_] = CutTooShort
judgeImplicationCut pts
  | polyArcLength pts < 24 = CutTooShort
  | otherwise =
      let poly = buildPartitionPolygon pts
          sideOf p = pointInPolygon poly p
          side12 = maybe False (sideOf . (.pos)) (Map.lookup 12 multistageNodeMap)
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
                                          targetLvl = foldl max 0 otherLvls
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
                                      , isFirstUIP = isAssert && uipLit == Just 10
                                      , uipLiteral = uipLit
                                      , backjumpLevel = bjLvl
                                      }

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
                       in Point (center.x + bigR * cos ang) (center.y + bigR * sin ang)
                    | i <- [1 .. steps - 1]
                    ]
               in [farStart] <> pts <> [farEnd] <> arcPts
    _ -> pts

firstFarPoint :: Point -> Double -> [Point] -> Point -> Point
firstFarPoint origin minDist xs fallback =
  case dropWhile (\p -> dist origin p < minDist) xs of
    (p : _) -> p
    []      -> fallback

normalizePositiveAngle :: Double -> Double
normalizePositiveAngle a
  | a <= 0 = a + 2 * pi
  | a > 2 * pi = a - 2 * pi
  | otherwise = a

polyArcLength :: [Point] -> Double
polyArcLength [] = 0
polyArcLength [_] = 0
polyArcLength (p0 : rest) =
  snd (foldl (\(prev, acc) cur -> (cur, acc + dist prev cur)) (p0, 0) rest)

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
  { stroke       :: ![Point]
  , drawing      :: !Bool
  , activePreset :: !(Maybe Text)
  }
  deriving stock (Show, Eq)

-- | Interactive freehand implication-graph Cut playground built with
-- @diagrams-lib@ + @diagrams-svg@ + @lucid2@.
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
        CutDemoState
          { stroke = initStroke
          , drawing = False
          , activePreset = case initialPreset of
              Nothing -> Just "C"
              other   -> other
          }
   in statefulWidget initSt $ \frame st0 ->
        let st1 = foldl applyCutEvent st0 frame.events
         in (renderHtml (renderCutDemoHtml frame.palette st1), st1)

applyCutEvent :: CutDemoState -> WidgetEvent -> CutDemoState
applyCutEvent st = \case
  WEPointerDown p ->
    CutDemoState{stroke = [p], drawing = True, activePreset = Nothing}
  WEPointerMove p
    | st.drawing ->
        let nextStroke = case reverse st.stroke of
              (lastP : _) | dist lastP p < 4 -> st.stroke
              _                              -> st.stroke <> [p]
         in st{stroke = nextStroke}
    | otherwise -> st
  WEPointerUp ->
    st{drawing = False}
  WEAction act -> case act of
    "preset-A"    -> CutDemoState presetCutA False (Just "A")
    "preset-B"    -> CutDemoState presetCutB False (Just "B")
    "preset-C"    -> CutDemoState presetCutC False (Just "C")
    "preset-2UIP" -> CutDemoState presetCut2UIP False (Just "2UIP")
    "clear"       -> CutDemoState [] False Nothing
    _             -> st
  WEHover _ -> st

renderCutDemoHtml :: ThemePalette -> CutDemoState -> Html ()
renderCutDemoHtml pal st = do
  let verdict = judgeImplicationCut st.stroke
      dia = buildCutDiagram pal st.stroke verdict
      svgEl =
        renderDiagramCanvas
          640
          310
          [ Svg.Class_ <<- "sn-cdcl-svg sn-cdcl-drawable"
          , Svg.makeAttribute "data-sn-canvas" "1"
          , Svg.makeAttribute "role" "img"
          , Svg.makeAttribute "aria-label" "CDCL 含意グラフ カット実験"
          ]
          dia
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
    svgToHtml svgEl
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

buildCutDiagram :: ThemePalette -> [Point] -> CutVerdict -> SlideDiagram
buildCutDiagram pal strokePts verdict =
  let (conflictSet, frontierSet, crossingSet, backwardSet) = case verdict of
        CutValid ca ->
          ( Set.fromList ca.conflictNodes
          , Set.fromList ca.frontierNodes
          , Set.fromList ca.crossingEdges
          , Set.empty
          )
        CutInvalid (CutHasBackwardEdge bads) ->
          (Set.empty, Set.empty, Set.empty, Set.fromList bads)
        _ -> (Set.empty, Set.empty, Set.empty, Set.empty)
      strokeCol = case verdict of
        CutValid ca
          | ca.isFirstUIP -> parseCssColour pal.green
          | ca.isAsserting -> parseCssColour pal.purple
          | otherwise -> parseCssColour pal.amber
        CutInvalid _ -> parseCssColour pal.red
        _ -> parseCssColour pal.purple
      bgFrame =
        D.roundedRect 632 302 12
          # D.fc (parseCssColour pal.surface)
          # D.lc (parseCssColour pal.border)
          # D.lwL 1.2
          # D.moveTo (D.p2 (320, -155))
      legend =
        D.alignedText 0 0.5 "黒: 過去の決定 (L1〜L3) ／ 白: 現レベル (L4, 4が決定) ／ 赤: 矛盾 (12, ¬12)"
          # D.fontSizeL 11
          # D.fc (parseCssColour pal.muted)
          # D.lw D.none
          # D.moveTo (D.p2 (18, -22))
      edgesDia =
        mconcat
          [ diagGraphEdge
              pal
              (Set.member e crossingSet)
              (Set.member e backwardSet)
              uNode
              vNode
          | e@(u, v) <- multistageEdges
          , Just uNode <- [Map.lookup u multistageNodeMap]
          , Just vNode <- [Map.lookup v multistageNodeMap]
          ]
      curveDia =
        if length strokePts >= 2
          then
            D.fromVertices (map toDiagPt strokePts)
              # D.lc strokeCol
              # D.lwL 3.5
              # D.dashingL [8, 5] 0
          else mempty
      nodesDia =
        mconcat
          [ diagCutNode
              pal
              (Set.member n.lit conflictSet)
              (Set.member n.lit frontierSet)
              n
          | n <- multistageNodes
          ]
   in nodesDia <> curveDia <> edgesDia <> legend <> bgFrame

renderCutVerdictCard :: CutVerdict -> Html ()
renderCutVerdictCard = \case
  CutEmpty ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"]
      "グラフ上に線をドラッグして原因側と矛盾側を分断してみてください。"
  CutTooShort ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"]
      "もう少し長い線を引いてグラフを横断させてください。"
  CutInvalid reason ->
    L.div_ [L.class_ "sn-cdcl-status sn-status-invalid"] $ do
      L.span_ [L.class_ "sn-badge sn-badge-bad"] "✗ カット不成立"
      " "
      L.span_ $ case reason of
        CutSplitsConflict -> do
          "矛盾対 "
          L.strong_ "12"
          " と "
          L.strong_ "¬12"
          " が同じ側（衝突側）に入っていません。"
        CutExcludesDecision lits -> do
          "決定リテラル（"
          commaList (map litHtml lits)
          "）が衝突側に入ってしまっています。決定頂点は原因側に残してください。"
        CutHasBackwardEdge edges -> do
          "衝突側から原因側への逆向き辺（"
          commaList
            [ litHtml u >> " → " >> litHtml v
            | (u, v) <- take 3 edges
            ]
          "）があります。有向カットではありません。"
        CutNoCrossing ->
          "原因側と衝突側を跨ぐ辺がありません。グラフの辺を横切るように線を引いてください。"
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
  statefulWidget (ResDemoState 0 0) $ \frame st0 ->
    let stAfterClick =
          if frame.click /= st0.lastClick
            then ResDemoState (clampStep frame.click) frame.click
            else st0
        st1 = foldl applyResEvent stAfterClick frame.events
     in (renderHtml (renderResolutionDemoHtml frame.palette st1.step), st1)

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
        renderDiagramCanvas
          640
          310
          [ Svg.Class_ <<- "sn-cdcl-svg sn-cdcl-res-svg"
          , Svg.makeAttribute "role" "img"
          , Svg.makeAttribute "aria-label" "1-UIP 導出アニメーション"
          ]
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
  statefulWidget (TseitinState Nothing Nothing) $ \frame st0 ->
    let st1 = foldl applyTseitinEvent st0 frame.events
        active = case st1.hovered of
          Just h  -> Just h
          Nothing -> st1.pinned
     in (renderHtml (renderTseitinDemoHtml frame.palette active st1.pinned), st1)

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
                  [ Svg.X1_ <<- fmtD nu.pos.x
                  , Svg.Y1_ <<- fmtD nu.pos.y
                  , Svg.X2_ <<- fmtD nv.pos.x
                  , Svg.Y2_ <<- fmtD nv.pos.y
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
                halo =
                  if isActive
                    then
                      Svg.circle_
                        [ Svg.Cx_ <<- fmtD n.pos.x
                        , Svg.Cy_ <<- fmtD n.pos.y
                        , Svg.R_ <<- "28"
                        , Svg.Fill_ <<- col
                        , Svg.Fill_opacity_ <<- "0.22"
                        ]
                    else mempty
                subTag =
                  if n.nid /= n.symbol
                    then
                      Svg.text_
                        [ Svg.X_ <<- fmtD (n.pos.x + 27)
                        , Svg.Y_ <<- fmtD (n.pos.y + 5)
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
                        [ Svg.Cx_ <<- fmtD n.pos.x
                        , Svg.Cy_ <<- fmtD n.pos.y
                        , Svg.R_ <<- rad
                        , Svg.Fill_ <<- fillCol
                        , Svg.Stroke_ <<- col
                        , Svg.Stroke_width_ <<- (if isActive then "3" else "2")
                        ]
                      <> Svg.text_
                        [ Svg.X_ <<- fmtD n.pos.x
                        , Svg.Y_ <<- fmtD (n.pos.y + 6)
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
   in Svg.svg11_ (bgRect <> hintTxt <> edgeEls <> nodeEls)
        `Svg.with` [ Svg.Class_ <<- "sn-ts-svg"
                   , Svg.ViewBox_ <<- "0 0 276 312"
                   , Svg.makeAttribute "role" "img"
                   , Svg.makeAttribute "aria-label" "Tseitin 構文木"
                   ]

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
              <> D.text "reason side"
                # D.fontSizeL 12
                # D.fc (parseCssColour pal.purple)
                # D.lw D.none
                # D.moveTo (D.p2 (58, -124))
              <> D.text "conflict side"
                # D.fontSizeL 12
                # D.fc (parseCssColour pal.red)
                # D.lw D.none
                # D.moveTo (D.p2 (332, -124))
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
        svgToHtml $
          renderDiagramCanvas
            400
            240
            [ Svg.Class_ <<- "sn-cdcl-svg sn-cdcl-small-svg"
            , Svg.makeAttribute "role" "img"
            , Svg.makeAttribute "aria-label" "含意グラフの例"
            ]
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
             in D.text lbl
                  # D.fontSizeL 16
                  # D.fc fgCol
                  # D.lw D.none
                  # D.moveTo (D.p2 (cx, -cy))
          | r <- [0 .. 3 :: Int]
          , c <- [0 .. 3 :: Int]
          ]
      dia = cellLabels <> gridLines <> bgSq
   in renderHtml $
        svgToHtml $
          renderDiagramCanvas
            248
            240
            [ Svg.Class_ <<- "sn-sudoku-svg"
            , Svg.makeAttribute "role" "img"
            , Svg.makeAttribute "aria-label" "4x4 数独盤面"
            ]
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
toDiagPt p = D.p2 (p.x, -p.y)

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
        D.text (T.unpack n.label)
          # D.fontSizeL 13.5
          # D.bold
          # D.fc txtCol
          # D.lw D.none
          <> D.circle 18.5
            # D.fc fillCol
            # D.lc strokeCol
            # D.lwL (if n.isDecision then 2.6 else 1.8)
      lvlBadge =
        if n.isDecision
          then
            D.text ("L" <> show n.level)
              # D.fontSizeL 10
              # D.fc (parseCssColour pal.muted)
              # D.lw D.none
              # D.moveTo (D.p2 (0, -29))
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
        D.text (T.unpack n.label)
          # D.fontSizeL 13.5
          # D.bold
          # D.fc txtCol
          # D.lw D.none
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
