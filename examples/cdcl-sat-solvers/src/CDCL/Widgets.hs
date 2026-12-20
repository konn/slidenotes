{-# LANGUAGE ApplicativeDo, DeriveGeneric, DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms                                  #-}

-- | Custom interactive Dunai FRP widgets for the CDCL SAT Solver lecture deck.
-- All vector figures are constructed purely with @diagrams-lib@: interactive
-- canvases (implication-graph cut playground and hoverable/clickable Tseitin
-- AST with @QDiagram@ 'hitTestCanvas') target @Slidenotes.FRP.Canvas2D@
-- (@Miso.Canvas@), static figures (1-UIP resolution graph, small graph, 4×4
-- Sudoku grid) target @diagrams-svg@, and all HTML controls/cards use @lucid2@
-- (zero raw HTML/SVG string concatenation).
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

import           Control.Monad                    (when)
import           Control.Monad.Trans.State.Strict (get, modify', put)
import           Data.Colour                      (Colour)
import           Data.Colour.SRGB                 (sRGB24)
import           Data.DList.DNonEmpty             (DNonEmpty)
import qualified Data.DList.DNonEmpty             as DNE
import           Data.Foldable                    (toList)
import           Data.List                        (intersperse)
import           Data.List.NonEmpty               (NonEmpty (..))
import           Data.Map.Strict                  (Map)
import qualified Data.Map.Strict                  as Map
import           Data.MonadicStreamFunction       (arr)
import           Data.Set                         (Set)
import qualified Data.Set                         as Set
import           Data.Text                        (Text)
import qualified Data.Text                        as T
import           Diagrams.Prelude                 ((#))
import qualified Diagrams.Prelude                 as D
import qualified Diagrams.TwoD.Text               as DText
import           GHC.Generics                     (Generic)
import           Lucid                            (Html)
import qualified Lucid                            as L
import           Lucid.Base                       (makeAttributes)
import           Validation                       (Validation (..), validation)

import Slidenotes.Core.Geometry   (PartitionObstacles (..), Point, Rect (..),
                                   closeStrokeToPolygon, defaultPartitionConfig,
                                   escapeToRectFrame, pattern Point,
                                   polyArcLength)
import Slidenotes.FRP.Canvas2D    (Canvas2DFrame, CanvasDiagram,
                                   InteractiveDiagram, Last, canvasDiagramHtml,
                                   canvasFrameHtml, colourToCanvasColor,
                                   hitTestCanvas, noHit, overlayCanvasFrame,
                                   renderCanvas2D, strokeCanvasFrame, tagHit)
import Slidenotes.FRP.Interaction (FreehandStroke, HoverPinState (..),
                                   activeHoverPin, applyHoverPinWithHitTest,
                                   applyStrokeEvent, emptyHoverPin, emptyStroke,
                                   interactiveStepWidget, strokeFromPoints,
                                   strokePoints)
import Slidenotes.FRP.Scene       (DiagramArrowStyle (..), SlideDiagram,
                                   SvgFit (..), SvgOptions (..), canvasMoveTo,
                                   canvasPoint, canvasPt, canvasSvgOptions,
                                   defaultDiagramArrowStyle, diagramAlignedText,
                                   diagramArrowBetween, diagramText,
                                   interactiveSvgOptions, parseCssColour,
                                   pointInPolygon, renderDiagram,
                                   renderDiagramHtml, renderHtml, svgToHtml)
import Slidenotes.FRP.StepCanvas  (statefulWidget)
import Slidenotes.FRP.Types       (ThemePalette (..), WidgetEvent (..),
                                   WidgetFrame (..), WidgetMSF,
                                   WidgetProps (..), resolveThemeColor)
import Slidenotes.FRP.Widgets     (WidgetRegistry, defaultWidgetRegistry)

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
  [ ImplicationNode
      { lit = 1
      , label = "1"
      , level = 1
      , isDecision = True
      , isConflict = False
      , pos = Point 68 46
      }
  , ImplicationNode
      { lit = 2
      , label = "2"
      , level = 2
      , isDecision = True
      , isConflict = False
      , pos = Point 68 244
      }
  , ImplicationNode
      { lit = 3
      , label = "3"
      , level = 3
      , isDecision = True
      , isConflict = False
      , pos = Point 68 146
      }
  , ImplicationNode
      { lit = 4
      , label = "4"
      , level = 4
      , isDecision = True
      , isConflict = False
      , pos = Point 162 98
      }
  , ImplicationNode
      { lit = 5
      , label = "5"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 236 56
      }
  , ImplicationNode
      { lit = -6
      , label = "¬6"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 236 158
      }
  , ImplicationNode
      { lit = 7
      , label = "7"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 322 108
      }
  , ImplicationNode
      { lit = 8
      , label = "8"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 402 62
      }
  , ImplicationNode
      { lit = 9
      , label = "9"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 402 168
      }
  , ImplicationNode
      { lit = 10
      , label = "10"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 484 122
      }
  , ImplicationNode
      { lit = 11
      , label = "11"
      , level = 4
      , isDecision = False
      , isConflict = False
      , pos = Point 554 72
      }
  , ImplicationNode
      { lit = 12
      , label = "12"
      , level = 4
      , isDecision = False
      , isConflict = True
      , pos = Point 596 146
      }
  , ImplicationNode
      { lit = -12
      , label = "¬12"
      , level = 4
      , isDecision = False
      , isConflict = True
      , pos = Point 556 232
      }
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
    case closeStrokeToPolygon defaultPartitionConfig multistageObstacles pts of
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

-- | Full center-to-center segments of the 17 static implication-graph edges,
-- used for exact exterior-face ray clearance checks.
multistageEdgeSegments :: [(Point, Point)]
multistageEdgeSegments =
  [ (uNode.pos, vNode.pos)
  | (u, v) <- multistageEdges
  , Just uNode <- [Map.lookup u multistageNodeMap]
  , Just vNode <- [Map.lookup v multistageNodeMap]
  ]

-- | Exterior bounding frame and graph obstacles used by 'closeStrokeToPolygon'
-- and 'escapeToRectFrame' for the multi-stage implication graph.
multistageObstacles :: PartitionObstacles
multistageObstacles =
  PartitionObstacles
    { frame = Rect{x = -50, y = -50, w = 740, h = 410}
    , segments = multistageEdgeSegments
    , circles = [(n.pos, 19.0) | n <- multistageNodes]
    }

--------------------------------------------------------------------------------
-- Demo 1: Interactive Freehand Cut Playground (CDCLCutDemo)
--------------------------------------------------------------------------------

type CutGraphKey =
  (ThemePalette, Set Int, Set Int, Set (Int, Int), Set (Int, Int))

data CutDemoState = CutDemoState
  { stroke       :: !FreehandStroke
  , activePreset :: !(Maybe Text)
  , cachedGraph  :: !(Maybe (CutGraphKey, Canvas2DFrame, Canvas2DFrame))
  }
  deriving stock (Show, Eq)

presetCutState :: [Point] -> Maybe Text -> CutDemoState
presetCutState pts mName =
  CutDemoState
    { stroke = strokeFromPoints pts
    , activePreset = mName
    , cachedGraph = Nothing
    }

cutCanvasOpts :: SvgOptions
cutCanvasOpts =
  (interactiveSvgOptions 640 310)
    { fit = SvgFitWidth (Just 232)
    , cssClass = "sn-cdcl-canvas sn-cdcl-drawable"
    , ariaLabel = Just "CDCL 含意グラフ カット実験"
    }

-- | Interactive freehand implication-graph Cut playground built purely with
-- @diagrams-lib@ targeting 'Slidenotes.FRP.Canvas2D.Canvas2D' + @lucid2@.
-- Caches the @diagrams-lib@ background/edge and vertex 'Canvas2DFrame' layers
-- across pointer moves so 60fps dragging only rebuilds the lightweight stroke
-- overlay unless the partition sets actually change.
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
        let strokePts = strokePoints st1.stroke
            verdict = judgeImplicationCut strokePts
            (conflictSet, frontierSet, crossingSet, backwardSet) =
              extractCutHighlightSets verdict
            key = (frame.palette, conflictSet, frontierSet, crossingSet, backwardSet)
            (bgEdgesFrame, nodesFrame, nextCache) = case st1.cachedGraph of
              Just (k, bgF, ndF) | k == key -> (bgF, ndF, st1.cachedGraph)
              _ ->
                let (bgF, ndF) =
                      buildCutGraphLayers
                        frame.palette
                        conflictSet
                        frontierSet
                        crossingSet
                        backwardSet
                 in (bgF, ndF, Just (key, bgF, ndF))
        put st1{cachedGraph = nextCache}
        let strokeFrame = buildCutStrokeOverlay frame.palette strokePts verdict
            composed =
              bgEdgesFrame
                `overlayCanvasFrame` strokeFrame
                `overlayCanvasFrame` nodesFrame
        pure (renderHtml (renderCutDemoHtml st1.activePreset verdict composed))

applyCutEvent :: CutDemoState -> WidgetEvent -> CutDemoState
applyCutEvent st ev = case ev of
  WEPointerDown _ ->
    st
      { stroke = applyStrokeEvent 4 ev st.stroke
      , activePreset = Nothing
      }
  WEPointerMove _ ->
    st{stroke = applyStrokeEvent 4 ev st.stroke}
  WEPointerUp ->
    st{stroke = applyStrokeEvent 4 ev st.stroke}
  WEPointerHover _ -> st
  WEAction act -> case act of
    "preset-A"    -> st{stroke = strokeFromPoints presetCutA, activePreset = Just "A"}
    "preset-B"    -> st{stroke = strokeFromPoints presetCutB, activePreset = Just "B"}
    "preset-C"    -> st{stroke = strokeFromPoints presetCutC, activePreset = Just "C"}
    "preset-2UIP" -> st{stroke = strokeFromPoints presetCut2UIP, activePreset = Just "2UIP"}
    "clear"       -> st{stroke = emptyStroke, activePreset = Nothing}
    _             -> st
  WEHover _ -> st

renderCutDemoHtml :: Maybe Text -> CutVerdict -> Canvas2DFrame -> Html ()
renderCutDemoHtml activePreset verdict canvasFrame = do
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
    canvasFrameHtml cutCanvasOpts canvasFrame
    renderCutVerdictCard verdict
  where
    presetBtn :: Text -> Text -> Html ()
    presetBtn key lbl =
      let activeCls =
            if activePreset == Just key then " sn-btn-active" else ""
       in L.button_
            [ L.type_ "button"
            , L.class_ ("sn-w-btn" <> activeCls)
            , makeAttributes "data-sn-action" ("preset-" <> key)
            ]
            (L.toHtml lbl)

extractCutHighlightSets
  :: CutVerdict -> (Set Int, Set Int, Set (Int, Int), Set (Int, Int))
extractCutHighlightSets = \case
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

buildCutGraphLayers
  :: ThemePalette
  -> Set Int
  -> Set Int
  -> Set (Int, Int)
  -> Set (Int, Int)
  -> (Canvas2DFrame, Canvas2DFrame)
buildCutGraphLayers pal conflictSet frontierSet crossingSet backwardSet =
  let bgFrame =
        D.roundedRect 632 302 12
          # D.fc (parseCssColour pal.surface)
          # D.lc (parseCssColour pal.border)
          # D.lwL 1.2
          # D.moveTo (canvasPt 320 155)
      legend =
        diagramAlignedText
          0
          0.5
          "黒: 過去の決定 (L1〜L3) ／ 白: 現レベル (L4, 4が決定) ／ 赤: 矛盾 (12, ¬12)"
          # D.fontSizeL 11
          # D.fc (parseCssColour pal.muted)
          # canvasMoveTo 18 22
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
      nodesDia :: CanvasDiagram
      nodesDia =
        mconcat
          [ diagCutNode
              pal
              (Set.member n.lit conflictSet)
              (Set.member n.lit frontierSet)
              n
          | n <- multistageNodes
          ]
      bgAndEdgesDia :: CanvasDiagram
      bgAndEdgesDia = edgesDia <> legend <> bgFrame
   in ( renderCanvas2D cutCanvasOpts bgAndEdgesDia
      , renderCanvas2D cutCanvasOpts nodesDia
      )

buildCutStrokeOverlay :: ThemePalette -> [Point] -> CutVerdict -> Canvas2DFrame
buildCutStrokeOverlay pal strokePts verdict =
  let strokeCol = case verdict of
        CutValid ca
          | ca.isFirstUIP -> parseCssColour pal.green
          | ca.isAsserting -> parseCssColour pal.purple
          | otherwise -> parseCssColour pal.amber
        CutInvalid _ -> parseCssColour pal.red
        CutIncomplete -> parseCssColour pal.amber
        _ -> parseCssColour pal.purple
      lineFrame =
        strokeCanvasFrame
          640
          310
          (colourToCanvasColor strokeCol)
          3.5
          [8, 5]
          strokePts
      markersFrame =
        case (verdict, strokePts, reverse strokePts) of
          (CutIncomplete, p0 : _, pN : _) ->
            let allSegs = zip strokePts (drop 1 strokePts)
                otherEndSegs = zipWith const allSegs (drop 1 allSegs)
                trappedPts =
                  [ ep
                  | (ep, otherSegs) <-
                      [(p0, drop 1 allSegs), (pN, otherEndSegs)]
                  , escapeToRectFrame multistageObstacles ep otherSegs == Nothing
                  ]
             in if null trappedPts
                  then strokeCanvasFrame 640 310 (colourToCanvasColor strokeCol) 0 [] []
                  else
                    let markersDia :: CanvasDiagram
                        markersDia =
                          mconcat
                            [ D.circle 5
                                # D.fc (parseCssColour pal.bg)
                                # D.lc (parseCssColour pal.amber)
                                # D.lwL 2.5
                                # D.moveTo (canvasPoint ep)
                            | ep <- trappedPts
                            ]
                     in renderCanvas2D cutCanvasOpts markersDia
          _ -> strokeCanvasFrame 640 310 (colourToCanvasColor strokeCol) 0 [] []
   in lineFrame `overlayCanvasFrame` markersFrame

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

-- | Animated 5-step walkthrough of iterative resolution deriving the 1-UIP
-- learned clause @(-2, -10)@, built with @diagrams-lib@ + @lucid2@.
cdclResolutionDemoMSF :: WidgetProps -> WidgetMSF Text
cdclResolutionDemoMSF _wp =
  interactiveStepWidget 0 4 (\frame s -> renderHtml (renderResolutionDemoHtml frame.palette s))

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
            D.fromVertices (map canvasPoint presetCutC)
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

-- | Interactive Tseitin transformation explorer for @¬(P ∧ Q) ∨ R@, built
-- purely with @diagrams-lib@ targeting 'Slidenotes.FRP.Canvas2D.Canvas2D'
-- (@Miso.Canvas@) with @QDiagram@ 'hitTestCanvas' hit-testing and @lucid2@.
tseitinCnfDemoMSF :: WidgetProps -> WidgetMSF Text
tseitinCnfDemoMSF _wp =
  statefulWidget emptyHoverPin $ \frame -> do
    modify'
      ( \st0 ->
          foldl
            (flip (applyHoverPinWithHitTest (hitTestCanvas tseitinHitDiagram)))
            st0
            frame.events
      )
    st1 <- get
    pure
      ( renderHtml
          (renderTseitinDemoHtml frame.palette (activeHoverPin st1) st1.pinned)
      )

data TseitinNodeSpec = TseitinNodeSpec
  { nid           :: !Text
  , title         :: !Text
  , titleTex      :: !Text
  , symbol        :: !Text
  , pos           :: !Point
  , colorKey      :: !Text
  , equivDescHtml :: !(Html ())
  }

katexInline :: Text -> Html ()
katexInline tex =
  L.span_ [L.class_ "sn-math sn-math-inline"] (L.toHtml tex)

tseitinNodes :: [TseitinNodeSpec]
tseitinNodes =
  [ TseitinNodeSpec
      { nid = "n0"
      , title = "n₀"
      , titleTex = "n_0\\;(\\lor)"
      , symbol = "∨"
      , pos = Point 148 50
      , colorKey = "green"
      , equivDescHtml = do
          "ルート真 + "
          katexInline "n_0 \\leftrightarrow (n_1 \\lor R)"
      }
  , TseitinNodeSpec
      { nid = "n1"
      , title = "n₁"
      , titleTex = "n_1\\;(\\neg)"
      , symbol = "¬"
      , pos = Point 88 128
      , colorKey = "blue"
      , equivDescHtml = katexInline "n_1 \\leftrightarrow \\neg n_2"
      }
  , TseitinNodeSpec
      { nid = "R"
      , title = "R"
      , titleTex = "R"
      , symbol = "R"
      , pos = Point 212 128
      , colorKey = "purple"
      , equivDescHtml = do
          "命題変数 "
          katexInline "R"
          "（"
          katexInline "n_0 \\leftrightarrow n_1 \\lor R"
          " に出現）"
      }
  , TseitinNodeSpec
      { nid = "n2"
      , title = "n₂"
      , titleTex = "n_2\\;(\\land)"
      , symbol = "∧"
      , pos = Point 88 206
      , colorKey = "amber"
      , equivDescHtml = katexInline "n_2 \\leftrightarrow (P \\land Q)"
      }
  , TseitinNodeSpec
      { nid = "P"
      , title = "P"
      , titleTex = "P"
      , symbol = "P"
      , pos = Point 46 278
      , colorKey = "purple"
      , equivDescHtml = do
          "命題変数 "
          katexInline "P"
          "（"
          katexInline "n_2 \\leftrightarrow P \\land Q"
          " に出現）"
      }
  , TseitinNodeSpec
      { nid = "Q"
      , title = "Q"
      , titleTex = "Q"
      , symbol = "Q"
      , pos = Point 130 278
      , colorKey = "purple"
      , equivDescHtml = do
          "命題変数 "
          katexInline "Q"
          "（"
          katexInline "n_2 \\leftrightarrow P \\land Q"
          " に出現）"
      }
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
  { owner      :: !Text
  , equivHead  :: !(Html ())
  , clausesTex :: ![(Text, [Text])]
  }

tseitinClauseGroups :: [TseitinClauseGroup]
tseitinClauseGroups =
  [ TseitinClauseGroup
      { owner = "n0"
      , equivHead = do
          "ルート & "
          katexInline "n_0 \\leftrightarrow (n_1 \\lor R)"
      , clausesTex =
          [ ("n_0", ["n0"])
          , ("(\\neg n_0 \\lor n_1 \\lor R)", ["n0", "n1", "R"])
          , ("(\\neg n_1 \\lor n_0)", ["n0", "n1"])
          , ("(\\neg R \\lor n_0)", ["n0", "R"])
          ]
      }
  , TseitinClauseGroup
      { owner = "n1"
      , equivHead = katexInline "n_1 \\leftrightarrow \\neg n_2"
      , clausesTex =
          [ ("(\\neg n_1 \\lor \\neg n_2)", ["n1", "n2"])
          , ("(n_1 \\lor n_2)", ["n1", "n2"])
          ]
      }
  , TseitinClauseGroup
      { owner = "n2"
      , equivHead = katexInline "n_2 \\leftrightarrow (P \\land Q)"
      , clausesTex =
          [ ("(\\neg n_2 \\lor P)", ["n2", "P"])
          , ("(\\neg n_2 \\lor Q)", ["n2", "Q"])
          , ("(\\neg P \\lor \\neg Q \\lor n_2)", ["n2", "P", "Q"])
          ]
      }
  ]

-- | Precomputed 6-node hit-test diagram for O(6) pointer hover/click sampling
-- via @diagrams-lib@'s 'hitTestCanvas'.
tseitinHitDiagram :: InteractiveDiagram (Last Text)
tseitinHitDiagram =
  mconcat
    [ tagHit n.nid (D.circle 24 # D.moveTo (canvasPoint n.pos))
    | n <- tseitinNodes
    ]

buildTseitinAstDiagram
  :: ThemePalette -> Maybe Text -> InteractiveDiagram (Last Text)
buildTseitinAstDiagram pal active =
  let nodeMap = Map.fromList [(n.nid, n) | n <- tseitinNodes]
      white = sRGB24 0xff 0xff 0xff
      bgFrame =
        noHit
          ( D.roundedRect 268 304 12
              # D.fc (parseCssColour pal.surface)
              # D.lc (parseCssColour pal.border)
              # D.lwL 1.2
              # D.moveTo (canvasPt 138 156)
          )
      hintTxt =
        noHit
          ( diagramAlignedText 0 0.5 "ノードにマウスオーバー（クリックで固定）"
              # D.fontSizeL 11
              # D.fc (parseCssColour pal.muted)
              # canvasMoveTo 16 20
          )
      edgesDia =
        noHit $
          mconcat
            [ let isHi = active == Just u || active == Just v
               in D.fromVertices [canvasPoint nu.pos, canvasPoint nv.pos]
                    # D.lc (parseCssColour (if isHi then pal.accent else pal.border))
                    # D.lwL (if isHi then 3 else 2)
            | (u, v) <- tseitinEdges
            , Just nu <- [Map.lookup u nodeMap]
            , Just nv <- [Map.lookup v nodeMap]
            ]
      nodesDia =
        mconcat
          [ let isActive = active == Just n.nid
                col = parseCssColour (resolveThemeColor pal n.colorKey)
                fillCol = if isActive then col else parseCssColour pal.bg
                txtCol = if isActive then white else parseCssColour pal.fg
                rad = if n.nid `elem` ["P", "Q", "R"] then 20 else 22
                halo =
                  if isActive
                    then
                      D.circle 28
                        # D.fc col
                        # D.opacity 0.22
                        # D.lw D.none
                    else mempty
                body =
                  diagramText n.symbol
                    # D.fontSizeL 17
                    # D.bold
                    # D.fc txtCol
                    <> D.circle rad
                      # D.fc fillCol
                      # D.lc col
                      # D.lwL (if isActive then 3 else 2)
                subTag =
                  if n.nid /= n.symbol
                    then
                      diagramAlignedText 0 0.5 n.title
                        # D.fontSizeL 13
                        # D.bold
                        # D.fc col
                        # canvasMoveTo 27 0
                    else mempty
             in tagHit n.nid ((body <> subTag <> halo) # D.moveTo (canvasPoint n.pos))
          | n <- tseitinNodes
          ]
   in nodesDia <> edgesDia <> hintTxt <> bgFrame

renderTseitinDemoHtml
  :: ThemePalette -> Maybe Text -> Maybe Text -> Html ()
renderTseitinDemoHtml pal active pinned = do
  let nodeMap = Map.fromList [(n.nid, n) | n <- tseitinNodes]
      astCanvasOpts =
        (interactiveSvgOptions 276 312)
          { fit = SvgFitWidth (Just 280)
          , cssClass = "sn-ts-canvas"
          , ariaLabel = Just "Tseitin 構文木"
          }
      groupHtml :: TseitinClauseGroup -> Html ()
      groupHtml g =
        let groupActive = active == Just g.owner
            clauseChip :: (Text, [Text]) -> Html ()
            clauseChip (tex, refs) =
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
                    (katexInline tex)
         in L.div_
              [ L.class_ ("sn-ts-group" <> if groupActive then " sn-ts-group-hi" else "")
              , makeAttributes "data-sn-hover" g.owner
              , makeAttributes "data-sn-action" ("pin:" <> g.owner)
              ]
              $ do
                L.div_ [L.class_ "sn-ts-group-head"] $
                  L.span_ [L.class_ "sn-ts-owner"] g.equivHead
                L.div_ [L.class_ "sn-ts-clauses"] $
                  sequence_
                    ( intersperse
                        (L.span_ [L.class_ "sn-ts-and"] (katexInline "\\land"))
                        (map clauseChip g.clausesTex)
                    )
  L.div_ [L.class_ "sn-cdcl-widget sn-ts-demo"] $ do
    L.div_ [L.class_ "sn-ts-grid"] $ do
      L.div_ [L.class_ "sn-ts-ast"] $
        canvasDiagramHtml astCanvasOpts (buildTseitinAstDiagram pal active)
      L.div_ [L.class_ "sn-ts-cnf"] $ do
        L.div_ [L.class_ "sn-ts-cnf-title"] "対応する CNF 節（全 9 節）"
        mapM_ groupHtml tseitinClauseGroups
    L.div_ [L.class_ "sn-cdcl-status sn-status-idle"] $
      case active >>= (`Map.lookup` nodeMap) of
        Just n -> do
          "選択中 "
          L.strong_ (katexInline n.titleTex)
          ": "
          n.equivDescHtml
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
        [ ImplicationNode
            { lit = 3
            , label = "3"
            , level = 2
            , isDecision = True
            , isConflict = False
            , pos = Point 76 64
            }
        , ImplicationNode
            { lit = 5
            , label = "5"
            , level = 4
            , isDecision = True
            , isConflict = False
            , pos = Point 200 64
            }
        , ImplicationNode
            { lit = 6
            , label = "6"
            , level = 4
            , isDecision = False
            , isConflict = True
            , pos = Point 324 64
            }
        , ImplicationNode
            { lit = 1
            , label = "1"
            , level = 1
            , isDecision = True
            , isConflict = False
            , pos = Point 76 176
            }
        , ImplicationNode
            { lit = 2
            , label = "2"
            , level = 4
            , isDecision = False
            , isConflict = False
            , pos = Point 200 176
            }
        , ImplicationNode
            { lit = -6
            , label = "¬6"
            , level = 4
            , isDecision = False
            , isConflict = True
            , pos = Point 324 176
            }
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

diagGraphEdge
  :: (D.V b ~ D.V2, D.N b ~ Double, D.Renderable (D.Path D.V2 Double) b)
  => ThemePalette
  -> Bool
  -> Bool
  -> ImplicationNode
  -> ImplicationNode
  -> D.Diagram b
diagGraphEdge pal isCross isBad u v =
  let (col, sw, dash)
        | isBad = (parseCssColour pal.red, 3.2, [5, 3])
        | isCross = (parseCssColour pal.purple, 2.8, [])
        | otherwise = (parseCssColour pal.muted, 1.6, [])
      sty =
        (defaultDiagramArrowStyle col)
          { strokeWidth = sw
          , headGap = 21
          , tailGap = 20
          , dashPattern = dash
          }
   in diagramArrowBetween sty (canvasPoint u.pos) (canvasPoint v.pos)

diagCutNode
  :: ( D.V b ~ D.V2
     , D.N b ~ Double
     , D.Renderable (D.Path D.V2 Double) b
     , D.Renderable (DText.Text Double) b
     )
  => ThemePalette
  -> Bool
  -> Bool
  -> ImplicationNode
  -> D.Diagram b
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
   in (body <> halo <> lvlBadge) # D.moveTo (canvasPoint n.pos)

diagResNode
  :: ( D.V b ~ D.V2
     , D.N b ~ Double
     , D.Renderable (D.Path D.V2 Double) b
     , D.Renderable (DText.Text Double) b
     )
  => ThemePalette
  -> Maybe (Colour Double)
  -> ImplicationNode
  -> D.Diagram b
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
   in (body <> halo) # D.moveTo (canvasPoint n.pos)

litHtml :: Int -> Html ()
litHtml n
  | n < 0 = L.span_ [L.class_ "sn-lit-bar"] (L.toHtml (show (abs n)))
  | otherwise = L.toHtml (show n)

commaList :: [Html ()] -> Html ()
commaList = sequence_ . intersperse ", "
