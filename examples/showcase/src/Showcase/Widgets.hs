{-# LANGUAGE DerivingStrategies #-}

-- | Showcase-specific Dunai FRP animation widgets (@EasingCurve@ and
-- @StepGraph@), kept outside core @slidenotes-frp@ in this standalone deck
-- project and merged with 'defaultWidgetRegistry'.
module Showcase.Widgets
  ( showcaseWidgets
  , easingCurveMSF
  , easingCurveStepsMSF
  , easingCurveWidget
  , StepGraphState (..)
  , stepGraphTimeline
  , stepGraphMSF
  , stepGraphWidget
  )
where

import qualified Data.Map.Strict  as Map
import           Data.Maybe       (fromMaybe)
import           Data.Text        (Text)
import qualified Data.Text        as T
import           Diagrams.Prelude ((#))
import qualified Diagrams.Prelude as D
import qualified Lucid            as L
import           Text.Read        (readMaybe)

import Slidenotes.FRP.Canvas2D   (CanvasDiagram, canvasDiagramHtml)
import Slidenotes.FRP.Easing     (Easing, clamp01, easeOutBack, easeOutCubic,
                                  lerp, parseEasing)
import Slidenotes.FRP.Scene      (DiagramArrowStyle (..), SlideDiagram,
                                  canvasMoveTo, canvasPt, canvasSvgOptions,
                                  defaultDiagramArrowStyle, diagramArrowBetween,
                                  diagramText, parseCssColour,
                                  renderDiagramHtml, renderHtml)
import Slidenotes.FRP.StepCanvas (pairWithFrame, stepValue)
import Slidenotes.FRP.Timeline   (clickTimeline, delay, tween)
import Slidenotes.FRP.Types      (ThemePalette (..), WidgetFrame (..),
                                  WidgetMSF, WidgetProps (..))
import Slidenotes.FRP.Widgets    (WidgetRegistry, defaultWidgetRegistry)

-- | Registry combining showcase-local FRP widgets with generic built-in widgets.
showcaseWidgets :: WidgetRegistry
showcaseWidgets =
  Map.union
    ( Map.fromList
        [ ("EasingCurve", easingCurveWidget)
        , ("StepGraph", stepGraphWidget)
        ]
    )
    defaultWidgetRegistry

-- | Live Dunai FRP 'StepCanvas' diagram illustrating smooth forward easing vs.
-- instant backward/jump snapping along an easing curve, built with @diagrams-lib@.
easingCurveMSF :: Double -> Easing -> Text -> WidgetMSF SlideDiagram
easingCurveMSF = easingCurveStepsMSF 2

-- | Multi-step variant of 'easingCurveMSF'.
easingCurveStepsMSF :: Int -> Double -> Easing -> Text -> WidgetMSF SlideDiagram
easingCurveStepsMSF totalSteps durSec easeFn easeName =
  let denom = fromIntegral (max 1 totalSteps)
   in stepValue
        durSec
        easeFn
        (\c -> if c <= 0 then 0 else min 1 (fromIntegral c / denom))
        `pairWithFrame` render
  where
    render t frame =
      let w = max 240 frame.width
          h = max 140 frame.height
          padX = 48
          padY = 28
          plotW = w - 2 * padX
          plotH = h - 2 * padY
          pal = frame.palette
          toP u v = canvasPt (padX + u * plotW) (padY + (1 - v) * plotH)
          samples =
            [ let u = fromIntegral i / 40 in toP u (easeFn u)
            | i <- [0 :: Int .. 40]
            ]
          dotPt = toP t (easeFn t)
          axes =
            ( D.fromVertices [toP 0 0, toP 1 0]
                <> D.fromVertices [toP 0 0, toP 0 1]
            )
              # D.lc (parseCssColour pal.border)
              # D.lwL 1.5
          curve =
            D.fromVertices samples
              # D.lc (parseCssColour pal.accent)
              # D.lwL 3
          guide =
            ( D.fromVertices [toP t 0, dotPt]
                <> D.fromVertices [toP 0 (easeFn t), dotPt]
            )
              # D.lc (parseCssColour pal.muted)
              # D.lwL 1.2
              # D.dashingL [4, 4] 0
          dot =
            D.circle 7
              # D.fc (parseCssColour pal.red)
              # D.lc (parseCssColour pal.bg)
              # D.lwL 2
              # D.moveTo dotPt
          titleLbl =
            diagramText ("Dunai StepCanvas · " <> easeName)
              # D.fontSizeL 13
              # D.fc (parseCssColour pal.muted)
              # canvasMoveTo (padX + plotW / 2) 14
       in dot <> curve <> guide <> axes <> titleLbl

-- | Markdown widget factory for @::: {.widget name="EasingCurve"}@.
easingCurveWidget :: WidgetProps -> WidgetMSF Text
easingCurveWidget wp =
  let easeName = fromMaybe "out-cubic" (Map.lookup "easing" wp.props)
      easeFn = parseEasing easeName
      durSec =
        fromMaybe 0.65 (Map.lookup "dur" wp.props >>= readMaybe . T.unpack)
      steps =
        fromMaybe 2 (Map.lookup "steps" wp.props >>= readMaybe . T.unpack)
      caption = fromMaybe "" (Map.lookup "caption" wp.slots)
   in easingCurveStepsMSF steps durSec easeFn easeName
        `pairWithFrame` ( \dia fr ->
                            let w = max 240 fr.width
                                h = max 140 fr.height
                             in renderHtml $
                                  L.div_ [L.class_ "sn-w-easing"] $ do
                                    renderDiagramHtml (canvasSvgOptions w h) dia
                                    L.toHtmlRaw caption
                        )

-- | Choreographed progress tracks for the 3-stage pipeline graph:
-- click 1 draws edge 1 before node @IR@ pops in; click 2 draws edge 2 before
-- node @Wasm@ pops in.
data StepGraphState = StepGraphState
  { edge1 :: !Double
  , node1 :: !Double
  , edge2 :: !Double
  , node2 :: !Double
  }
  deriving stock (Show, Eq)

-- | Declarative @active@ timeline for 'stepGraphMSF' preserving the
-- @StepCanvas@ presentation invariant (staggered smooth forward choreography;
-- instant backward/jump snap).
stepGraphTimeline :: WidgetMSF StepGraphState
stepGraphTimeline = clickTimeline $ \case
  c
    | c <= 0 ->
        pure StepGraphState{edge1 = 0, node1 = 0, edge2 = 0, node2 = 0}
    | c == 1 ->
        StepGraphState
          <$> tween 0.35 easeOutCubic 0 1
          <*> delay 0.18 (tween 0.32 easeOutBack 0 1)
          <*> pure 0
          <*> pure 0
    | otherwise ->
        StepGraphState
          <$> pure 1
          <*> pure 1
          <*> tween 0.35 easeOutCubic 0 1
          <*> delay 0.18 (tween 0.32 easeOutBack 0 1)

-- | Live Dunai FRP 3-step pipeline graph choreographed with
-- "Slidenotes.FRP.Timeline" (@active@) and rendered through the pure
-- 'Slidenotes.FRP.Canvas2D.Canvas2D' @diagrams@ backend for @Miso.Canvas@.
stepGraphMSF :: WidgetMSF CanvasDiagram
stepGraphMSF =
  stepGraphTimeline `pairWithFrame` buildGraph
  where
    buildGraph st frame =
      let w = max 280 frame.width
          h = max 160 frame.height
          pal = frame.palette
          pA = (w * 0.2, h * 0.5)
          pB = (w * 0.5, h * 0.28)
          pC = (w * 0.8, h * 0.58)
          drawEdge col (ax, ay) (bx, by) prog
            | prog <= 0.01 = mempty
            | otherwise =
                let dx = bx - ax
                    dy = by - ay
                    dist = sqrt (dx * dx + dy * dy)
                    gap = min 26 (dist * 0.25)
                    (sx, sy, ex, ey) =
                      if dist > 1e-3
                        then
                          let ux = dx / dist
                              uy = dy / dist
                           in ( ax + gap * ux
                              , ay + gap * uy
                              , bx - gap * ux
                              , by - gap * uy
                              )
                        else (ax, ay, bx, by)
                    cx = lerp sx ex prog
                    cy = lerp sy ey prog
                    sty =
                      (defaultDiagramArrowStyle (parseCssColour col))
                        { headLength = 10 * clamp01 (prog * 2.5)
                        , headGap = 0
                        , tailGap = 0
                        , strokeWidth = 2.5
                        }
                 in diagramArrowBetween sty (canvasPt sx sy) (canvasPt cx cy)
                      # D.opacity (clamp01 (prog * 2))
          edge1Dia = drawEdge pal.accent pA pB st.edge1
          edge2Dia = drawEdge pal.green pB pC st.edge2
          node col (nx, ny) txt op sc =
            ( diagramText txt
                # D.fontSizeL 13
                # D.fc (parseCssColour pal.fg)
                <> D.circle 22
                  # D.fc (parseCssColour pal.surface)
                  # D.lc (parseCssColour col)
                  # D.lwL 2.5
            )
              # D.scale (max 0.05 sc)
              # canvasMoveTo nx ny
              # D.opacity (clamp01 op)
       in node pal.blue pA "MD" 1 1
            <> node
              pal.accent
              pB
              "IR"
              (0.25 + 0.75 * clamp01 st.node1)
              (lerp 0.72 1.0 st.node1)
            <> node
              pal.green
              pC
              "Wasm"
              (0.15 + 0.85 * clamp01 st.node2)
              (lerp 0.72 1.0 st.node2)
            <> edge1Dia
            <> edge2Dia

-- | Markdown widget factory for @::: {.widget name="StepGraph"}@, rendered
-- via 'canvasDiagramHtml' (@Canvas2D@ × @Miso.Canvas@).
stepGraphWidget :: WidgetProps -> WidgetMSF Text
stepGraphWidget _wp =
  stepGraphMSF
    `pairWithFrame` ( \dia fr ->
                        let w = max 280 fr.width
                            h = max 160 fr.height
                         in renderHtml
                              (canvasDiagramHtml (canvasSvgOptions w h) dia)
                    )
