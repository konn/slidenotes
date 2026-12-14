-- | Showcase-specific Dunai FRP animation widgets (@EasingCurve@ and
-- @StepGraph@), kept outside core @slidenotes-frp@ in this standalone deck
-- project and merged with 'defaultWidgetRegistry'.
module Showcase.Widgets
  ( showcaseWidgets
  , easingCurveMSF
  , easingCurveStepsMSF
  , easingCurveWidget
  , stepGraphMSF
  , stepGraphWidget
  )
where

import           Control.Arrow              ((&&&), (>>>))
import qualified Data.Map.Strict            as Map
import           Data.Maybe                 (fromMaybe)
import           Data.MonadicStreamFunction (arr)
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Diagrams.Prelude           ((#))
import qualified Diagrams.Prelude           as D
import qualified Lucid                      as L
import           Text.Read                  (readMaybe)

import Slidenotes.FRP.Easing     (Easing, easeOutCubic, lerp, parseEasing)
import Slidenotes.FRP.Scene      (SlideDiagram, canvasMoveTo, canvasPt,
                                  canvasSvgOptions, diagramText, parseCssColour,
                                  renderDiagramHtml, renderHtml)
import Slidenotes.FRP.StepCanvas (stepValue)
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

-- | Live Dunai FRP 3-step pipeline graph morphing diagram built with @diagrams-lib@.
stepGraphMSF :: WidgetMSF SlideDiagram
stepGraphMSF =
  stepValue 0.55 easeOutCubic (\c -> fromIntegral (max 0 (min 2 c)))
    `pairWithFrame` buildGraph
  where
    buildGraph p frame =
      let w = max 280 frame.width
          h = max 160 frame.height
          pal = frame.palette
          t1 = max 0 (min 1 p)
          t2 = max 0 (min 1 (p - 1))
          pA = canvasPt (w * 0.2) (h * 0.5)
          pB =
            canvasPt
              (lerp (w * 0.35) (w * 0.5) t1)
              (lerp (h * 0.5) (h * 0.28) t1)
          pC =
            canvasPt
              (lerp (w * 0.5) (w * 0.8) t2)
              (lerp (h * 0.28) (h * 0.58) t2)
          arrOpts col =
            D.with
              { D._headLength = D.local 10
              , D._headGap = D.local 24
              , D._tailGap = D.local 24
              , D._shaftStyle = mempty # D.lc col # D.lwL 2.5
              , D._headStyle = mempty # D.fc col # D.lc col
              }
          edge1 =
            D.arrowBetween' (arrOpts (parseCssColour pal.accent)) pA pB
              # D.opacity t1
          edge2 =
            D.arrowBetween' (arrOpts (parseCssColour pal.green)) pB pC
              # D.opacity t2
          node col pt txt op =
            ( diagramText txt
                # D.fontSizeL 13
                # D.fc (parseCssColour pal.fg)
                <> D.circle 22
                  # D.fc (parseCssColour pal.surface)
                  # D.lc (parseCssColour col)
                  # D.lwL 2.5
            )
              # D.moveTo pt
              # D.opacity op
       in node pal.blue pA "MD" 1
            <> node pal.accent pB "IR" (0.25 + 0.75 * t1)
            <> node pal.green pC "Wasm" (0.15 + 0.85 * t2)
            <> edge1
            <> edge2

-- | Markdown widget factory for @::: {.widget name="StepGraph"}@.
stepGraphWidget :: WidgetProps -> WidgetMSF Text
stepGraphWidget _wp =
  stepGraphMSF
    `pairWithFrame` ( \dia fr ->
                        let w = max 280 fr.width
                            h = max 160 fr.height
                         in renderHtml
                              (renderDiagramHtml (canvasSvgOptions w h) dia)
                    )

pairWithFrame :: WidgetMSF a -> (a -> WidgetFrame -> b) -> WidgetMSF b
pairWithFrame msf f = (msf &&& arr id) >>> arr (uncurry f)
