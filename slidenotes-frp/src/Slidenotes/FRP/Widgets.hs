-- | Built-in reusable declarative & Dunai FRP presentation widgets shipped
-- with @slidenotes@ (@Box@, @Callout@, @Agenda@, @DerivationTree@, @CodeTrace@,
-- @StepTable@, @EasingCurve@, and @StepGraph@).
module Slidenotes.FRP.Widgets
  ( WidgetFactory
  , WidgetRegistry
  , defaultWidgetRegistry
  , lookupWidget
  , easingCurveMSF
  , stepGraphMSF
  , renderBoxWidget
  , renderCalloutWidget
  , renderAgendaWidget
  , renderDerivationTreeWidget
  , renderCodeTraceWidget
  , renderStepTableWidget
  )
where

import Control.Arrow ((&&&), (>>>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonadicStreamFunction (arr)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

import Slidenotes.Core.Geometry (Point (..))
import Slidenotes.FRP.CDCL (cdclWidgetRegistry)
import Slidenotes.FRP.Easing (Easing, easeOutCubic, lerp, parseEasing)
import Slidenotes.FRP.Scene
import Slidenotes.FRP.StepCanvas (stepValue)
import Slidenotes.FRP.Types
  ( ThemePalette (..)
  , WidgetFrame (..)
  , WidgetMSF
  , WidgetProps (..)
  )

-- | Constructor producing a stateful Dunai 'WidgetMSF' returning HTML/SVG markup.
type WidgetFactory = WidgetProps -> WidgetMSF Text

-- | Registry mapping Markdown @name="..."@ identifiers to Haskell widget factories.
type WidgetRegistry = Map Text WidgetFactory

-- | All built-in presentation widgets available out of the box.
defaultWidgetRegistry :: WidgetRegistry
defaultWidgetRegistry =
  Map.union
    ( Map.fromList
        [ ("Box", \wp -> arr (renderBoxWidget wp))
        , ("Callout", \wp -> arr (renderCalloutWidget wp))
        , ("Agenda", \wp -> arr (renderAgendaWidget wp))
        , ("DerivationTree", \wp -> arr (renderDerivationTreeWidget wp))
        , ("CodeTrace", \wp -> arr (renderCodeTraceWidget wp))
        , ("StepTable", \wp -> arr (renderStepTableWidget wp))
        , ("EasingCurve", easingCurveWidget)
        , ("StepGraph", stepGraphWidget)
        ]
    )
    cdclWidgetRegistry

-- | Look up a widget factory by name.
lookupWidget :: Text -> WidgetRegistry -> Maybe WidgetFactory
lookupWidget = Map.lookup

-- | Built-in semantic container widget.
renderBoxWidget :: WidgetProps -> WidgetFrame -> Text
renderBoxWidget wp _frame =
  let colorCls =
        maybe "" (\c -> " " <> escapeAttr c) (Map.lookup "color" wp.props)
      labelHtml = case Map.lookup "label" wp.props of
        Nothing -> ""
        Just lbl -> "<div class=\"sn-box-label\">" <> escapeHtml lbl <> "</div>"
      body = fromMaybe "" (Map.lookup "default" wp.slots)
   in "<div class=\"box sn-w-box"
        <> colorCls
        <> "\">"
        <> labelHtml
        <> body
        <> "</div>"

-- | Built-in callout bubble widget.
renderCalloutWidget :: WidgetProps -> WidgetFrame -> Text
renderCalloutWidget wp _frame =
  let tailDir = fromMaybe "left" (Map.lookup "tail" wp.props)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
   in "<div class=\"callout sn-w-callout sn-tail-"
        <> escapeAttr tailDir
        <> "\">"
        <> body
        <> "</div>"

-- | Built-in agenda / table-of-contents highlight widget.
renderAgendaWidget :: WidgetProps -> WidgetFrame -> Text
renderAgendaWidget wp frame =
  let active =
        fromMaybe
          frame.click
          (Map.lookup "current" wp.props >>= readMaybe . T.unpack)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
   in "<div class=\"sn-w-agenda\" data-active=\""
        <> T.pack (show active)
        <> "\">"
        <> body
        <> "</div>"

-- | Built-in inference-rule / derivation tree widget.
renderDerivationTreeWidget :: WidgetProps -> WidgetFrame -> Text
renderDerivationTreeWidget wp _frame =
  let premises =
        case Map.lookup "premises" wp.props of
          Just raw -> map T.strip (T.splitOn "|" raw)
          Nothing -> []
      conclusion =
        fromMaybe
          (fromMaybe "" (Map.lookup "default" wp.slots))
          (fmap renderMathOrText (Map.lookup "conclusion" wp.props))
      ruleName =
        maybe
          ""
          (\r -> "<span class=\"sn-deriv-rule\">" <> escapeHtml r <> "</span>")
          (Map.lookup "rule" wp.props)
      premHtml =
        T.concat
          [ "<span class=\"sn-deriv-premise\">"
              <> renderMathOrText p
              <> "</span>"
          | p <- premises
          , not (T.null p)
          ]
   in "<div class=\"sn-w-derivation\">"
        <> "<div class=\"sn-deriv-premises\">"
        <> premHtml
        <> "</div>"
        <> "<div class=\"sn-deriv-bar-row\"><hr class=\"sn-deriv-bar\"/>"
        <> ruleName
        <> "</div>"
        <> "<div class=\"sn-deriv-conclusion\">"
        <> conclusion
        <> "</div></div>"
  where
    renderMathOrText t =
      "<span class=\"sn-math sn-math-inline\">" <> escapeHtml t <> "</span>"

-- | Built-in stepped code/state trace widget.
renderCodeTraceWidget :: WidgetProps -> WidgetFrame -> Text
renderCodeTraceWidget wp frame =
  let statesRaw = fromMaybe "" (Map.lookup "states" wp.props)
      steps = filter (not . T.null) (map T.strip (T.splitOn "|" statesRaw))
      stepIdx = max 0 (min (max 0 (length steps - 1)) frame.click)
      activeState = case drop stepIdx steps of
        (s : _) -> s
        [] -> "step " <> T.pack (show frame.click)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
   in "<div class=\"sn-w-codetrace\">"
        <> "<div class=\"sn-codetrace-code\">"
        <> body
        <> "</div>"
        <> "<div class=\"sn-codetrace-state\"><span class=\"sn-codetrace-badge\">step "
        <> T.pack (show frame.click)
        <> "</span> <code>"
        <> escapeHtml activeState
        <> "</code></div></div>"

-- | Built-in progressive table widget.
renderStepTableWidget :: WidgetProps -> WidgetFrame -> Text
renderStepTableWidget wp frame =
  let body = fromMaybe "" (Map.lookup "default" wp.slots)
   in "<div class=\"sn-w-steptable\" data-step=\""
        <> T.pack (show frame.click)
        <> "\">"
        <> body
        <> "</div>"

-- | Live Dunai FRP 'StepCanvas' widget illustrating smooth forward easing vs.
-- instant backward/jump snapping along an easing curve.
easingCurveMSF :: Double -> Easing -> Text -> WidgetMSF Scene
easingCurveMSF durSec easeFn easeName =
  stepValue
    durSec
    easeFn
    (\c -> if c <= 0 then 0 else min 1 (fromIntegral c / 2))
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
          toPt u v = Point{x = padX + u * plotW, y = padY + (1 - v) * plotH}
          samples =
            [ let u = fromIntegral i / 40 in toPt u (easeFn u)
            | i <- [0 :: Int .. 40]
            ]
          dotPt = toPt t (easeFn t)
          axes =
            withStroke pal.border
              $ withStrokeWidth 1.5
              $ line (toPt 0 0) (toPt 1 0) <> line (toPt 0 0) (toPt 0 1)
          curve =
            withStroke pal.accent
              $ withStrokeWidth 3
              $ polyline samples
          guide =
            withStroke pal.muted
              $ withStrokeWidth 1.2
              $ withDash "4 4"
              $ line (toPt t 0) dotPt <> line (toPt 0 (easeFn t)) dotPt
          dot =
            withFill pal.red
              $ withStroke pal.bg
              $ withStrokeWidth 2
              $ circle dotPt 7
          titleLbl =
            withStroke pal.muted
              $ withFontSize 13
              $ label
                (Point{x = padX + plotW / 2, y = 14})
                ("Dunai StepCanvas · " <> easeName)
       in axes <> guide <> curve <> dot <> titleLbl

easingCurveWidget :: WidgetProps -> WidgetMSF Text
easingCurveWidget wp =
  let easeName = fromMaybe "out-cubic" (Map.lookup "easing" wp.props)
      easeFn = parseEasing easeName
      durSec =
        fromMaybe 0.65 (Map.lookup "dur" wp.props >>= readMaybe . T.unpack)
      caption = fromMaybe "" (Map.lookup "caption" wp.slots)
   in easingCurveMSF durSec easeFn easeName
        `pairWithFrame` ( \sc fr ->
                            "<div class=\"sn-w-easing\">"
                              <> renderSceneSvg
                                (max 240 fr.width)
                                (max 140 fr.height)
                                sc
                              <> caption
                              <> "</div>"
                        )

-- | Live Dunai FRP 3-step directed graph morphing widget.
stepGraphMSF :: WidgetMSF Scene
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
          pA = Point{x = w * 0.2, y = h * 0.5}
          pB =
            Point
              { x = lerp (w * 0.35) (w * 0.5) t1
              , y = lerp (h * 0.5) (h * 0.28) t1
              }
          pC =
            Point
              { x = lerp (w * 0.5) (w * 0.8) t2
              , y = lerp (h * 0.28) (h * 0.58) t2
              }
          edge1 =
            withOpacity t1
              $ withStroke pal.accent
              $ withStrokeWidth 2.5
              $ arrow pA pB
          edge2 =
            withOpacity t2
              $ withStroke pal.green
              $ withStrokeWidth 2.5
              $ arrow pB pC
          node col pt txt op =
            withOpacity op $
              ( withFill pal.surface
                  $ withStroke col
                  $ withStrokeWidth 2.5
                  $ circle pt 22
              )
                <> (withFill pal.fg $ withFontSize 14 $ label pt txt)
       in edge1
            <> edge2
            <> node pal.blue pA "MD" 1
            <> node pal.accent pB "IR" (0.25 + 0.75 * t1)
            <> node pal.green pC "Wasm" (0.15 + 0.85 * t2)

stepGraphWidget :: WidgetProps -> WidgetMSF Text
stepGraphWidget _wp =
  stepGraphMSF
    `pairWithFrame` ( \sc fr ->
                        renderSceneSvg (max 280 fr.width) (max 160 fr.height) sc
                    )

pairWithFrame :: WidgetMSF a -> (a -> WidgetFrame -> b) -> WidgetMSF b
pairWithFrame msf f = (msf &&& arr id) >>> arr (uncurry f)

escapeHtml :: Text -> Text
escapeHtml =
  T.replace "&" "&amp;"
    . T.replace "<" "&lt;"
    . T.replace ">" "&gt;"

escapeAttr :: Text -> Text
escapeAttr = T.replace "\"" "&quot;" . escapeHtml
