-- | Built-in reusable declarative & Dunai FRP presentation widgets shipped
-- with @slidenotes@ (@Box@, @Callout@, @Agenda@, @DerivationTree@, @CodeTrace@,
-- @StepTable@, @EasingCurve@, and @StepGraph@).
-- All HTML markup is built via @lucid2@ and vector animations via @diagrams-lib@
-- + @diagrams-svg@ (zero raw HTML/SVG string concatenation).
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
import Diagrams.Prelude ((#))
import Diagrams.Prelude qualified as D
import Graphics.Svg ((<<-))
import Graphics.Svg qualified as Svg
import Lucid (Html)
import Lucid qualified as L
import Lucid.Base (makeAttributes)
import Text.Read (readMaybe)

import Slidenotes.FRP.Easing (Easing, easeOutCubic, lerp, parseEasing)
import Slidenotes.FRP.Scene
  ( SlideDiagram
  , parseCssColour
  , renderDiagramCanvas
  , renderHtml
  , svgToHtml
  )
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
  Map.fromList
    [ ("Box", \wp -> arr (renderBoxWidget wp))
    , ("Callout", \wp -> arr (renderCalloutWidget wp))
    , ("Agenda", \wp -> arr (renderAgendaWidget wp))
    , ("DerivationTree", \wp -> arr (renderDerivationTreeWidget wp))
    , ("CodeTrace", \wp -> arr (renderCodeTraceWidget wp))
    , ("StepTable", \wp -> arr (renderStepTableWidget wp))
    , ("EasingCurve", easingCurveWidget)
    , ("StepGraph", stepGraphWidget)
    ]

-- | Look up a widget factory by name.
lookupWidget :: Text -> WidgetRegistry -> Maybe WidgetFactory
lookupWidget = Map.lookup

-- | Built-in semantic container widget.
renderBoxWidget :: WidgetProps -> WidgetFrame -> Text
renderBoxWidget wp _frame = renderHtml $ do
  let colorCls = maybe "" (" " <>) (Map.lookup "color" wp.props)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
  L.div_ [L.class_ ("box sn-w-box" <> colorCls)] $ do
    case Map.lookup "label" wp.props of
      Nothing -> pure ()
      Just lbl -> L.div_ [L.class_ "sn-box-label"] (L.toHtml lbl)
    L.toHtmlRaw body

-- | Built-in callout bubble widget.
renderCalloutWidget :: WidgetProps -> WidgetFrame -> Text
renderCalloutWidget wp _frame = renderHtml $ do
  let tailDir = fromMaybe "left" (Map.lookup "tail" wp.props)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
  L.div_
    [L.class_ ("callout sn-w-callout sn-tail-" <> tailDir)]
    (L.toHtmlRaw body)

-- | Built-in agenda / table-of-contents highlight widget.
renderAgendaWidget :: WidgetProps -> WidgetFrame -> Text
renderAgendaWidget wp frame = renderHtml $ do
  let active =
        fromMaybe
          frame.click
          (Map.lookup "current" wp.props >>= readMaybe . T.unpack)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
  L.div_
    [ L.class_ "sn-w-agenda"
    , makeAttributes "data-active" (T.pack (show active))
    ]
    (L.toHtmlRaw body)

-- | Built-in inference-rule / derivation tree widget.
renderDerivationTreeWidget :: WidgetProps -> WidgetFrame -> Text
renderDerivationTreeWidget wp _frame = renderHtml $ do
  let premises =
        case Map.lookup "premises" wp.props of
          Just raw -> filter (not . T.null) (map T.strip (T.splitOn "|" raw))
          Nothing -> []
      conclusionHtml :: Html ()
      conclusionHtml = case Map.lookup "conclusion" wp.props of
        Just c -> mathSpan c
        Nothing -> L.toHtmlRaw (fromMaybe "" (Map.lookup "default" wp.slots))
  L.div_ [L.class_ "sn-w-derivation"] $ do
    L.div_ [L.class_ "sn-deriv-premises"] $
      mapM_ (\p -> L.span_ [L.class_ "sn-deriv-premise"] (mathSpan p)) premises
    L.div_ [L.class_ "sn-deriv-bar-row"] $ do
      L.hr_ [L.class_ "sn-deriv-bar"]
      case Map.lookup "rule" wp.props of
        Nothing -> pure ()
        Just r -> L.span_ [L.class_ "sn-deriv-rule"] (L.toHtml r)
    L.div_ [L.class_ "sn-deriv-conclusion"] conclusionHtml
  where
    mathSpan :: Text -> Html ()
    mathSpan t = L.span_ [L.class_ "sn-math sn-math-inline"] (L.toHtml t)

-- | Built-in stepped code/state trace widget.
renderCodeTraceWidget :: WidgetProps -> WidgetFrame -> Text
renderCodeTraceWidget wp frame = renderHtml $ do
  let statesRaw = fromMaybe "" (Map.lookup "states" wp.props)
      steps = filter (not . T.null) (map T.strip (T.splitOn "|" statesRaw))
      stepIdx = max 0 (min (max 0 (length steps - 1)) frame.click)
      activeState = case drop stepIdx steps of
        (s : _) -> s
        [] -> "step " <> T.pack (show frame.click)
      body = fromMaybe "" (Map.lookup "default" wp.slots)
  L.div_ [L.class_ "sn-w-codetrace"] $ do
    L.div_ [L.class_ "sn-codetrace-code"] (L.toHtmlRaw body)
    L.div_ [L.class_ "sn-codetrace-state"] $ do
      L.span_
        [L.class_ "sn-codetrace-badge"]
        (L.toHtml ("step " <> T.pack (show frame.click)))
      " "
      L.code_ (L.toHtml activeState)

-- | Built-in progressive table widget.
renderStepTableWidget :: WidgetProps -> WidgetFrame -> Text
renderStepTableWidget wp frame = renderHtml $ do
  let body = fromMaybe "" (Map.lookup "default" wp.slots)
  L.div_
    [ L.class_ "sn-w-steptable"
    , makeAttributes "data-step" (T.pack (show frame.click))
    ]
    (L.toHtmlRaw body)

-- | Live Dunai FRP 'StepCanvas' diagram illustrating smooth forward easing vs.
-- instant backward/jump snapping along an easing curve, built with @diagrams-lib@.
easingCurveMSF :: Double -> Easing -> Text -> WidgetMSF SlideDiagram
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
          toP u v = D.p2 (padX + u * plotW, -(padY + (1 - v) * plotH))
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
            D.text (T.unpack ("Dunai StepCanvas · " <> easeName))
              # D.fontSizeL 13
              # D.fc (parseCssColour pal.muted)
              # D.moveTo (D.p2 (padX + plotW / 2, -14))
       in dot <> curve <> guide <> axes <> titleLbl

easingCurveWidget :: WidgetProps -> WidgetMSF Text
easingCurveWidget wp =
  let easeName = fromMaybe "out-cubic" (Map.lookup "easing" wp.props)
      easeFn = parseEasing easeName
      durSec =
        fromMaybe 0.65 (Map.lookup "dur" wp.props >>= readMaybe . T.unpack)
      caption = fromMaybe "" (Map.lookup "caption" wp.slots)
   in easingCurveMSF durSec easeFn easeName
        `pairWithFrame` ( \dia fr ->
                            let w = max 240 fr.width
                                h = max 140 fr.height
                                svgEl =
                                  renderDiagramCanvas
                                    w
                                    h
                                    [Svg.Class_ <<- "sn-frp-svg"]
                                    dia
                             in renderHtml $
                                  L.div_ [L.class_ "sn-w-easing"] $ do
                                    svgToHtml svgEl
                                    L.toHtmlRaw caption
                        )

-- | Live Dunai FRP 3-step directed graph morphing diagram built with @diagrams-lib@.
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
          pA = D.p2 (w * 0.2, -(h * 0.5))
          pB =
            D.p2 (lerp (w * 0.35) (w * 0.5) t1, -(lerp (h * 0.5) (h * 0.28) t1))
          pC =
            D.p2 (lerp (w * 0.5) (w * 0.8) t2, -(lerp (h * 0.28) (h * 0.58) t2))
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
            ( D.text (T.unpack txt)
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

stepGraphWidget :: WidgetProps -> WidgetMSF Text
stepGraphWidget _wp =
  stepGraphMSF
    `pairWithFrame` ( \dia fr ->
                        let w = max 280 fr.width
                            h = max 160 fr.height
                         in renderHtml
                              ( svgToHtml
                                  ( renderDiagramCanvas
                                      w
                                      h
                                      [Svg.Class_ <<- "sn-frp-svg"]
                                      dia
                                  )
                              )
                    )

pairWithFrame :: WidgetMSF a -> (a -> WidgetFrame -> b) -> WidgetMSF b
pairWithFrame msf f = (msf &&& arr id) >>> arr (uncurry f)
