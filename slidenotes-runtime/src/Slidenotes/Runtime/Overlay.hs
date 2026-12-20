-- | Pure typed SVG overlay synthesis for TikZ-style @.connect@ / @.arrow@
-- paths and @.ring@ anchor highlights from measured logical-canvas anchor
-- rectangles, built via @lucid2@ (zero raw HTML/SVG string concatenation).
module Slidenotes.Runtime.Overlay
  ( MeasuredConnector (..)
  , MeasuredRing (..)
  , MeasuredOverlay (..)
  , buildOverlaySvgHtml
  , buildOverlaySvg
  )
where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Lucid (Attributes, Html)
import Lucid qualified as L
import Lucid.Base (makeAttributes, term)
import Numeric (showFFloat)

import Slidenotes.Core.Geometry
import Slidenotes.Core.Types
  ( StepDirection (..)
  , clickVisibleAt
  , parseClickSpec
  )

-- | Connector element extracted from the active slide DOM.
data MeasuredConnector = MeasuredConnector
  { fromRaw :: !Text
  , toRaw :: !Text
  , bendDeg :: !Double
  , outAngleDeg :: !(Maybe Double)
  , inAngleDeg :: !(Maybe Double)
  , elbow :: !Text
  , arrow :: !Text
  , lineStyle :: !Text
  , color :: !Text
  , strokeWidth :: !Double
  , pad :: !Double
  , clickRaw :: !(Maybe Text)
  , anim :: !(Maybe Text)
  , labelHtml :: !Text
  }
  deriving (Show, Eq)

instance FromJSON MeasuredConnector where
  parseJSON = withObject "MeasuredConnector" $ \o ->
    MeasuredConnector
      <$> o .: "from"
      <*> o .: "to"
      <*> o .:? "bend" Aeson..!= 0
      <*> o .:? "out"
      <*> o .:? "in"
      <*> o .:? "elbow" Aeson..!= ""
      <*> o .:? "arrow" Aeson..!= "end"
      <*> o .:? "lineStyle" Aeson..!= "solid"
      <*> o .:? "color" Aeson..!= "var(--sn-accent, #2563eb)"
      <*> o .:? "stroke" Aeson..!= 2.5
      <*> o .:? "pad" Aeson..!= 6
      <*> o .:? "click"
      <*> o .:? "anim"
      <*> o .:? "labelHtml" Aeson..!= ""

-- | Anchor highlight ring element extracted from the active slide DOM.
data MeasuredRing = MeasuredRing
  { targetRaw :: !Text
  , shape :: !Text
  , pad :: !Double
  , color :: !Text
  , strokeWidth :: !Double
  , clickRaw :: !(Maybe Text)
  , anim :: !(Maybe Text)
  }
  deriving (Show, Eq)

instance FromJSON MeasuredRing where
  parseJSON = withObject "MeasuredRing" $ \o ->
    MeasuredRing
      <$> o .: "target"
      <*> o .:? "shape" Aeson..!= "ellipse"
      <*> o .:? "pad" Aeson..!= 6
      <*> o .:? "color" Aeson..!= "var(--sn-accent, #e11d48)"
      <*> o .:? "stroke" Aeson..!= 2.5
      <*> o .:? "click"
      <*> o .:? "anim"

-- | JSON payload returned by the browser measurement bridge for the active slide.
data MeasuredOverlay = MeasuredOverlay
  { anchors :: !(Map Text Rect)
  , connectors :: ![MeasuredConnector]
  , rings :: ![MeasuredRing]
  }
  deriving (Show, Eq)

instance FromJSON MeasuredOverlay where
  parseJSON = withObject "MeasuredOverlay" $ \o ->
    MeasuredOverlay
      <$> o .:? "anchors" Aeson..!= Map.empty
      <*> o .:? "connectors" Aeson..!= []
      <*> o .:? "rings" Aeson..!= []

-- | Build the typed @lucid2@ SVG overlay tree for the active slide.
buildOverlaySvgHtml
  :: Double
  -> Double
  -> Int
  -> StepDirection
  -> MeasuredOverlay
  -> Maybe (Html ())
buildOverlaySvgHtml logicalW logicalH currentClick dir overlay =
  let connItems =
        mapMaybe
          (renderConnector currentClick dir overlay.anchors)
          (zip [0 :: Int ..] overlay.connectors)
      ringItems =
        mapMaybe
          (renderRing currentClick dir overlay.anchors)
          (zip [0 :: Int ..] overlay.rings)
   in if null connItems && null ringItems
        then Nothing
        else Just
          $ L.svg_
            [ makeAttributes "xmlns" "http://www.w3.org/2000/svg"
            , L.class_ "sn-overlay-svg"
            , makeAttributes "viewBox" ("0 0 " <> fmtD logicalW <> " " <> fmtD logicalH)
            , L.width_ (fmtD logicalW)
            , L.height_ (fmtD logicalH)
            , makeAttributes "aria-hidden" "true"
            ]
          $ do
            arrowDefs
            sequence_ ringItems
            sequence_ connItems
  where
    arrowDefs :: Html ()
    arrowDefs = term "defs" $ do
      svgTag
        "marker"
        [ L.id_ "sn-arrow-end"
        , makeAttributes "viewBox" "0 0 10 10"
        , makeAttributes "refX" "8.5"
        , makeAttributes "refY" "5"
        , makeAttributes "markerWidth" "7"
        , makeAttributes "markerHeight" "7"
        , makeAttributes "orient" "auto-start-reverse"
        ]
        ( svgTag
            "path"
            [ makeAttributes "d" "M 0 1.5 L 9 5 L 0 8.5 z"
            , makeAttributes "fill" "context-stroke"
            ]
            mempty
        )
      svgTag
        "marker"
        [ L.id_ "sn-arrow-start"
        , makeAttributes "viewBox" "0 0 10 10"
        , makeAttributes "refX" "1.5"
        , makeAttributes "refY" "5"
        , makeAttributes "markerWidth" "7"
        , makeAttributes "markerHeight" "7"
        , makeAttributes "orient" "auto"
        ]
        ( svgTag
            "path"
            [ makeAttributes "d" "M 10 1.5 L 1 5 L 10 8.5 z"
            , makeAttributes "fill" "context-stroke"
            ]
            mempty
        )

-- | Render the complete logical-canvas overlay @\<svg\>@ markup to strict 'Text'.
buildOverlaySvg
  :: Double
  -> Double
  -> Int
  -> StepDirection
  -> MeasuredOverlay
  -> Text
buildOverlaySvg logicalW logicalH currentClick dir overlay =
  maybe "" (TL.toStrict . L.renderText) $
    buildOverlaySvgHtml logicalW logicalH currentClick dir overlay

renderConnector
  :: Int
  -> StepDirection
  -> Map Text Rect
  -> (Int, MeasuredConnector)
  -> Maybe (Html ())
renderConnector currentClick dir anchors (idx, mc) = do
  fromRef <- parseAnchorRef mc.fromRaw
  toRef <- parseAnchorRef mc.toRaw
  r1 <- Map.lookup fromRef.target anchors
  r2 <- Map.lookup toRef.target anchors
  let spec =
        ConnectorSpec
          { fromRef
          , toRef
          , bendDeg = mc.bendDeg
          , outAngleDeg = mc.outAngleDeg
          , inAngleDeg = mc.inAngleDeg
          , elbow = parseElbowMode mc.elbow
          , arrow = parseArrowHead mc.arrow
          , style = parseConnectorStyle mc.lineStyle
          , pad = mc.pad
          }
      cp = computeConnectorPath spec r1 r2
      vis = isClickVisible currentClick mc.clickRaw
      wasVis = wasVisibleAtPrev currentClick mc.clickRaw
      cls = overlayClasses vis wasVis dir mc.anim "sn-overlay-connector"
      dashAttrs = case spec.style of
        StyleDashed -> [makeAttributes "stroke-dasharray" "7 5"]
        StyleDotted ->
          [ makeAttributes "stroke-dasharray" "2 5"
          , makeAttributes "stroke-linecap" "round"
          ]
        _ -> []
      markerStartAttrs = case spec.arrow of
        ArrowStart -> [makeAttributes "marker-start" "url(#sn-arrow-start)"]
        ArrowBoth -> [makeAttributes "marker-start" "url(#sn-arrow-start)"]
        _ -> []
      markerEndAttrs = case spec.arrow of
        ArrowEnd -> [makeAttributes "marker-end" "url(#sn-arrow-end)"]
        ArrowBoth -> [makeAttributes "marker-end" "url(#sn-arrow-end)"]
        _ -> []
      colorVal = resolveSemanticColor mc.color
  pure
    $ svgTag
      "g"
      [ L.class_ cls
      , makeAttributes "data-connector-idx" (T.pack (show idx))
      ]
    $ do
      svgTag
        "path"
        ( [ L.class_ "sn-overlay-path"
          , makeAttributes "pathLength" "100"
          , makeAttributes "d" cp.svgD
          , makeAttributes "fill" "none"
          , makeAttributes "stroke" colorVal
          , makeAttributes "stroke-width" (fmtD mc.strokeWidth)
          ]
            <> dashAttrs
            <> markerStartAttrs
            <> markerEndAttrs
        )
        mempty
      if T.null (T.strip mc.labelHtml)
        then pure ()
        else
          svgTag
            "foreignObject"
            [ makeAttributes "x" (fmtD (pointX cp.labelPos - 140))
            , makeAttributes "y" (fmtD (pointY cp.labelPos - 22))
            , L.width_ "280"
            , L.height_ "44"
            ]
            ( L.div_
                [ makeAttributes "xmlns" "http://www.w3.org/1999/xhtml"
                , L.class_ "sn-connector-label"
                , L.style_ ("color:" <> colorVal)
                ]
                (L.toHtmlRaw mc.labelHtml)
            )

renderRing
  :: Int
  -> StepDirection
  -> Map Text Rect
  -> (Int, MeasuredRing)
  -> Maybe (Html ())
renderRing currentClick dir anchors (idx, mr) = do
  ref <- parseAnchorRef mr.targetRaw
  rect <- Map.lookup ref.target anchors
  let rg = computeRingGeometry (parseRingShape mr.shape) mr.pad rect
      vis = isClickVisible currentClick mr.clickRaw
      wasVis = wasVisibleAtPrev currentClick mr.clickRaw
      cls = overlayClasses vis wasVis dir mr.anim "sn-overlay-ring"
      colorVal = resolveSemanticColor mr.color
  pure $
    svgTag
      "g"
      [ L.class_ cls
      , makeAttributes "data-ring-idx" (T.pack (show idx))
      ]
      ( svgTag
          "path"
          [ L.class_ "sn-overlay-path"
          , makeAttributes "pathLength" "100"
          , makeAttributes "d" rg.svgD
          , makeAttributes "fill" "none"
          , makeAttributes "stroke" colorVal
          , makeAttributes "stroke-width" (fmtD mr.strokeWidth)
          , makeAttributes "stroke-linecap" "round"
          ]
          mempty
      )

svgTag :: Text -> [Attributes] -> Html () -> Html ()
svgTag = term

isClickVisible :: Int -> Maybe Text -> Bool
isClickVisible _ Nothing = True
isClickVisible current (Just raw) =
  case parseClickSpec raw of
    Right spec -> clickVisibleAt current spec
    Left _ -> True

wasVisibleAtPrev :: Int -> Maybe Text -> Bool
wasVisibleAtPrev currentClick mClickRaw
  | currentClick <= 0 = False
  | otherwise = isClickVisible (currentClick - 1) mClickRaw

overlayClasses :: Bool -> Bool -> StepDirection -> Maybe Text -> Text -> Text
overlayClasses vis wasVis dir mAnim baseCls =
  let stateCls = if vis then "sn-visible" else "sn-hidden"
      snapCls = case dir of
        StepForward
          | vis && wasVis -> "sn-snap"
          | otherwise -> ""
        StepBackward -> "sn-snap"
        StepJump -> "sn-snap"
      animCls = maybe "" (\a -> "sn-anim-" <> a) mAnim
   in T.unwords (filter (not . T.null) [baseCls, stateCls, snapCls, animCls])

resolveSemanticColor :: Text -> Text
resolveSemanticColor raw = case T.toLower (T.strip raw) of
  "accent" -> "var(--sn-accent, #2563eb)"
  "red" -> "var(--sn-red, #e11d48)"
  "green" -> "var(--sn-green, #16a34a)"
  "blue" -> "var(--sn-blue, #2563eb)"
  "amber" -> "var(--sn-amber, #d97706)"
  "purple" -> "var(--sn-purple, #9333ea)"
  "muted" -> "var(--sn-muted, #64748b)"
  other ->
    fromMaybe
      "var(--sn-accent, #2563eb)"
      (if T.null other then Nothing else Just raw)

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")
