-- | Pure SVG overlay synthesis for TikZ-style @.connect@ / @.arrow@ paths and
-- @.ring@ anchor highlights from measured logical-canvas anchor rectangles.
module Slidenotes.Runtime.Overlay
  ( MeasuredConnector (..)
  , MeasuredRing (..)
  , MeasuredOverlay (..)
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

-- | Render the complete logical-canvas overlay @\<svg\>@ markup (including
-- arrowheads, TikZ-style paths, labels, and anchor rings) for the current click.
buildOverlaySvg
  :: Double
  -> Double
  -> Int
  -> StepDirection
  -> MeasuredOverlay
  -> Text
buildOverlaySvg logicalW logicalH currentClick dir overlay =
  let connItems =
        mapMaybe
          (renderConnector currentClick dir overlay.anchors)
          (zip [0 :: Int ..] overlay.connectors)
      ringItems =
        mapMaybe
          (renderRing currentClick dir overlay.anchors)
          (zip [0 :: Int ..] overlay.rings)
   in if null connItems && null ringItems
        then ""
        else
          "<svg class=\"sn-overlay-svg\" viewBox=\"0 0 "
            <> fmtD logicalW
            <> " "
            <> fmtD logicalH
            <> "\" width=\""
            <> fmtD logicalW
            <> "\" height=\""
            <> fmtD logicalH
            <> "\" aria-hidden=\"true\">"
            <> "<defs>"
            <> "<marker id=\"sn-arrow-end\" viewBox=\"0 0 10 10\" refX=\"8.5\" refY=\"5\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto-start-reverse\">"
            <> "<path d=\"M 0 1.5 L 9 5 L 0 8.5 z\" fill=\"context-stroke\"/></marker>"
            <> "<marker id=\"sn-arrow-start\" viewBox=\"0 0 10 10\" refX=\"1.5\" refY=\"5\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto\">"
            <> "<path d=\"M 10 1.5 L 1 5 L 10 8.5 z\" fill=\"context-stroke\"/></marker>"
            <> "</defs>"
            <> T.concat ringItems
            <> T.concat connItems
            <> "</svg>"

renderConnector
  :: Int
  -> StepDirection
  -> Map Text Rect
  -> (Int, MeasuredConnector)
  -> Maybe Text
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
      cls = overlayClasses vis dir mc.anim "sn-overlay-connector"
      dashAttr = case spec.style of
        StyleDashed -> " stroke-dasharray=\"7 5\""
        StyleDotted -> " stroke-dasharray=\"2 5\" stroke-linecap=\"round\""
        _ -> ""
      markerStart = case spec.arrow of
        ArrowStart -> " marker-start=\"url(#sn-arrow-start)\""
        ArrowBoth -> " marker-start=\"url(#sn-arrow-start)\""
        _ -> ""
      markerEnd = case spec.arrow of
        ArrowEnd -> " marker-end=\"url(#sn-arrow-end)\""
        ArrowBoth -> " marker-end=\"url(#sn-arrow-end)\""
        _ -> ""
      colorVal = resolveSemanticColor mc.color
      pathEl =
        "<path class=\"sn-overlay-path\" pathLength=\"100\" d=\""
          <> cp.svgD
          <> "\" fill=\"none\" stroke=\""
          <> escapeAttr colorVal
          <> "\" stroke-width=\""
          <> fmtD mc.strokeWidth
          <> "\""
          <> dashAttr
          <> markerStart
          <> markerEnd
          <> "/>"
      labelEl =
        if T.null (T.strip mc.labelHtml)
          then ""
          else
            "<foreignObject x=\""
              <> fmtD (cp.labelPos.x - 140)
              <> "\" y=\""
              <> fmtD (cp.labelPos.y - 22)
              <> "\" width=\"280\" height=\"44\">"
              <> "<div xmlns=\"http://www.w3.org/1999/xhtml\" class=\"sn-connector-label\" style=\"color:"
              <> escapeAttr colorVal
              <> "\">"
              <> mc.labelHtml
              <> "</div></foreignObject>"
  pure
    ( "<g class=\""
        <> cls
        <> "\" data-connector-idx=\""
        <> T.pack (show idx)
        <> "\">"
        <> pathEl
        <> labelEl
        <> "</g>"
    )

renderRing
  :: Int
  -> StepDirection
  -> Map Text Rect
  -> (Int, MeasuredRing)
  -> Maybe Text
renderRing currentClick dir anchors (idx, mr) = do
  ref <- parseAnchorRef mr.targetRaw
  rect <- Map.lookup ref.target anchors
  let rg = computeRingGeometry (parseRingShape mr.shape) mr.pad rect
      vis = isClickVisible currentClick mr.clickRaw
      cls = overlayClasses vis dir mr.anim "sn-overlay-ring"
      colorVal = resolveSemanticColor mr.color
  pure
    ( "<g class=\""
        <> cls
        <> "\" data-ring-idx=\""
        <> T.pack (show idx)
        <> "\">"
        <> "<path class=\"sn-overlay-path\" pathLength=\"100\" d=\""
        <> rg.svgD
        <> "\" fill=\"none\" stroke=\""
        <> escapeAttr colorVal
        <> "\" stroke-width=\""
        <> fmtD mr.strokeWidth
        <> "\" stroke-linecap=\"round\"/></g>"
    )

isClickVisible :: Int -> Maybe Text -> Bool
isClickVisible _ Nothing = True
isClickVisible current (Just raw) =
  case parseClickSpec raw of
    Right spec -> clickVisibleAt current spec
    Left _ -> True

overlayClasses :: Bool -> StepDirection -> Maybe Text -> Text -> Text
overlayClasses vis dir mAnim baseCls =
  let stateCls = if vis then "sn-visible" else "sn-hidden"
      snapCls = case dir of
        StepForward -> ""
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

escapeAttr :: Text -> Text
escapeAttr =
  T.replace "&" "&amp;"
    . T.replace "\"" "&quot;"
    . T.replace "<" "&lt;"
    . T.replace ">" "&gt;"

fmtD :: Double -> Text
fmtD v = T.pack (showFFloat (Just 2) v "")
