-- | Built-in reusable declarative presentation widgets shipped with
-- @slidenotes@ (@Box@, @Callout@, @Agenda@, @DerivationTree@, @CodeTrace@,
-- and @StepTable@).
-- All HTML markup is built via @lucid2@ (zero raw HTML string concatenation).
-- Domain-specific or animated deck widgets live in standalone deck packages
-- (e.g. @examples/showcase/@ and @examples/cdcl-sat-solvers/@) and merge with
-- 'defaultWidgetRegistry'.
module Slidenotes.FRP.Widgets
  ( WidgetFactory
  , WidgetRegistry
  , defaultWidgetRegistry
  , lookupWidget
  , renderBoxWidget
  , renderCalloutWidget
  , renderAgendaWidget
  , renderDerivationTreeWidget
  , renderCodeTraceWidget
  , renderStepTableWidget
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonadicStreamFunction (arr)
import Data.Text (Text)
import Data.Text qualified as T
import Lucid (Html)
import Lucid qualified as L
import Lucid.Base (makeAttributes)
import Text.Read (readMaybe)

import Slidenotes.FRP.Scene (renderHtml)
import Slidenotes.FRP.Types (WidgetFrame (..), WidgetMSF, WidgetProps (..))

-- | Constructor producing a stateful Dunai 'WidgetMSF' returning HTML/SVG markup.
type WidgetFactory = WidgetProps -> WidgetMSF Text

-- | Registry mapping Markdown @name="..."@ identifiers to Haskell widget factories.
type WidgetRegistry = Map Text WidgetFactory

-- | All generic built-in presentation widgets available out of the box.
defaultWidgetRegistry :: WidgetRegistry
defaultWidgetRegistry =
  Map.fromList
    [ ("Box", \wp -> arr (renderBoxWidget wp))
    , ("Callout", \wp -> arr (renderCalloutWidget wp))
    , ("Agenda", \wp -> arr (renderAgendaWidget wp))
    , ("DerivationTree", \wp -> arr (renderDerivationTreeWidget wp))
    , ("CodeTrace", \wp -> arr (renderCodeTraceWidget wp))
    , ("StepTable", \wp -> arr (renderStepTableWidget wp))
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
