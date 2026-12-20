{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Core pure input/output types for Dunai FRP presentation widgets.
module Slidenotes.FRP.Types
  ( ThemePalette (..)
  , defaultPalette
  , chalkboardPalette
  , paletteForTheme
  , resolveThemeColor
  , WidgetEvent (..)
  , WidgetFrame (..)
  , defaultWidgetFrame
  , WidgetProps (..)
  , emptyWidgetProps
  , WidgetMSF
  )
where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Functor.Identity (Identity)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonadicStreamFunction (MSF)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

import Slidenotes.Core.Geometry (Point, Rect, pattern Point)
import Slidenotes.Core.Types (StepDirection (..))

-- | Semantic color palette synced from CSS custom properties (@--sn-*@) so
-- Haskell FRP drawings automatically match the active deck theme.
data ThemePalette = ThemePalette
  { fg :: !Text
  , bg :: !Text
  , accent :: !Text
  , muted :: !Text
  , red :: !Text
  , blue :: !Text
  , green :: !Text
  , amber :: !Text
  , purple :: !Text
  , border :: !Text
  , surface :: !Text
  }
  deriving stock (Show, Eq, Generic)

-- | Default light-mode palette matching @themes/default.css@.
defaultPalette :: ThemePalette
defaultPalette =
  ThemePalette
    { fg = "#0f172a"
    , bg = "#ffffff"
    , accent = "#2563eb"
    , muted = "#64748b"
    , red = "#e11d48"
    , blue = "#2563eb"
    , green = "#16a34a"
    , amber = "#d97706"
    , purple = "#7c3aed"
    , border = "#cbd5e1"
    , surface = "#f8fafc"
    }

-- | Slate chalkboard palette matching @themes/chalkboard.css@.
chalkboardPalette :: ThemePalette
chalkboardPalette =
  ThemePalette
    { fg = "#f1f5f2"
    , bg = "#1b2830"
    , accent = "#7dd3fc"
    , muted = "#9cb0b8"
    , red = "#fda4af"
    , blue = "#7dd3fc"
    , green = "#86efac"
    , amber = "#fcd34d"
    , purple = "#d8b4fe"
    , border = "rgba(241, 245, 242, 0.32)"
    , surface = "rgba(255, 255, 255, 0.06)"
    }

-- | Select a built-in 'ThemePalette' by theme name.
paletteForTheme :: Text -> ThemePalette
paletteForTheme name = case T.toLower (T.strip name) of
  "chalkboard" -> chalkboardPalette
  _ -> defaultPalette

-- | Resolve a semantic color token (@"green"@, @"blue"@, @"amber"@, @"purple"@,
-- @"red"@, @"accent"@, @"muted"@, @"fg"@, @"bg"@, @"border"@, @"surface"@)
-- against a 'ThemePalette', passing any unrecognized CSS color string through
-- unchanged.
resolveThemeColor :: ThemePalette -> Text -> Text
resolveThemeColor pal key = case T.toLower (T.strip key) of
  "fg" -> pal.fg
  "bg" -> pal.bg
  "accent" -> pal.accent
  "muted" -> pal.muted
  "red" -> pal.red
  "danger" -> pal.red
  "blue" -> pal.blue
  "green" -> pal.green
  "success" -> pal.green
  "amber" -> pal.amber
  "warning" -> pal.amber
  "purple" -> pal.purple
  "border" -> pal.border
  "surface" -> pal.surface
  _ -> key

-- | Per-frame input delivered to a Dunai 'WidgetMSF' by the Miso runtime (or
-- deterministic test harness). Includes measured logical-canvas anchor
-- rectangles ('anchors') so FRP diagrams can connect dynamically to DOM and
-- KaTeX @\\mark@ targets.
-- | Interactive browser pointer, hover, and button events routed into a
-- Dunai 'WidgetMSF' inside 'WidgetFrame'.
data WidgetEvent
  = WEPointerDown !Point
  | WEPointerMove !Point
  | WEPointerUp
  | WEPointerHover !(Maybe Point)
  | WEHover !(Maybe Text)
  | WEAction !Text
  deriving stock (Show, Eq, Generic)

instance ToJSON WidgetEvent where
  toJSON = \case
    WEPointerDown (Point px py) ->
      Aeson.object ["type" .= ("pointerdown" :: Text), "x" .= px, "y" .= py]
    WEPointerMove (Point px py) ->
      Aeson.object ["type" .= ("pointermove" :: Text), "x" .= px, "y" .= py]
    WEPointerUp ->
      Aeson.object ["type" .= ("pointerup" :: Text)]
    WEPointerHover (Just (Point px py)) ->
      Aeson.object ["type" .= ("pointerhover" :: Text), "x" .= px, "y" .= py]
    WEPointerHover Nothing ->
      Aeson.object ["type" .= ("pointerhover" :: Text)]
    WEHover mId ->
      Aeson.object ["type" .= ("hover" :: Text), "id" .= mId]
    WEAction name ->
      Aeson.object ["type" .= ("action" :: Text), "name" .= name]

instance FromJSON WidgetEvent where
  parseJSON = withObject "WidgetEvent" $ \o -> do
    ty :: Text <- o .: "type"
    case ty of
      "pointerdown" -> WEPointerDown <$> (Point <$> o .: "x" <*> o .: "y")
      "pointermove" -> WEPointerMove <$> (Point <$> o .: "x" <*> o .: "y")
      "pointerup" -> pure WEPointerUp
      "pointerhover" -> do
        mx <- o .:? "x"
        my <- o .:? "y"
        pure (WEPointerHover (Point <$> mx <*> my))
      "hover" -> WEHover <$> o .:? "id"
      "action" -> WEAction <$> o .: "name"
      other -> fail ("Unknown WidgetEvent type: " <> T.unpack other)

data WidgetFrame = WidgetFrame
  { click :: !Int
  , direction :: !StepDirection
  , dt :: !Double
  , elapsed :: !Double
  , width :: !Double
  , height :: !Double
  , palette :: !ThemePalette
  , anchors :: !(Map Text Rect)
  , events :: ![WidgetEvent]
  }
  deriving stock (Show, Eq, Generic)

-- | Baseline 'WidgetFrame' for tests and static previews.
defaultWidgetFrame :: WidgetFrame
defaultWidgetFrame =
  WidgetFrame
    { click = 0
    , direction = StepJump
    , dt = 1 / 60
    , elapsed = 0
    , width = 640
    , height = 320
    , palette = defaultPalette
    , anchors = Map.empty
    , events = []
    }

-- | Key-value attributes and prerendered Markdown slots passed from a
-- @::: {.widget name="..."}@ block.
data WidgetProps = WidgetProps
  { props :: !(Map Text Text)
  , slots :: !(Map Text Text)
  }
  deriving stock (Show, Eq, Generic)

-- | Empty 'WidgetProps'.
emptyWidgetProps :: WidgetProps
emptyWidgetProps = WidgetProps{props = Map.empty, slots = Map.empty}

-- | Pure Dunai Monadic Stream Function driving an isolated slide widget.
type WidgetMSF a = MSF Identity WidgetFrame a
