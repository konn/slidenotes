{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Slidenotes.Core.Types
  ( SlideIndex (..)
  , ClickIndex (..)
  , StepDirection (..)
  , BuildAnim (..)
  , parseBuildAnim
  , renderBuildAnim
  , SlideTransition (..)
  , parseSlideTransition
  , renderSlideTransition
  , ListDepth (..)
  , ListPolicy (..)
  , defaultListPolicy
  , ClickSpec (..)
  , mkClickRange
  , clickVisibleAt
  , clickMaxStep
  , parseClickSpec
  , renderClickSpec
  , TimingSpec (..)
  , emptyTimingSpec
  , MarkdownConfig (..)
  , defaultMarkdownConfig
  , FontConfig (..)
  , defaultFontConfig
  , MathConfig (..)
  , defaultMathConfig
  , CodeConfig (..)
  , defaultCodeConfig
  , PresenterConfig (..)
  , defaultPresenterConfig
  , ShortcutAction (..)
  , parseShortcutAction
  , renderShortcutAction
  , normalizeInputTrigger
  , ShortcutConfig (..)
  , defaultShortcutConfig
  , DeckConfig (..)
  , defaultDeckConfig
  )
where

import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey (..)
  , ToJSON (..)
  , ToJSONKey (..)
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Text.Read (readMaybe)

newtype SlideIndex = SlideIndex{unSlideIndex :: Int}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (Num, Enum, ToJSON, FromJSON)

newtype ClickIndex = ClickIndex{unClickIndex :: Int}
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (Num, Enum, ToJSON, FromJSON)

data StepDirection
  = StepForward
  | StepBackward
  | StepJump
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON StepDirection where
  toJSON = \case
    StepForward -> Aeson.String "forward"
    StepBackward -> Aeson.String "backward"
    StepJump -> Aeson.String "jump"

instance FromJSON StepDirection where
  parseJSON = withText "StepDirection" $ \case
    "forward" -> pure StepForward
    "backward" -> pure StepBackward
    "jump" -> pure StepJump
    other -> fail ("Unknown StepDirection: " <> T.unpack other)

data BuildAnim
  = AnimNone
  | AnimFade
  | AnimPop
  | AnimDrop
  | AnimWipeRight
  | AnimWipeLeft
  | AnimWipeDown
  | AnimWipeUp
  | AnimScale
  | AnimDraw
  | AnimCustom !Text
  deriving stock (Show, Eq, Ord, Generic)

parseBuildAnim :: Text -> BuildAnim
parseBuildAnim raw = case T.toLower (T.strip raw) of
  "none" -> AnimNone
  "fade" -> AnimFade
  "pop" -> AnimPop
  "drop" -> AnimDrop
  "wipe-right" -> AnimWipeRight
  "wipe-left" -> AnimWipeLeft
  "wipe-down" -> AnimWipeDown
  "wipe-up" -> AnimWipeUp
  "scale" -> AnimScale
  "draw" -> AnimDraw
  other -> AnimCustom other

renderBuildAnim :: BuildAnim -> Text
renderBuildAnim = \case
  AnimNone -> "none"
  AnimFade -> "fade"
  AnimPop -> "pop"
  AnimDrop -> "drop"
  AnimWipeRight -> "wipe-right"
  AnimWipeLeft -> "wipe-left"
  AnimWipeDown -> "wipe-down"
  AnimWipeUp -> "wipe-up"
  AnimScale -> "scale"
  AnimDraw -> "draw"
  AnimCustom name -> name

instance ToJSON BuildAnim where
  toJSON = Aeson.String . renderBuildAnim

instance FromJSON BuildAnim where
  parseJSON = withText "BuildAnim" (pure . parseBuildAnim)

data SlideTransition
  = TransitionNone
  | TransitionFade
  | TransitionDissolve
  | TransitionMagicMove
  | TransitionSwap
  | TransitionWipeLeft
  | TransitionWipeRight
  | TransitionWipeUp
  | TransitionWipeDown
  | TransitionSlideLeft
  | TransitionSlideRight
  | TransitionPush
  | TransitionZoom
  | TransitionCustom !Text
  deriving stock (Show, Eq, Ord, Generic)

parseSlideTransition :: Text -> SlideTransition
parseSlideTransition raw = case T.toLower (T.strip raw) of
  "none" -> TransitionNone
  "fade" -> TransitionFade
  "dissolve" -> TransitionDissolve
  "magic-move" -> TransitionMagicMove
  "view-transition" -> TransitionMagicMove
  "swap" -> TransitionSwap
  "wipe-left" -> TransitionWipeLeft
  "wipe-right" -> TransitionWipeRight
  "wipe-up" -> TransitionWipeUp
  "wipe-down" -> TransitionWipeDown
  "slide-left" -> TransitionSlideLeft
  "slide-right" -> TransitionSlideRight
  "push" -> TransitionPush
  "zoom" -> TransitionZoom
  other -> TransitionCustom other

renderSlideTransition :: SlideTransition -> Text
renderSlideTransition = \case
  TransitionNone -> "none"
  TransitionFade -> "fade"
  TransitionDissolve -> "dissolve"
  TransitionMagicMove -> "magic-move"
  TransitionSwap -> "swap"
  TransitionWipeLeft -> "wipe-left"
  TransitionWipeRight -> "wipe-right"
  TransitionWipeUp -> "wipe-up"
  TransitionWipeDown -> "wipe-down"
  TransitionSlideLeft -> "slide-left"
  TransitionSlideRight -> "slide-right"
  TransitionPush -> "push"
  TransitionZoom -> "zoom"
  TransitionCustom name -> name

instance ToJSON SlideTransition where
  toJSON = Aeson.String . renderSlideTransition

instance FromJSON SlideTransition where
  parseJSON = withText "SlideTransition" (pure . parseSlideTransition)

data ListDepth
  = ListDepthLimit !Int
  | ListDepthAll
  deriving stock (Show, Eq, Ord, Generic)

instance ToJSON ListDepth where
  toJSON = \case
    ListDepthAll -> Aeson.String "all"
    ListDepthLimit n -> Aeson.toJSON n

instance FromJSON ListDepth where
  parseJSON = \case
    Aeson.String s
      | T.toLower (T.strip s) == "all" -> pure ListDepthAll
      | otherwise -> fail ("Invalid ListDepth string: " <> T.unpack s)
    v -> ListDepthLimit . max 0 <$> parseJSON v

data ListPolicy = ListPolicy
  { incremental :: !Bool
  , depth :: !ListDepth
  , animation :: !BuildAnim
  }
  deriving stock (Show, Eq, Generic)

defaultListPolicy :: ListPolicy
defaultListPolicy =
  ListPolicy
    { incremental = False
    , depth = ListDepthLimit 2
    , animation = AnimFade
    }

instance ToJSON ListPolicy where
  toJSON lp =
    Aeson.object
      [ "incremental" .= lp.incremental
      , "depth" .= lp.depth
      , "animation" .= lp.animation
      ]

instance FromJSON ListPolicy where
  parseJSON = withObject "ListPolicy" $ \o ->
    ListPolicy
      <$> o .:? "incremental" Aeson..!= defaultListPolicy.incremental
      <*> o .:? "depth" Aeson..!= defaultListPolicy.depth
      <*> o .:? "animation" Aeson..!= defaultListPolicy.animation

data ClickSpec
  = ClickAlways
  | ClickFrom !Int
  | ClickRange !Int !Int
  deriving stock (Show, Eq, Ord, Generic)

mkClickRange :: Int -> Int -> Either Text ClickSpec
mkClickRange lo hi
  | lo < 0 || hi < 0 = Left "Click range bounds must be non-negative"
  | lo > hi = Left "Click range start must be <= end"
  | otherwise = Right (ClickRange lo hi)

clickVisibleAt :: Int -> ClickSpec -> Bool
clickVisibleAt current = \case
  ClickAlways -> True
  ClickFrom n -> current >= n
  ClickRange lo hi -> current >= lo && current <= hi

clickMaxStep :: ClickSpec -> Int
clickMaxStep = \case
  ClickAlways -> 0
  ClickFrom n -> max 0 n
  ClickRange _ hi -> max 0 hi

parseClickSpec :: Text -> Either Text ClickSpec
parseClickSpec raw =
  let txt = T.strip raw
   in case T.splitOn ".." txt of
        [single] ->
          case T.toLower single of
            "0" -> Right ClickAlways
            "always" -> Right ClickAlways
            _ -> case readMaybe (T.unpack single) of
              Just n
                | n >= 0 -> Right (if n == 0 then ClickAlways else ClickFrom n)
              _ -> Left ("Invalid click specification: " <> raw)
        [loTxt, hiTxt] ->
          case ( readMaybe (T.unpack (T.strip loTxt))
               , readMaybe (T.unpack (T.strip hiTxt))
               ) of
            (Just lo, Just hi) -> mkClickRange lo hi
            _ -> Left ("Invalid click range: " <> raw)
        _ -> Left ("Invalid click specification: " <> raw)

renderClickSpec :: ClickSpec -> Text
renderClickSpec = \case
  ClickAlways -> "0"
  ClickFrom n -> T.pack (show n)
  ClickRange lo hi -> T.pack (show lo) <> ".." <> T.pack (show hi)

instance ToJSON ClickSpec where
  toJSON = Aeson.String . renderClickSpec

instance FromJSON ClickSpec where
  parseJSON = withText "ClickSpec" $ \txt ->
    either (fail . T.unpack) pure (parseClickSpec txt)

data TimingSpec = TimingSpec
  { delayMs :: !(Maybe Int)
  , durationMs :: !(Maybe Int)
  , easing :: !(Maybe Text)
  }
  deriving stock (Show, Eq, Generic)

emptyTimingSpec :: TimingSpec
emptyTimingSpec =
  TimingSpec
    { delayMs = Nothing
    , durationMs = Nothing
    , easing = Nothing
    }

instance ToJSON TimingSpec where
  toJSON ts =
    Aeson.object
      [ "delayMs" .= ts.delayMs
      , "durationMs" .= ts.durationMs
      , "easing" .= ts.easing
      ]

instance FromJSON TimingSpec where
  parseJSON = withObject "TimingSpec" $ \o ->
    TimingSpec
      <$> o .:? "delayMs"
      <*> o .:? "durationMs"
      <*> o .:? "easing"

data MarkdownConfig = MarkdownConfig
  { extensions :: ![Text]
  , filters :: ![FilePath]
  }
  deriving stock (Show, Eq, Generic)

defaultMarkdownConfig :: MarkdownConfig
defaultMarkdownConfig =
  MarkdownConfig
    { extensions = ["+markdown_in_html_blocks", "+markdown_attribute"]
    , filters = []
    }

instance ToJSON MarkdownConfig where
  toJSON mc =
    Aeson.object
      [ "extensions" .= mc.extensions
      , "filters" .= mc.filters
      ]

instance FromJSON MarkdownConfig where
  parseJSON = withObject "MarkdownConfig" $ \o ->
    MarkdownConfig
      <$> o .:? "extensions" Aeson..!= defaultMarkdownConfig.extensions
      <*> o .:? "filters" Aeson..!= defaultMarkdownConfig.filters

data FontConfig = FontConfig
  { sans :: !Text
  , serif :: !Text
  , mono :: !Text
  }
  deriving stock (Show, Eq, Generic)

defaultFontConfig :: FontConfig
defaultFontConfig =
  FontConfig
    { sans = "Inter, -apple-system, BlinkMacSystemFont, sans-serif"
    , serif = "Georgia, serif"
    , mono = "JetBrains Mono, ui-monospace, monospace"
    }

instance ToJSON FontConfig where
  toJSON fc =
    Aeson.object
      [ "sans" .= fc.sans
      , "serif" .= fc.serif
      , "mono" .= fc.mono
      ]

instance FromJSON FontConfig where
  parseJSON = withObject "FontConfig" $ \o ->
    FontConfig
      <$> o .:? "sans" Aeson..!= defaultFontConfig.sans
      <*> o .:? "serif" Aeson..!= defaultFontConfig.serif
      <*> o .:? "mono" Aeson..!= defaultFontConfig.mono

data MathConfig = MathConfig
  { engine :: !Text
  , macrosFiles :: ![FilePath]
  , macros :: !(Map Text Text)
  , trustHtmlClass :: !Bool
  }
  deriving stock (Show, Eq, Generic)

defaultMathConfig :: MathConfig
defaultMathConfig =
  MathConfig
    { engine = "katex"
    , macrosFiles = []
    , macros = Map.empty
    , trustHtmlClass = True
    }

instance ToJSON MathConfig where
  toJSON mc =
    Aeson.object
      [ "engine" .= mc.engine
      , "macrosFiles" .= mc.macrosFiles
      , "macros" .= mc.macros
      , "trustHtmlClass" .= mc.trustHtmlClass
      ]

instance FromJSON MathConfig where
  parseJSON = withObject "MathConfig" $ \o ->
    MathConfig
      <$> o .:? "engine" Aeson..!= defaultMathConfig.engine
      <*> o .:? "macrosFiles" Aeson..!= defaultMathConfig.macrosFiles
      <*> o .:? "macros" Aeson..!= defaultMathConfig.macros
      <*> o .:? "trustHtmlClass" Aeson..!= defaultMathConfig.trustHtmlClass

data CodeConfig = CodeConfig
  { theme :: !Text
  , syntaxDefs :: ![FilePath]
  , lineNumbers :: !Bool
  }
  deriving stock (Show, Eq, Generic)

defaultCodeConfig :: CodeConfig
defaultCodeConfig =
  CodeConfig
    { theme = "pygments"
    , syntaxDefs = []
    , lineNumbers = False
    }

instance ToJSON CodeConfig where
  toJSON cc =
    Aeson.object
      [ "theme" .= cc.theme
      , "syntaxDefs" .= cc.syntaxDefs
      , "lineNumbers" .= cc.lineNumbers
      ]

instance FromJSON CodeConfig where
  parseJSON = withObject "CodeConfig" $ \o ->
    CodeConfig
      <$> o .:? "theme" Aeson..!= defaultCodeConfig.theme
      <*> o .:? "syntaxDefs" Aeson..!= defaultCodeConfig.syntaxDefs
      <*> o .:? "lineNumbers" Aeson..!= defaultCodeConfig.lineNumbers

data PresenterConfig = PresenterConfig
  { enabled :: !Bool
  , showNextClick :: !Bool
  , timerMinutes :: !(Maybe Int)
  , lanRemote :: !Bool
  , bind :: !Text
  , port :: !Int
  , annotationsFile :: !(Maybe FilePath)
  }
  deriving stock (Show, Eq, Generic)

defaultPresenterConfig :: PresenterConfig
defaultPresenterConfig =
  PresenterConfig
    { enabled = True
    , showNextClick = True
    , timerMinutes = Nothing
    , lanRemote = True
    , bind = "0.0.0.0"
    , port = 3030
    , annotationsFile = Nothing
    }

instance ToJSON PresenterConfig where
  toJSON pc =
    Aeson.object
      [ "enabled" .= pc.enabled
      , "showNextClick" .= pc.showNextClick
      , "timerMinutes" .= pc.timerMinutes
      , "lanRemote" .= pc.lanRemote
      , "bind" .= pc.bind
      , "port" .= pc.port
      , "annotationsFile" .= pc.annotationsFile
      ]

instance FromJSON PresenterConfig where
  parseJSON = withObject "PresenterConfig" $ \o ->
    PresenterConfig
      <$> o .:? "enabled" Aeson..!= defaultPresenterConfig.enabled
      <*> o .:? "showNextClick" Aeson..!= defaultPresenterConfig.showNextClick
      <*> o .:? "timerMinutes"
      <*> o .:? "lanRemote" Aeson..!= defaultPresenterConfig.lanRemote
      <*> o .:? "bind" Aeson..!= defaultPresenterConfig.bind
      <*> o .:? "port" Aeson..!= defaultPresenterConfig.port
      <*> o .:? "annotationsFile"

data ShortcutAction
  = ActNextStep
  | ActPrevStep
  | ActSlideStart
  | ActSlideEnd
  | ActFirstSlide
  | ActLastSlide
  | ActPeekPrevSlide
  | ActSkipOrReturn
  | ActToggleLaser
  | ActToggleInk
  | ActClearInk
  | ActToggleOverview
  | ActOpenPresenter
  | ActToggleFullscreen
  | ActCustom !Text
  deriving stock (Show, Eq, Ord, Generic)

parseShortcutAction :: Text -> ShortcutAction
parseShortcutAction raw = case T.toLower (T.strip raw) of
  "next_step" -> ActNextStep
  "prev_step" -> ActPrevStep
  "slide_start" -> ActSlideStart
  "slide_end" -> ActSlideEnd
  "first_slide" -> ActFirstSlide
  "last_slide" -> ActLastSlide
  "peek_prev_slide" -> ActPeekPrevSlide
  "skip_or_return" -> ActSkipOrReturn
  "toggle_laser" -> ActToggleLaser
  "toggle_ink" -> ActToggleInk
  "toggle_pen" -> ActToggleInk
  "clear_ink" -> ActClearInk
  "clear_pen" -> ActClearInk
  "toggle_overview" -> ActToggleOverview
  "open_presenter" -> ActOpenPresenter
  "toggle_fullscreen" -> ActToggleFullscreen
  "fullscreen" -> ActToggleFullscreen
  other -> ActCustom other

renderShortcutAction :: ShortcutAction -> Text
renderShortcutAction = \case
  ActNextStep -> "next_step"
  ActPrevStep -> "prev_step"
  ActSlideStart -> "slide_start"
  ActSlideEnd -> "slide_end"
  ActFirstSlide -> "first_slide"
  ActLastSlide -> "last_slide"
  ActPeekPrevSlide -> "peek_prev_slide"
  ActSkipOrReturn -> "skip_or_return"
  ActToggleLaser -> "toggle_laser"
  ActToggleInk -> "toggle_ink"
  ActClearInk -> "clear_ink"
  ActToggleOverview -> "toggle_overview"
  ActOpenPresenter -> "open_presenter"
  ActToggleFullscreen -> "toggle_fullscreen"
  ActCustom name -> name

instance ToJSON ShortcutAction where
  toJSON = Aeson.String . renderShortcutAction

instance FromJSON ShortcutAction where
  parseJSON = withText "ShortcutAction" (pure . parseShortcutAction)

instance ToJSONKey ShortcutAction where
  toJSONKey = Aeson.toJSONKeyText renderShortcutAction

instance FromJSONKey ShortcutAction where
  fromJSONKey = Aeson.FromJSONKeyText parseShortcutAction

-- | Normalize any keyboard shortcut or pointer/touch gesture token into a
-- canonical lowercase form for case- and separator-insensitive matching.
--
-- Accepts both camelCase (@"TapCenter"@, @"DoubleTap"@, @"SwipeRight"@) and
-- kebab\/snake aliases (@"tap-center"@, @"double_tap"@, @"swipe-right"@,
-- @"PageDn"@).
normalizeInputTrigger :: Text -> Text
normalizeInputTrigger raw =
  let s = T.strip raw
   in case s of
        "+" -> "+"
        _ ->
          let (prefix, hasPlusKey) =
                case T.stripSuffix "++" s of
                  Just p -> (p, True)
                  Nothing -> (s, False)
              parts = map normalizePart (T.splitOn "+" prefix)
           in T.intercalate "+" (if hasPlusKey then parts <> ["+"] else parts)
  where
    normalizePart part =
      let p = T.toLower (T.strip part)
       in if T.length p <= 1
            then p
            else case T.filter (\c -> c /= '-' && c /= '_') p of
              "pagedn" -> "pagedown"
              "pgdn" -> "pagedown"
              "pgup" -> "pageup"
              "spacebar" -> "space"
              "esc" -> "escape"
              collapsed -> collapsed

data ShortcutConfig = ShortcutConfig
  { repeatInitialMs :: !Int
  , repeatIntervalMs :: !Int
  , bindings :: !(Map ShortcutAction [Text])
  }
  deriving stock (Show, Eq, Generic)

defaultShortcutConfig :: ShortcutConfig
defaultShortcutConfig =
  ShortcutConfig
    { repeatInitialMs = 260
    , repeatIntervalMs = 60
    , bindings =
        Map.fromList
          [ ( ActNextStep
            , ["ArrowRight", "Space", "TapCenter", "ClickCenter", "SwipeLeft"]
            )
          , ( ActPrevStep
            , ["ArrowLeft", "TapLeft", "ClickLeft", "SwipeRight"]
            )
          , ( ActSlideStart
            , ["ArrowUp", "PageUp", "SwipeDown"]
            )
          , ( ActSlideEnd
            , ["ArrowDown", "PageDown", "SwipeUp"]
            )
          , (ActFirstSlide, ["Home"])
          , (ActLastSlide, ["End"])
          , (ActToggleLaser, ["l"])
          , (ActToggleInk, ["p"])
          , (ActClearInk, ["Shift+p", "Shift+d"])
          , (ActToggleOverview, ["o"])
          , (ActOpenPresenter, ["s"])
          , (ActToggleFullscreen, ["f"])
          ]
    }

instance ToJSON ShortcutConfig where
  toJSON sc =
    Aeson.object
      [ "repeatInitialMs" .= sc.repeatInitialMs
      , "repeatIntervalMs" .= sc.repeatIntervalMs
      , "bindings" .= sc.bindings
      ]

instance FromJSON ShortcutConfig where
  parseJSON = withObject "ShortcutConfig" $ \o ->
    ShortcutConfig
      <$> o
        .:? "repeatInitialMs"
        Aeson..!= defaultShortcutConfig.repeatInitialMs
      <*> o
        .:? "repeatIntervalMs"
        Aeson..!= defaultShortcutConfig.repeatIntervalMs
      <*> o .:? "bindings" Aeson..!= defaultShortcutConfig.bindings

data DeckConfig = DeckConfig
  { title :: !Text
  , info :: !(Maybe Text)
  , theme :: !Text
  , aspectRatio :: !Text
  , canvasWidth :: !Int
  , colorSchema :: !Text
  , transition :: !SlideTransition
  , autoSpread :: !Bool
  , autoLangEn :: !Bool
  , lists :: !ListPolicy
  , markdown :: !MarkdownConfig
  , fonts :: !FontConfig
  , math :: !MathConfig
  , code :: !CodeConfig
  , presenter :: !PresenterConfig
  , shortcuts :: !ShortcutConfig
  }
  deriving stock (Show, Eq, Generic)

defaultDeckConfig :: DeckConfig
defaultDeckConfig =
  DeckConfig
    { title = "Untitled Deck"
    , info = Nothing
    , theme = "default"
    , aspectRatio = "16/9"
    , canvasWidth = 1024
    , colorSchema = "auto"
    , transition = TransitionFade
    , autoSpread = True
    , autoLangEn = True
    , lists = defaultListPolicy
    , markdown = defaultMarkdownConfig
    , fonts = defaultFontConfig
    , math = defaultMathConfig
    , code = defaultCodeConfig
    , presenter = defaultPresenterConfig
    , shortcuts = defaultShortcutConfig
    }

instance ToJSON DeckConfig where
  toJSON dc =
    Aeson.object
      [ "title" .= dc.title
      , "info" .= dc.info
      , "theme" .= dc.theme
      , "aspectRatio" .= dc.aspectRatio
      , "canvasWidth" .= dc.canvasWidth
      , "colorSchema" .= dc.colorSchema
      , "transition" .= dc.transition
      , "autoSpread" .= dc.autoSpread
      , "autoLangEn" .= dc.autoLangEn
      , "lists" .= dc.lists
      , "markdown" .= dc.markdown
      , "fonts" .= dc.fonts
      , "math" .= dc.math
      , "code" .= dc.code
      , "presenter" .= dc.presenter
      , "shortcuts" .= dc.shortcuts
      ]

instance FromJSON DeckConfig where
  parseJSON = withObject "DeckConfig" $ \o ->
    DeckConfig
      <$> o .: "title"
      <*> o .:? "info"
      <*> o .:? "theme" Aeson..!= defaultDeckConfig.theme
      <*> o .:? "aspectRatio" Aeson..!= defaultDeckConfig.aspectRatio
      <*> o .:? "canvasWidth" Aeson..!= defaultDeckConfig.canvasWidth
      <*> o .:? "colorSchema" Aeson..!= defaultDeckConfig.colorSchema
      <*> o .:? "transition" Aeson..!= defaultDeckConfig.transition
      <*> o .:? "autoSpread" Aeson..!= defaultDeckConfig.autoSpread
      <*> o .:? "autoLangEn" Aeson..!= defaultDeckConfig.autoLangEn
      <*> o .:? "lists" Aeson..!= defaultDeckConfig.lists
      <*> o .:? "markdown" Aeson..!= defaultDeckConfig.markdown
      <*> o .:? "fonts" Aeson..!= defaultDeckConfig.fonts
      <*> o .:? "math" Aeson..!= defaultDeckConfig.math
      <*> o .:? "code" Aeson..!= defaultDeckConfig.code
      <*> o .:? "presenter" Aeson..!= defaultDeckConfig.presenter
      <*> o .:? "shortcuts" Aeson..!= defaultDeckConfig.shortcuts
