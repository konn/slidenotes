module Slidenotes.Compiler.Config
  ( loadDeckConfigFile
  , parseTomlConfig
  , parseYamlConfig
  , applyConfigValue
  , parseSlideFrontmatter
  )
where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types qualified as Aeson
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific qualified as Sci
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import Data.Yaml qualified as Yaml
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)
import Toml qualified
import Toml.Semantics qualified as TomlSem

import Slidenotes.Compiler.Internal.IR
  ( SlideFrontmatter (..)
  , emptySlideFrontmatter
  )
import Slidenotes.Core.Types

-- | Load a @slidenotes.toml@ or @slidenotes.yaml@ file and merge it onto
-- 'defaultDeckConfig'.
loadDeckConfigFile :: FilePath -> IO (Either Text DeckConfig)
loadDeckConfigFile path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("Config file not found: " <> T.pack path))
    else case map toLowerAscii (takeExtension path) of
      ".toml" -> parseTomlConfig <$> TIO.readFile path
      ".yaml" -> parseYamlConfig <$> TIO.readFile path
      ".yml" -> parseYamlConfig <$> TIO.readFile path
      ext -> pure (Left ("Unsupported config file extension: " <> T.pack ext))
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

parseTomlConfig :: Text -> Either Text DeckConfig
parseTomlConfig raw =
  case Toml.parse raw of
    Left err -> Left ("TOML parse error: " <> T.pack err)
    Right tbl -> applyConfigValue defaultDeckConfig (tomlTableToJson tbl)

parseYamlConfig :: Text -> Either Text DeckConfig
parseYamlConfig raw =
  case Yaml.decodeEither' (TE.encodeUtf8 raw) of
    Left err ->
      Left ("YAML parse error: " <> T.pack (Yaml.prettyPrintParseException err))
    Right val -> applyConfigValue defaultDeckConfig val

tomlTableToJson :: TomlSem.Table' a -> Value
tomlTableToJson (TomlSem.MkTable tbl) =
  Object $
    KM.fromList
      [ (Key.fromText k, tomlValueToJson v)
      | (k, (_, v)) <- Map.toList tbl
      ]

tomlValueToJson :: TomlSem.Value' a -> Value
tomlValueToJson = \case
  TomlSem.Table' _ t -> tomlTableToJson t
  TomlSem.List' _ xs -> Array (V.fromList (map tomlValueToJson xs))
  TomlSem.Integer' _ i -> Number (fromInteger i)
  TomlSem.Double' _ d -> Number (Sci.fromFloatDigits d)
  TomlSem.Text' _ s -> String s
  TomlSem.Bool' _ b -> Bool b
  TomlSem.TimeOfDay' _ t -> String (T.pack (show t))
  TomlSem.ZonedTime' _ z -> String (T.pack (show z))
  TomlSem.LocalTime' _ l -> String (T.pack (show l))
  TomlSem.Day' _ d -> String (T.pack (show d))

-- | Merge a JSON/YAML/TOML 'Value' (supporting both nested TOML tables like
-- @[deck]@ / @[deck.lists]@ and flat Pandoc/Slidev frontmatter keys) onto a base 'DeckConfig'.
applyConfigValue :: DeckConfig -> Value -> Either Text DeckConfig
applyConfigValue base Null = Right base
applyConfigValue base (Object root) = do
  let deckObj = fromMaybe root (lookupObj "deck" root)
      listsObj = lookupObj "lists" deckObj `orElse` lookupObj "lists" root
      mdObj = lookupObj "markdown" root `orElse` lookupObj "markdown" deckObj
      fontsObj = lookupObj "fonts" root `orElse` lookupObj "fonts" deckObj
      mathObj = lookupObj "math" root `orElse` lookupObj "math" deckObj
      codeObj = lookupObj "code" root `orElse` lookupObj "code" deckObj
      presObj =
        lookupObj "presenter" root `orElse` lookupObj "presenter" deckObj
      scObj = lookupObj "shortcuts" root `orElse` lookupObj "shortcuts" deckObj
      lp0 = base.lists
      lp1 =
        ListPolicy
          { incremental =
              fromMaybe lp0.incremental $
                (listsObj >>= lookupBool ["incremental"])
                  `orElse` lookupBool ["incremental"] deckObj
                  `orElse` lookupBool ["incremental"] root
          , depth =
              fromMaybe lp0.depth $
                (listsObj >>= lookupListDepth ["depth"])
                  `orElse` lookupListDepth
                    [ "incremental-depth"
                    , "incremental_depth"
                    , "incrementalDepth"
                    ]
                    deckObj
                  `orElse` lookupListDepth
                    [ "incremental-depth"
                    , "incremental_depth"
                    , "incrementalDepth"
                    ]
                    root
          , animation =
              fromMaybe lp0.animation $
                parseBuildAnim
                  <$> ( (listsObj >>= lookupText ["animation"])
                          `orElse` lookupText
                            [ "list-animation"
                            , "list_animation"
                            , "listAnimation"
                            ]
                            deckObj
                          `orElse` lookupText
                            [ "list-animation"
                            , "list_animation"
                            , "listAnimation"
                            ]
                            root
                      )
          }
      md0 = base.markdown
      md1 =
        MarkdownConfig
          { extensions =
              fromMaybe md0.extensions (mdObj >>= lookupTextList ["extensions"])
          , filters =
              fromMaybe
                md0.filters
                (fmap (map T.unpack) (mdObj >>= lookupTextList ["filters"]))
          }
      f0 = base.fonts
      f1 =
        FontConfig
          { sans = fromMaybe f0.sans (fontsObj >>= lookupText ["sans"])
          , serif = fromMaybe f0.serif (fontsObj >>= lookupText ["serif"])
          , mono = fromMaybe f0.mono (fontsObj >>= lookupText ["mono"])
          }
      m0 = base.math
      m1 =
        MathConfig
          { engine = fromMaybe m0.engine (mathObj >>= lookupText ["engine"])
          , macrosFiles =
              fromMaybe m0.macrosFiles $
                fmap
                  (map T.unpack)
                  (mathObj >>= lookupTextList ["macros_files", "macrosFiles"])
          , macros =
              Map.union
                (fromMaybe Map.empty (mathObj >>= lookupTextMap ["macros"]))
                m0.macros
          , trustHtmlClass =
              fromMaybe
                m0.trustHtmlClass
                (mathObj >>= lookupBool ["trust_html_class", "trustHtmlClass"])
          }
      c0 = base.code
      c1 =
        CodeConfig
          { theme = fromMaybe c0.theme (codeObj >>= lookupText ["theme"])
          , syntaxDefs =
              fromMaybe c0.syntaxDefs $
                fmap
                  (map T.unpack)
                  (codeObj >>= lookupTextList ["syntax_defs", "syntaxDefs"])
          , lineNumbers =
              fromMaybe
                c0.lineNumbers
                (codeObj >>= lookupBool ["line_numbers", "lineNumbers"])
          }
      p0 = base.presenter
      p1 =
        PresenterConfig
          { enabled = fromMaybe p0.enabled (presObj >>= lookupBool ["enabled"])
          , showNextClick =
              fromMaybe
                p0.showNextClick
                (presObj >>= lookupBool ["show_next_click", "showNextClick"])
          , timerMinutes =
              (presObj >>= lookupInt ["timer_minutes", "timerMinutes"])
                `orElse` p0.timerMinutes
          , lanRemote =
              fromMaybe
                p0.lanRemote
                (presObj >>= lookupBool ["lan_remote", "lanRemote"])
          , bind = fromMaybe p0.bind (presObj >>= lookupText ["bind"])
          , port = fromMaybe p0.port (presObj >>= lookupInt ["port"])
          , annotationsFile =
              fmap
                T.unpack
                (presObj >>= lookupText ["annotations_file", "annotationsFile"])
                `orElse` p0.annotationsFile
          }
      s0 = base.shortcuts
      bindingsOverride =
        case scObj >>= lookupObj "bindings" of
          Nothing -> Map.empty
          Just bo ->
            Map.fromList
              [ (parseShortcutAction (Key.toText k), vals)
              | (k, v) <- KM.toList bo
              , Just vals <- [valueToTextList v]
              ]
      claimedTriggers =
        Set.fromList
          (map normalizeInputTrigger (concat (Map.elems bindingsOverride)))
      prunedDefaults =
        Map.map
          ( filter
              (\t -> not (Set.member (normalizeInputTrigger t) claimedTriggers))
          )
          s0.bindings
      s1 =
        ShortcutConfig
          { repeatInitialMs =
              fromMaybe
                s0.repeatInitialMs
                (scObj >>= lookupInt ["repeat_initial_ms", "repeatInitialMs"])
          , repeatIntervalMs =
              fromMaybe
                s0.repeatIntervalMs
                (scObj >>= lookupInt ["repeat_interval_ms", "repeatIntervalMs"])
          , bindings = Map.union bindingsOverride prunedDefaults
          }
  Right
    DeckConfig
      { title =
          fromMaybe
            base.title
            (lookupText ["title"] deckObj `orElse` lookupText ["title"] root)
      , info =
          (lookupText ["info"] deckObj `orElse` lookupText ["info"] root)
            `orElse` base.info
      , theme =
          fromMaybe
            base.theme
            (lookupText ["theme"] deckObj `orElse` lookupText ["theme"] root)
      , aspectRatio =
          fromMaybe base.aspectRatio $
            lookupText ["aspect_ratio", "aspectRatio"] deckObj
              `orElse` lookupText ["aspect_ratio", "aspectRatio"] root
      , canvasWidth =
          fromMaybe base.canvasWidth $
            lookupInt ["canvas_width", "canvasWidth"] deckObj
              `orElse` lookupInt ["canvas_width", "canvasWidth"] root
      , colorSchema =
          fromMaybe base.colorSchema $
            lookupText ["color_schema", "colorSchema"] deckObj
              `orElse` lookupText ["color_schema", "colorSchema"] root
      , transition =
          fromMaybe base.transition $
            parseSlideTransition
              <$> ( lookupText ["transition"] deckObj
                      `orElse` lookupText ["transition"] root
                  )
      , autoSpread =
          fromMaybe base.autoSpread $
            lookupBool ["auto_spread", "autoSpread"] deckObj
              `orElse` lookupBool ["auto_spread", "autoSpread"] root
      , autoLangEn =
          fromMaybe base.autoLangEn $
            lookupBool ["auto_lang_en", "autoLangEn"] deckObj
              `orElse` lookupBool ["auto_lang_en", "autoLangEn"] root
      , lists = lp1
      , markdown = md1
      , fonts = f1
      , math = m1
      , code = c1
      , presenter = p1
      , shortcuts = s1
      }
applyConfigValue _ _ =
  Left "Expected a top-level object/table for slidenotes configuration"

parseSlideFrontmatter :: Text -> Either Text (SlideFrontmatter, Value)
parseSlideFrontmatter raw
  | T.null (T.strip raw) = Right (emptySlideFrontmatter, Null)
  | otherwise =
      case Yaml.decodeEither' (TE.encodeUtf8 raw) of
        Left err ->
          Left
            ( "Slide frontmatter YAML error: "
                <> T.pack (Yaml.prettyPrintParseException err)
            )
        Right val@(Object obj) ->
          let classes = case lookupTextList ["class", "classes"] obj of
                Just xs -> xs
                Nothing -> maybe [] T.words (lookupText ["class"] obj)
              fm =
                SlideFrontmatter
                  { title = lookupText ["title"] obj
                  , layout = lookupText ["layout"] obj
                  , transition =
                      parseSlideTransition <$> lookupText ["transition"] obj
                  , transitionOut =
                      parseSlideTransition
                        <$> lookupText
                          ["transition-out", "transition_out", "transitionOut"]
                          obj
                  , classes
                  , clicks = lookupInt ["clicks"] obj
                  , incremental = lookupBool ["incremental"] obj
                  , incrementalDepth =
                      lookupListDepth
                        [ "incremental-depth"
                        , "incremental_depth"
                        , "incrementalDepth"
                        ]
                        obj
                  , listAnimation =
                      parseBuildAnim
                        <$> lookupText
                          ["list-animation", "list_animation", "listAnimation"]
                          obj
                  , background = lookupText ["background"] obj
                  }
           in Right (fm, val)
        Right Null -> Right (emptySlideFrontmatter, Null)
        Right _ -> Left "Slide frontmatter must be a YAML mapping"

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y

lookupKey :: [Text] -> Aeson.Object -> Maybe Value
lookupKey [] _ = Nothing
lookupKey (k : ks) obj =
  case KM.lookup (Key.fromText k) obj of
    Just v -> Just v
    Nothing -> lookupKey ks obj

lookupObj :: Text -> Aeson.Object -> Maybe Aeson.Object
lookupObj k obj =
  case KM.lookup (Key.fromText k) obj of
    Just (Object o) -> Just o
    _ -> Nothing

lookupText :: [Text] -> Aeson.Object -> Maybe Text
lookupText ks obj =
  case lookupKey ks obj of
    Just (String t) -> Just t
    _ -> Nothing

lookupBool :: [Text] -> Aeson.Object -> Maybe Bool
lookupBool ks obj =
  case lookupKey ks obj of
    Just (Bool b) -> Just b
    _ -> Nothing

lookupInt :: [Text] -> Aeson.Object -> Maybe Int
lookupInt ks obj =
  case lookupKey ks obj of
    Just (Number n) -> Sci.toBoundedInteger n
    _ -> Nothing

lookupListDepth :: [Text] -> Aeson.Object -> Maybe ListDepth
lookupListDepth ks obj =
  case lookupKey ks obj of
    Just (String s) | T.toLower (T.strip s) == "all" -> Just ListDepthAll
    Just (Number n) -> ListDepthLimit . max 0 <$> Sci.toBoundedInteger n
    _ -> Nothing

lookupTextList :: [Text] -> Aeson.Object -> Maybe [Text]
lookupTextList ks obj = lookupKey ks obj >>= valueToTextList

valueToTextList :: Value -> Maybe [Text]
valueToTextList = \case
  Array arr -> traverse asText (V.toList arr)
  String s -> Just [s]
  _ -> Nothing
  where
    asText (String t) = Just t
    asText _ = Nothing

lookupTextMap :: [Text] -> Aeson.Object -> Maybe (Map Text Text)
lookupTextMap ks obj =
  case lookupKey ks obj of
    Just (Object o) ->
      Just $
        Map.fromList
          [ (Key.toText k, t)
          | (k, String t) <- KM.toList o
          ]
    _ -> Nothing
