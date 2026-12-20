module Slidenotes.Compiler.Pandoc
  ( PandocFilter (..)
  , splitDeckMarkdown
  , resolveExtensions
  , compileSlidesMarkdown
  )
where

import Control.Monad (foldM)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
  ( catMaybes
  , fromMaybe
  , isJust
  , mapMaybe
  )
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Skylighting qualified as Sky
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Text.Blaze.Html.Renderer.Text qualified as BlazeText
import Text.Pandoc qualified as Pandoc
import Text.Pandoc.Definition
import Text.Pandoc.Extensions qualified as Ext
import Text.Pandoc.Options qualified as Opt
import Text.Read (readMaybe)

import Slidenotes.Compiler.Config (applyConfigValue, parseSlideFrontmatter)
import Slidenotes.Compiler.Internal.IR
import Slidenotes.Compiler.Macros (loadAllMacros)
import Slidenotes.Core.Manifest
  ( DeckManifest (..)
  , SlideMeta (..)
  , currentManifestSchemaVersion
  )
import Slidenotes.Core.Types

-- | Pluggable Pandoc AST filter executed before slide lowering.
data PandocFilter
  = HaskellFilter !(Pandoc -> IO (Either Text Pandoc))
  | ExternalFilter !FilePath

-- | Split a Markdown deck into per-slide @(Maybe frontmatterYaml, bodyMarkdown)@ pairs.
-- Correctly ignores @---@ lines inside fenced code blocks (@```@ / @~~~@).
splitDeckMarkdown :: Text -> [(Maybe Text, Text)]
splitDeckMarkdown raw =
  let ls = T.lines (T.replace "\r\n" "\n" raw)
      (firstFm, rest0) =
        case ls of
          (l : rs) | isRuleLine l -> takeFrontmatter rs
          _ -> (Nothing, ls)
   in go firstFm [] rest0
  where
    go :: Maybe Text -> [Text] -> [Text] -> [(Maybe Text, Text)]
    go curFm acc [] = [(curFm, T.unlines (reverse acc))]
    go curFm acc (l : rs)
      | Just (fenceChar, fenceLen) <- parseFenceOpen l =
          let (fenced, afterFence) = consumeFence fenceChar fenceLen rs
           in go curFm (reverse (l : fenced) <> acc) afterFence
      | isRuleLine l =
          let finished = (curFm, T.unlines (reverse acc))
              (nextFm, afterFm) = takeFrontmatter rs
           in finished : go nextFm [] afterFm
      | otherwise = go curFm (l : acc) rs

    takeFrontmatter :: [Text] -> (Maybe Text, [Text])
    takeFrontmatter xs =
      case break isRuleLine xs of
        (candidate, _ : after)
          | not (null candidate)
              && any isYamlKeyLine candidate
              && all looksLikeYamlLine candidate
              && not (startsWithMarkdownHeading candidate) ->
              (Just (T.unlines candidate), after)
        _ -> (Nothing, xs)

    startsWithMarkdownHeading :: [Text] -> Bool
    startsWithMarkdownHeading ls' =
      case dropWhile (T.null . T.strip) ls' of
        (first : _) ->
          let s = T.stripStart first
           in "#" `T.isPrefixOf` s || "- " `T.isPrefixOf` s
        [] -> False

    isYamlKeyLine :: Text -> Bool
    isYamlKeyLine line =
      let s = T.stripStart line
       in case T.breakOn ":" s of
            (k, rest)
              | not (T.null rest) && not (T.null k) ->
                  T.all isYamlKeyChar k
                    && ( T.length rest == 1
                           || ": " `T.isPrefixOf` rest
                           || ":\t" `T.isPrefixOf` rest
                       )
            _ -> False

    isYamlKeyChar :: Char -> Bool
    isYamlKeyChar c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '_'
        || c == '-'

    looksLikeYamlLine :: Text -> Bool
    looksLikeYamlLine line =
      let s = T.strip line
       in T.null s
            || " " `T.isPrefixOf` line
            || "\t" `T.isPrefixOf` line
            || isYamlKeyLine line
            || ("#" `T.isPrefixOf` s && not ("##" `T.isPrefixOf` s))

    isRuleLine :: Text -> Bool
    isRuleLine line =
      let s = T.strip line
       in T.length s >= 3 && T.all (== '-') s

    parseFenceOpen :: Text -> Maybe (Char, Int)
    parseFenceOpen line =
      let s = T.stripStart line
       in case T.uncons s of
            Just (c, _)
              | c == '`' || c == '~' ->
                  let n = T.length (T.takeWhile (== c) s)
                   in if n >= 3 then Just (c, n) else Nothing
            _ -> Nothing

    consumeFence :: Char -> Int -> [Text] -> ([Text], [Text])
    consumeFence _ _ [] = ([], [])
    consumeFence ch len (x : xs)
      | isFenceClose ch len x = ([x], xs)
      | otherwise =
          let (more, rest) = consumeFence ch len xs
           in (x : more, rest)

    isFenceClose :: Char -> Int -> Text -> Bool
    isFenceClose ch len line =
      let s = T.strip line
          prefix = T.takeWhile (== ch) s
       in T.length prefix >= len && T.length prefix == T.length s

-- | Build Pandoc 'Ext.Extensions' starting from slidenotes' default Pandoc-flavored
-- Markdown set (including @markdown_in_html_blocks@ and @markdown_attribute@) and
-- applying user @+ext@ / @-ext@ toggles.
resolveExtensions :: [Text] -> Either Text Ext.Extensions
resolveExtensions = foldM applyOne defaultSlidenotesExtensions
  where
    applyOne exts spec =
      let trimmed = T.strip spec
       in case T.uncons trimmed of
            Just ('+', name) ->
              flip Ext.enableExtension exts <$> parseExtName name
            Just ('-', name) ->
              flip Ext.disableExtension exts <$> parseExtName name
            Just _ -> flip Ext.enableExtension exts <$> parseExtName trimmed
            Nothing -> Right exts

    parseExtName name =
      case readMaybe ("Ext_" <> T.unpack name) of
        Just ext -> Right ext
        Nothing -> Left ("Unknown Pandoc extension: " <> name)

defaultSlidenotesExtensions :: Ext.Extensions
defaultSlidenotesExtensions =
  foldl'
    (flip Ext.enableExtension)
    Ext.pandocExtensions
    [ Ext.Ext_fenced_divs
    , Ext.Ext_bracketed_spans
    , Ext.Ext_fenced_code_attributes
    , Ext.Ext_inline_code_attributes
    , Ext.Ext_header_attributes
    , Ext.Ext_link_attributes
    , Ext.Ext_tex_math_dollars
    , Ext.Ext_raw_html
    , Ext.Ext_markdown_in_html_blocks
    , Ext.Ext_markdown_attribute
    , Ext.Ext_pipe_tables
    , Ext.Ext_strikeout
    , Ext.Ext_task_lists
    ]

-- | Compile raw Markdown slides against a base 'DeckConfig', base directory (for
-- resolving relative @src=@ and macro files), and optional Pandoc AST filters.
compileSlidesMarkdown
  :: FilePath
  -> DeckConfig
  -> [PandocFilter]
  -> Text
  -> IO (Either Text CompiledDeck)
compileSlidesMarkdown baseDir baseCfg filters rawMd = do
  let rawSlides = splitDeckMarkdown rawMd
  firstSlideParsed <- case rawSlides of
    ((Just topYaml, _) : _) ->
      case parseSlideFrontmatter topYaml of
        Left err -> pure (Left err)
        Right (fm, val) ->
          case applyConfigValue baseCfg val of
            Left err -> pure (Left err)
            Right mergedCfg -> pure (Right (mergedCfg, Just fm))
    _ -> pure (Right (baseCfg, Nothing))

  case firstSlideParsed of
    Left err -> pure (Left err)
    Right (deckCfg, mFirstFm) ->
      case resolveExtensions deckCfg.markdown.extensions of
        Left err -> pure (Left err)
        Right exts -> do
          let macroPaths = map (baseDir </>) deckCfg.math.macrosFiles
          macrosRes <- loadAllMacros macroPaths deckCfg.math.macros
          case macrosRes of
            Left err -> pure (Left err)
            Right allMacros -> do
              let highlightStyle = resolveHighlightStyle deckCfg.code.theme
                  readerOpts = Opt.def{Opt.readerExtensions = exts}
                  writerOpts =
                    Opt.def
                      { Opt.writerMathMethod = Opt.PlainMath
                      , Opt.writerExtensions = exts
                      , Opt.writerHighlightMethod =
                          Opt.Skylighting highlightStyle
                      }
                  indexedSlides = zip [0 :: Int ..] rawSlides
              compiledRes <-
                traverse
                  ( compileOneSlide
                      baseDir
                      deckCfg
                      readerOpts
                      writerOpts
                      filters
                      mFirstFm
                  )
                  indexedSlides
              case sequence compiledRes of
                Left err -> pure (Left err)
                Right perSlide -> do
                  let slides = map (\(s, _, _, _) -> s) perSlide
                      fragments = Map.unions (map (\(_, f, _, _) -> f) perSlide)
                      diagnostics = concatMap (\(_, _, d, _) -> d) perSlide
                      sourceDeps =
                        dedupDeps $
                          map SourceDep macroPaths
                            <> concatMap (\(_, _, _, ds) -> ds) perSlide
                      highlightCss = T.pack (Sky.styleToCss highlightStyle)
                      manifest =
                        DeckManifest
                          { schemaVersion = currentManifestSchemaVersion
                          , config = deckCfg
                          , slides = map (.meta) slides
                          , macros = allMacros
                          }
                  pure $
                    Right
                      CompiledDeck
                        { manifest
                        , slides
                        , highlightCss
                        , extraCss = []
                        , fragments
                        , diagnostics
                        , sourceDeps
                        }

dedupDeps :: [SourceDep] -> [SourceDep]
dedupDeps = Set.toList . Set.fromList

resolveHighlightStyle :: Text -> Sky.Style
resolveHighlightStyle name =
  case T.toLower (T.strip name) of
    "kate" -> Sky.kate
    "breezedark" -> Sky.breezeDark
    "breeze-dark" -> Sky.breezeDark
    "espresso" -> Sky.espresso
    "zenburn" -> Sky.zenburn
    "haddock" -> Sky.haddock
    "monochrome" -> Sky.monochrome
    "tango" -> Sky.tango
    _ -> Sky.pygments

compileOneSlide
  :: FilePath
  -> DeckConfig
  -> Opt.ReaderOptions
  -> Opt.WriterOptions
  -> [PandocFilter]
  -> Maybe SlideFrontmatter
  -> (Int, (Maybe Text, Text))
  -> IO
       ( Either
           Text
           (CompiledSlide, Map Text Text, [CompileDiagnostic], [SourceDep])
       )
compileOneSlide
  baseDir
  deckCfg
  readerOpts
  writerOpts
  filters
  mFirstFm
  (idx, (mRawFm, bodyMd)) = do
    let fmRes =
          if idx == 0
            then Right (fromMaybe emptySlideFrontmatter mFirstFm)
            else case mRawFm of
              Nothing -> Right emptySlideFrontmatter
              Just rawFm -> fst <$> parseSlideFrontmatter rawFm
    case fmRes of
      Left err -> pure (Left err)
      Right fm ->
        case Pandoc.runPure (Pandoc.readMarkdown readerOpts bodyMd) of
          Left perr ->
            pure
              ( Left
                  ( "Pandoc parse error on slide "
                      <> T.pack (show (idx + 1))
                      <> ": "
                      <> T.pack (show perr)
                  )
              )
          Right doc0 -> do
            filteredRes <- runFilters filters doc0
            case filteredRes of
              Left err -> pure (Left err)
              Right (Pandoc _meta blocks0) -> do
                let slidePolicy = mergeListPolicy deckCfg.lists fm
                ( blocks1
                  , notesBlocks
                  , scopedCss
                  , fragsMap
                  , widgets
                  , clicksAuto
                  , diags
                  , deps
                  ) <-
                  lowerSlideBlocks
                    baseDir
                    idx
                    readerOpts
                    writerOpts
                    slidePolicy
                    blocks0
                let clicksTotal = fromMaybe clicksAuto fm.clicks
                    mTitle = fm.title `orElse` extractFirstHeading blocks0
                    layout = fromMaybe "default" fm.layout
                    renderBlocks bs =
                      case Pandoc.runPure
                        ( Pandoc.writeHtml5String
                            writerOpts
                            (Pandoc nullMeta bs)
                        ) of
                        Left perr ->
                          Left
                            ("Pandoc HTML write error: " <> T.pack (show perr))
                        Right html -> Right html
                case ( renderBlocks blocks1
                     , traverse renderBlocks (nonEmptyMaybe notesBlocks)
                     ) of
                  (Left err, _) -> pure (Left err)
                  (_, Left err) -> pure (Left err)
                  (Right bodyHtml, Right notesHtml) -> do
                    let meta =
                          SlideMeta
                            { index = SlideIndex idx
                            , title = mTitle
                            , layout
                            , transition = fm.transition
                            , transitionOut = fm.transitionOut
                            , clicksTotal
                            , classes = fm.classes
                            , hasNotes = isJust notesHtml
                            , widgets
                            }
                        slide =
                          CompiledSlide
                            { meta
                            , bodyHtml
                            , notesHtml
                            , scopedCss
                            , background = fm.background
                            }
                    pure (Right (slide, fragsMap, diags, deps))

nonEmptyMaybe :: [a] -> Maybe [a]
nonEmptyMaybe [] = Nothing
nonEmptyMaybe xs = Just xs

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y

runFilters :: [PandocFilter] -> Pandoc -> IO (Either Text Pandoc)
runFilters [] doc = pure (Right doc)
runFilters (HaskellFilter f : fs) doc = do
  res <- f doc
  case res of
    Left err -> pure (Left err)
    Right doc' -> runFilters fs doc'
runFilters (ExternalFilter path : _) _ =
  pure (Left ("External Pandoc filters are not yet supported: " <> T.pack path))

mergeListPolicy :: ListPolicy -> SlideFrontmatter -> ListPolicy
mergeListPolicy base fm =
  ListPolicy
    { incremental = fromMaybe base.incremental fm.incremental
    , depth = fromMaybe base.depth fm.incrementalDepth
    , animation = fromMaybe base.animation fm.listAnimation
    }

data LowerState = LowerState
  { nextClick :: !Int
  , maxClick :: !Int
  , widgets :: ![Text]
  , notes :: ![Block]
  , scopedCss :: ![Text]
  , fragments :: !(Map Text Text)
  , diagnostics :: ![CompileDiagnostic]
  , deps :: ![SourceDep]
  }

emptyLowerState :: LowerState
emptyLowerState =
  LowerState
    { nextClick = 0
    , maxClick = 0
    , widgets = []
    , notes = []
    , scopedCss = []
    , fragments = Map.empty
    , diagnostics = []
    , deps = []
    }

addDiag :: CompileDiagnostic -> LowerState -> LowerState
addDiag
  d
  LowerState
    { nextClick
    , maxClick
    , widgets
    , notes
    , scopedCss
    , fragments
    , diagnostics
    , deps
    } =
    LowerState
      { nextClick
      , maxClick
      , widgets
      , notes
      , scopedCss
      , fragments
      , diagnostics = d : diagnostics
      , deps
      }

addWidget :: Text -> LowerState -> LowerState
addWidget
  w
  LowerState
    { nextClick
    , maxClick
    , widgets
    , notes
    , scopedCss
    , fragments
    , diagnostics
    , deps
    } =
    LowerState
      { nextClick
      , maxClick
      , widgets = w : widgets
      , notes
      , scopedCss
      , fragments
      , diagnostics
      , deps
      }

addScopedCss :: Text -> LowerState -> LowerState
addScopedCss
  css
  LowerState
    { nextClick
    , maxClick
    , widgets
    , notes
    , scopedCss
    , fragments
    , diagnostics
    , deps
    } =
    LowerState
      { nextClick
      , maxClick
      , widgets
      , notes
      , scopedCss = scopedCss <> [css]
      , fragments
      , diagnostics
      , deps
      }

addFragment :: Text -> Text -> LowerState -> LowerState
addFragment
  k
  v
  LowerState
    { nextClick
    , maxClick
    , widgets
    , notes
    , scopedCss
    , fragments
    , diagnostics
    , deps
    } =
    LowerState
      { nextClick
      , maxClick
      , widgets
      , notes
      , scopedCss
      , fragments = Map.insert k v fragments
      , diagnostics
      , deps
      }

addDep :: SourceDep -> LowerState -> LowerState
addDep
  dep
  LowerState
    { nextClick
    , maxClick
    , widgets
    , notes
    , scopedCss
    , fragments
    , diagnostics
    , deps
    } =
    LowerState
      { nextClick
      , maxClick
      , widgets
      , notes
      , scopedCss
      , fragments
      , diagnostics
      , deps = dep : deps
      }

lowerSlideBlocks
  :: FilePath
  -> Int
  -> Opt.ReaderOptions
  -> Opt.WriterOptions
  -> ListPolicy
  -> [Block]
  -> IO
       ( [Block]
       , [Block]
       , [Text]
       , Map Text Text
       , [Text]
       , Int
       , [CompileDiagnostic]
       , [SourceDep]
       )
lowerSlideBlocks baseDir slideIdx readerOpts writerOpts policy blocks = do
  (outBlocks, st) <- goBlocks policy 0 emptyLowerState blocks
  pure
    ( outBlocks
    , st.notes
    , st.scopedCss
    , st.fragments
    , reverse st.widgets
    , st.maxClick
    , reverse st.diagnostics
    , st.deps
    )
  where
    goBlocks
      :: ListPolicy -> Int -> LowerState -> [Block] -> IO ([Block], LowerState)
    goBlocks _ _ st [] = pure ([], st)
    goBlocks pol depth st (b : bs) = do
      (mb', st1) <- goBlock pol depth st b
      (bs', st2) <- goBlocks pol depth st1 bs
      pure (mb' <> bs', st2)

    nonIncrementalPolicy :: ListPolicy -> ListPolicy
    nonIncrementalPolicy pol =
      ListPolicy
        { incremental = False
        , depth = pol.depth
        , animation = pol.animation
        }

    lowerNotes :: ListPolicy -> [Block] -> IO [Block]
    lowerNotes pol bs =
      fst <$> goBlocks (nonIncrementalPolicy pol) 0 emptyLowerState bs

    goBlock
      :: ListPolicy -> Int -> LowerState -> Block -> IO ([Block], LowerState)
    goBlock pol depth st = \case
      Div (_, cls, _) inner
        | "notes" `elem` cls -> do
            inner' <- lowerNotes pol inner
            pure ([], st{notes = st.notes <> inner'})
      RawBlock (Format "html") raw
        | Just noteText <- extractHtmlComment raw ->
            case Pandoc.runPure (Pandoc.readMarkdown readerOpts noteText) of
              Right (Pandoc _ noteBs) -> do
                noteBs' <- lowerNotes pol noteBs
                pure ([], st{notes = st.notes <> noteBs'})
              Left _ -> pure ([], st)
        | Just cssText <- extractStyleTag raw ->
            pure ([], addScopedCss cssText st)
      CodeBlock (_, cls, _) code
        | "slide-style" `elem` cls ->
            pure ([], addScopedCss code st)
      Div (ident, cls, _) inner
        | "fragment" `elem` cls && not (T.null ident) -> do
            (inner', st1) <- goBlocks pol depth st inner
            let fragHtml =
                  case Pandoc.runPure
                    ( Pandoc.writeHtml5String
                        writerOpts
                        (Pandoc nullMeta inner')
                    ) of
                    Right h -> h
                    Left _ -> ""
            pure ([], addFragment ident fragHtml st1)
      Div attr@(_, cls, _) inner
        | "widget" `elem` cls ->
            lowerWidget baseDir slideIdx writerOpts pol depth st attr inner
        | "connect" `elem` cls || "connector" `elem` cls || "arrow" `elem` cls ->
            lowerConnector slideIdx pol depth st attr inner
        | "ring" `elem` cls ->
            lowerRing slideIdx pol depth st attr inner
        | "columns" `elem` cls ->
            lowerColumns slideIdx pol depth st attr inner
        | "column" `elem` cls ->
            lowerColumn slideIdx pol depth st attr inner
      Div (ident, cls, kvs) inner
        | "incremental" `elem` cls || "clicks" `elem` cls -> do
            let pol' = overridePolicyFromAttrs True pol cls kvs
            (inner', st1) <- goBlocks pol' depth st inner
            let cls' = filter (`notElem` ["incremental", "clicks"]) cls
            pure ([Div (ident, cls', kvs) inner'], st1)
        | "nonincremental" `elem` cls || "static" `elem` cls -> do
            let pol' =
                  ListPolicy
                    { incremental = False
                    , depth = pol.depth
                    , animation = pol.animation
                    }
            (inner', st1) <- goBlocks pol' depth st inner
            let cls' = filter (`notElem` ["nonincremental", "static"]) cls
            pure ([Div (ident, cls', kvs) inner'], st1)
      Div attr inner -> do
        let (attr', st1) = lowerAttrs slideIdx st attr
        (inner', st2) <- goBlocks pol depth st1 inner
        pure ([Div attr' inner'], st2)
      BulletList items -> do
        (renderedItems, st1) <- lowerListItems pol (depth + 1) st items
        pure
          ( [ RawBlock
                (Format "html")
                ("<ul class=\"sn-list\">" <> T.concat renderedItems <> "</ul>")
            ]
          , st1
          )
      OrderedList listAttr items -> do
        (renderedItems, st1) <- lowerListItems pol (depth + 1) st items
        let (startNum, _, _) = listAttr
            startAttr =
              if startNum == 1
                then ""
                else " start=\"" <> T.pack (show startNum) <> "\""
        pure
          ( [ RawBlock
                (Format "html")
                ( "<ol class=\"sn-list\""
                    <> startAttr
                    <> ">"
                    <> T.concat renderedItems
                    <> "</ol>"
                )
            ]
          , st1
          )
      CodeBlock attr code -> do
        let (rendered, st1) = lowerCodeBlock slideIdx st attr code
        pure ([rendered], st1)
      Header lvl attr inlines -> do
        let (attr', st1) = lowerAttrs slideIdx st attr
            (inlines', st2) = lowerInlines slideIdx st1 inlines
        pure ([Header lvl attr' inlines'], st2)
      Para inlines -> do
        let (inlines', st1) = lowerInlines slideIdx st inlines
        pure ([Para inlines'], st1)
      Plain inlines -> do
        let (inlines', st1) = lowerInlines slideIdx st inlines
        pure ([Plain inlines'], st1)
      BlockQuote inner -> do
        (inner', st1) <- goBlocks pol depth st inner
        pure ([BlockQuote inner'], st1)
      LineBlock lineInlines -> do
        let (lines', st1) = lowerLineInlines slideIdx st lineInlines
        pure ([LineBlock lines'], st1)
      DefinitionList defs -> do
        (defs', st1) <- lowerDefList pol depth st defs
        pure ([DefinitionList defs'], st1)
      Table attr cap colSpecs thead tbodies tfoot -> do
        let (attr', st1) = lowerAttrs slideIdx st attr
        (cap', st2) <- lowerCaption pol depth st1 cap
        (thead', st3) <- lowerTableHead pol depth st2 thead
        (tbodies', st4) <- lowerTableBodies pol depth st3 tbodies
        (tfoot', st5) <- lowerTableFoot pol depth st4 tfoot
        pure ([Table attr' cap' colSpecs thead' tbodies' tfoot'], st5)
      Figure attr cap body -> do
        let (attr', st1) = lowerAttrs slideIdx st attr
        (cap', st2) <- lowerCaption pol depth st1 cap
        (body', st3) <- goBlocks pol depth st2 body
        pure ([Figure attr' cap' body'], st3)
      HorizontalRule -> pure ([HorizontalRule], st)
      b@(RawBlock _ _) -> pure ([b], st)

    lowerLineInlines
      :: Int -> LowerState -> [[Inline]] -> ([[Inline]], LowerState)
    lowerLineInlines _ st [] = ([], st)
    lowerLineInlines sIdx st (l : ls) =
      let (l', st1) = lowerInlines sIdx st l
          (ls', st2) = lowerLineInlines sIdx st1 ls
       in (l' : ls', st2)

    lowerDefList
      :: ListPolicy
      -> Int
      -> LowerState
      -> [([Inline], [[Block]])]
      -> IO ([([Inline], [[Block]])], LowerState)
    lowerDefList _ _ st [] = pure ([], st)
    lowerDefList pol depth st ((termInl, defBlocks) : rest) = do
      let (term', st1) = lowerInlines slideIdx st termInl
      (defs', st2) <- lowerBlockGroups pol depth st1 defBlocks
      (rest', st3) <- lowerDefList pol depth st2 rest
      pure ((term', defs') : rest', st3)

    lowerBlockGroups
      :: ListPolicy
      -> Int
      -> LowerState
      -> [[Block]]
      -> IO ([[Block]], LowerState)
    lowerBlockGroups _ _ st [] = pure ([], st)
    lowerBlockGroups pol depth st (bs : more) = do
      (bs', st1) <- goBlocks pol depth st bs
      (more', st2) <- lowerBlockGroups pol depth st1 more
      pure (bs' : more', st2)

    lowerCaption
      :: ListPolicy -> Int -> LowerState -> Caption -> IO (Caption, LowerState)
    lowerCaption pol depth st (Caption mShort longBs) = do
      let (mShort', st1) = case mShort of
            Nothing -> (Nothing, st)
            Just s ->
              let (s', st') = lowerInlines slideIdx st s in (Just s', st')
      (longBs', st2) <- goBlocks pol depth st1 longBs
      pure (Caption mShort' longBs', st2)

    lowerTableHead
      :: ListPolicy
      -> Int
      -> LowerState
      -> TableHead
      -> IO (TableHead, LowerState)
    lowerTableHead pol depth st (TableHead attr rows) = do
      (rows', st1) <- lowerTableRows pol depth st rows
      pure (TableHead attr rows', st1)

    lowerTableFoot
      :: ListPolicy
      -> Int
      -> LowerState
      -> TableFoot
      -> IO (TableFoot, LowerState)
    lowerTableFoot pol depth st (TableFoot attr rows) = do
      (rows', st1) <- lowerTableRows pol depth st rows
      pure (TableFoot attr rows', st1)

    lowerTableBodies
      :: ListPolicy
      -> Int
      -> LowerState
      -> [TableBody]
      -> IO ([TableBody], LowerState)
    lowerTableBodies _ _ st [] = pure ([], st)
    lowerTableBodies pol depth st (TableBody attr rhc hRows bRows : rest) = do
      (hRows', st1) <- lowerTableRows pol depth st hRows
      (bRows', st2) <- lowerTableRows pol depth st1 bRows
      (rest', st3) <- lowerTableBodies pol depth st2 rest
      pure (TableBody attr rhc hRows' bRows' : rest', st3)

    lowerTableRows
      :: ListPolicy -> Int -> LowerState -> [Row] -> IO ([Row], LowerState)
    lowerTableRows _ _ st [] = pure ([], st)
    lowerTableRows pol depth st (Row attr cells : rest) = do
      let (attr', st1) = lowerAttrs slideIdx st attr
      (cells', st2) <- lowerTableCells pol depth st1 cells
      (rest', st3) <- lowerTableRows pol depth st2 rest
      pure (Row attr' cells' : rest', st3)

    lowerTableCells
      :: ListPolicy -> Int -> LowerState -> [Cell] -> IO ([Cell], LowerState)
    lowerTableCells _ _ st [] = pure ([], st)
    lowerTableCells pol depth st (Cell attr align rSpan cSpan bs : rest) = do
      let (attr', st1) = lowerAttrs slideIdx st attr
      (bs', st2) <- goBlocks pol depth st1 bs
      (rest', st3) <- lowerTableCells pol depth st2 rest
      pure (Cell attr' align rSpan cSpan bs' : rest', st3)

    lowerListItems
      :: ListPolicy -> Int -> LowerState -> [[Block]] -> IO ([Text], LowerState)
    lowerListItems _ _ st [] = pure ([], st)
    lowerListItems pol depth st (itemBlocks : rest) = do
      let (liftedAttr, cleanedItem) = liftListItemAttrs itemBlocks
          autoStep = pol.incremental && withinDepth depth pol.depth
          (liAttr, st1) =
            lowerListItemAttrs slideIdx autoStep pol.animation st liftedAttr
      (loweredItem, st2) <- goBlocks pol depth st1 cleanedItem
      let itemHtml =
            case Pandoc.runPure
              (Pandoc.writeHtml5String writerOpts (Pandoc nullMeta loweredItem)) of
              Right h -> stripOuterSinglePara h
              Left _ -> ""
          liTag = "<li" <> renderHtmlAttrs liAttr <> ">" <> itemHtml <> "</li>"
      (moreTags, st3) <- lowerListItems pol depth st2 rest
      pure (liTag : moreTags, st3)

    lowerColumns
      :: Int
      -> ListPolicy
      -> Int
      -> LowerState
      -> Attr
      -> [Block]
      -> IO ([Block], LowerState)
    lowerColumns sIdx pol depth st (ident, cls, kvs) inner = do
      let (baseAttr, st1) = lowerAttrs sIdx st (ident, cls, kvs)
          (_, cls1, kvs1) = baseAttr
          mRatio = lookup "ratio" kvs1
          mCols = lookup "cols" kvs1
          mGap = lookup "gap" kvs1
          mAlign = lookup "align" kvs1
          gridTemplate =
            case mCols of
              Just c -> Just ("grid-template-columns:" <> c)
              Nothing ->
                fmap
                  (\r -> "grid-template-columns:" <> parseColumnRatio r)
                  mRatio
          isGrid = isJust gridTemplate
          styleParts =
            catMaybes
              [ gridTemplate
              , fmap (\g -> "gap:" <> normalizeCssLength g) mGap
              , fmap (\a -> "align-items:" <> a) mAlign
              ]
          cls2 =
            (if isGrid then ("sn-columns-grid" :) else id)
              ("sn-columns" : filter (/= "columns") cls1)
          kvs2 =
            appendInlineStyle styleParts $
              filter
                (\(k, _) -> k `notElem` ["ratio", "cols", "gap", "align"])
                kvs1
      (inner', st2) <- goBlocks pol depth st1 inner
      pure ([Div (ident, cls2, kvs2) inner'], st2)

    lowerColumn
      :: Int
      -> ListPolicy
      -> Int
      -> LowerState
      -> Attr
      -> [Block]
      -> IO ([Block], LowerState)
    lowerColumn sIdx pol depth st (ident, cls, kvs) inner = do
      let (baseAttr, st1) = lowerAttrs sIdx st (ident, cls, kvs)
          (_, cls1, kvs1) = baseAttr
          mWidth = lookup "width" kvs1 `orElse` lookup "w" kvs1
          styleParts =
            case mWidth of
              Nothing -> []
              Just w ->
                let len = normalizeCssLength w
                 in ["flex:0 0 " <> len, "width:" <> len]
          cls2 = "sn-column" : filter (/= "column") cls1
          kvs2 =
            appendInlineStyle styleParts $
              filter (\(k, _) -> k `notElem` ["width", "w"]) kvs1
      (inner', st2) <- goBlocks pol depth st1 inner
      pure ([Div (ident, cls2, kvs2) inner'], st2)

    lowerConnector
      :: Int
      -> ListPolicy
      -> Int
      -> LowerState
      -> Attr
      -> [Block]
      -> IO ([Block], LowerState)
    lowerConnector sIdx pol depth st (ident, cls, kvs) inner = do
      let (baseAttr, st1) = lowerAttrs sIdx st (ident, cls, kvs)
          (_, cls1, kvs1) = baseAttr
          mFrom = lookup "from" kvs1
          mTo = lookup "to" kvs1
          stDiag =
            if isJust mFrom && isJust mTo
              then st1
              else
                addDiag
                  ( CompileDiagnostic
                      DiagError
                      (Just sIdx)
                      "Connector block requires both from=\"...\" and to=\"...\" attributes"
                  )
                  st1
          defaultArrow = if "arrow" `elem` cls then Just "end" else Nothing
          arrowVal = lookup "arrow" kvs1 `orElse` defaultArrow
          dataPairs =
            catMaybes
              [ ("data-from",) <$> mFrom
              , ("data-to",) <$> mTo
              , ("data-bend",) <$> lookup "bend" kvs1
              , ("data-out",) <$> lookup "out" kvs1
              , ("data-in",) <$> lookup "in" kvs1
              , ("data-elbow",) <$> lookup "elbow" kvs1
              , ("data-arrow",) <$> arrowVal
              , ("data-line-style",)
                  <$> (lookup "line" kvs1 `orElse` lookup "style" kvs1)
              , ("data-color",) <$> lookup "color" kvs1
              , ("data-stroke",) <$> lookup "stroke" kvs1
              , ("data-pad",) <$> lookup "pad" kvs1
              ]
          consumedKeys =
            [ "from"
            , "to"
            , "bend"
            , "out"
            , "in"
            , "elbow"
            , "arrow"
            , "line"
            , "style"
            , "color"
            , "stroke"
            , "pad"
            ]
          cls2 =
            "sn-connector"
              : filter (`notElem` ["connect", "connector", "arrow"]) cls1
          kvs2 = filter (\(k, _) -> k `notElem` consumedKeys) kvs1 <> dataPairs
      (inner', st2) <- goBlocks pol depth stDiag inner
      pure ([Div (ident, cls2, kvs2) inner'], st2)

    lowerRing
      :: Int
      -> ListPolicy
      -> Int
      -> LowerState
      -> Attr
      -> [Block]
      -> IO ([Block], LowerState)
    lowerRing sIdx pol depth st (ident, cls, kvs) inner = do
      let (baseAttr, st1) = lowerAttrs sIdx st (ident, cls, kvs)
          (_, cls1, kvs1) = baseAttr
          mTarget = lookup "target" kvs1 `orElse` lookup "on" kvs1
          stDiag =
            if isJust mTarget
              then st1
              else
                addDiag
                  ( CompileDiagnostic
                      DiagError
                      (Just sIdx)
                      "Ring block requires target=\"#id\" attribute"
                  )
                  st1
          dataPairs =
            catMaybes
              [ ("data-target",) <$> mTarget
              , ("data-shape",) <$> lookup "shape" kvs1
              , ("data-pad",) <$> lookup "pad" kvs1
              , ("data-color",) <$> lookup "color" kvs1
              , ("data-stroke",) <$> lookup "stroke" kvs1
              ]
          consumedKeys = ["target", "on", "shape", "pad", "color", "stroke"]
          cls2 = "sn-ring" : filter (/= "ring") cls1
          kvs2 = filter (\(k, _) -> k `notElem` consumedKeys) kvs1 <> dataPairs
      (inner', st2) <- goBlocks pol depth stDiag inner
      pure ([Div (ident, cls2, kvs2) inner'], st2)

    lowerWidget
      :: FilePath
      -> Int
      -> Opt.WriterOptions
      -> ListPolicy
      -> Int
      -> LowerState
      -> Attr
      -> [Block]
      -> IO ([Block], LowerState)
    lowerWidget dir sIdx wOpts pol depth st (ident, cls, kvs) inner = do
      let mName = lookup "name" kvs
          widgetName = fromMaybe "UnknownWidget" mName
          stDiag =
            if isJust mName
              then st
              else
                addDiag
                  ( CompileDiagnostic
                      DiagError
                      (Just sIdx)
                      "Widget div is missing required name=\"...\" attribute"
                  )
                  st
          (baseAttr, st1) = lowerAttrs sIdx stDiag (ident, cls, kvs)
          st2 = registerWidgetSteps kvs (addWidget widgetName st1)
      (srcSlotHtml, st3) <- case lookup "src" kvs of
        Nothing -> pure ("", st2)
        Just relPath -> do
          let fullPath = dir </> T.unpack relPath
          exists <- doesFileExist fullPath
          if not exists
            then
              pure
                ( ""
                , addDep
                    (SourceDep fullPath)
                    ( addDiag
                        ( CompileDiagnostic
                            DiagError
                            (Just sIdx)
                            ("Widget src file not found: " <> relPath)
                        )
                        st2
                    )
                )
            else do
              fileContent <- TIO.readFile fullPath
              let slotTemplate =
                    "<template data-slot=\"src\" data-src=\""
                      <> escapeHtmlAttr relPath
                      <> "\">"
                      <> escapeHtmlText fileContent
                      <> "</template>"
              pure (slotTemplate, addDep (SourceDep fullPath) st2)
      (slotHtmls, overlayHtmls, defaultBlocks, st4) <-
        partitionWidgetBody pol depth wOpts st3 inner
      let defaultSlotHtml =
            case defaultBlocks of
              [] -> ""
              bs ->
                case Pandoc.runPure
                  (Pandoc.writeHtml5String wOpts (Pandoc nullMeta bs)) of
                  Right h ->
                    "<template data-slot=\"default\">" <> h <> "</template>"
                  Left _ -> ""
          propsMap =
            Map.fromList
              [ (k, v)
              | (k, v) <- kvs
              , k
                  `notElem` [ "name"
                            , "click"
                            , "after"
                            , "dur"
                            , "ease"
                            , "move"
                            , "class-at"
                            ]
              ]
          propsJson = TE.decodeUtf8 (BSL.toStrict (Aeson.encode propsMap))
          (_, finalCls, finalKvs) = baseAttr
          widgetAttr =
            ( ident
            , "sn-widget" : filter (/= "widget") finalCls
            , ("data-widget", widgetName) : ("data-props", propsJson) : finalKvs
            )
          rendered =
            "<div"
              <> renderHtmlAttrs widgetAttr
              <> ">"
              <> srcSlotHtml
              <> defaultSlotHtml
              <> T.concat slotHtmls
              <> T.concat overlayHtmls
              <> "</div>"
      pure ([RawBlock (Format "html") rendered], st4)

    partitionWidgetBody
      :: ListPolicy
      -> Int
      -> Opt.WriterOptions
      -> LowerState
      -> [Block]
      -> IO ([Text], [Text], [Block], LowerState)
    partitionWidgetBody _ _ _ st [] = pure ([], [], [], st)
    partitionWidgetBody pol depth wOpts st (b : bs) =
      case b of
        Div (_, cls, kvs) body
          | "slot" `elem` cls -> do
              let slotName = fromMaybe "default" (lookup "name" kvs)
              (body', st1) <- goBlocks pol depth st body
              let html =
                    case Pandoc.runPure
                      (Pandoc.writeHtml5String wOpts (Pandoc nullMeta body')) of
                      Right h ->
                        "<template data-slot=\""
                          <> escapeHtmlAttr slotName
                          <> "\">"
                          <> h
                          <> "</template>"
                      Left _ -> ""
              (sMore, oMore, dMore, st2) <-
                partitionWidgetBody pol depth wOpts st1 bs
              pure (html : sMore, oMore, dMore, st2)
          | "overlay" `elem` cls -> do
              (body', st1) <- goBlocks pol depth st body
              let styleStr = buildOverlayStyle kvs
                  html =
                    case Pandoc.runPure
                      (Pandoc.writeHtml5String wOpts (Pandoc nullMeta body')) of
                      Right h ->
                        "<div class=\"sn-widget-overlay\" style=\""
                          <> escapeHtmlAttr styleStr
                          <> "\">"
                          <> h
                          <> "</div>"
                      Left _ -> ""
              (sMore, oMore, dMore, st2) <-
                partitionWidgetBody pol depth wOpts st1 bs
              pure (sMore, html : oMore, dMore, st2)
        other -> do
          (lowered, st1) <- goBlock pol depth st other
          (sMore, oMore, dMore, st2) <-
            partitionWidgetBody pol depth wOpts st1 bs
          pure (sMore, oMore, lowered <> dMore, st2)

buildOverlayStyle :: [(Text, Text)] -> Text
buildOverlayStyle kvs =
  let posKeys = ["top", "right", "bottom", "left", "width", "height"]
      parts = [k <> ":" <> v | (k, v) <- kvs, k `elem` posKeys]
      extra = maybe [] (: []) (lookup "style" kvs)
   in T.intercalate ";" (parts <> extra)

registerWidgetSteps :: [(Text, Text)] -> LowerState -> LowerState
registerWidgetSteps kvs st =
  case lookup "steps" kvs >>= readMaybe . T.unpack of
    Just steps
      | steps > 0 ->
          let startAt = case lookup "at" kvs >>= readMaybe . T.unpack of
                Just a -> a
                Nothing -> st.nextClick + 1
              endStep = startAt + steps - 1
           in st
                { nextClick = max st.nextClick endStep
                , maxClick = max st.maxClick endStep
                }
    _ -> st

overridePolicyFromAttrs
  :: Bool -> ListPolicy -> [Text] -> [(Text, Text)] -> ListPolicy
overridePolicyFromAttrs inc base cls kvs =
  let depth' = case lookup "depth" kvs of
        Just d
          | T.toLower (T.strip d) == "all" -> ListDepthAll
          | Just n <- readMaybe (T.unpack d) -> ListDepthLimit (max 0 n)
        _ -> base.depth
      anim' =
        fromMaybe base.animation $
          (parseBuildAnim <$> lookup "anim" kvs)
            `orElse` findAnimClass cls
   in ListPolicy{incremental = inc, depth = depth', animation = anim'}

withinDepth :: Int -> ListDepth -> Bool
withinDepth _ ListDepthAll = True
withinDepth d (ListDepthLimit lim) = d <= lim

liftListItemAttrs :: [Block] -> (Attr, [Block])
liftListItemAttrs = \case
  (Plain [Span attr inner] : rest) -> (attr, Plain inner : rest)
  (Para [Span attr inner] : rest) -> (attr, Para inner : rest)
  (Plain inlines : rest)
    | Just (attr, trimmed) <- extractTrailingMarker inlines ->
        (attr, Plain trimmed : rest)
  (Para inlines : rest)
    | Just (attr, trimmed) <- extractTrailingMarker inlines ->
        (attr, Para trimmed : rest)
  other -> (nullAttr, other)
  where
    extractTrailingMarker :: [Inline] -> Maybe (Attr, [Inline])
    extractTrailingMarker xs =
      case reverse xs of
        (Span attr [] : revRest) ->
          Just (attr, dropTrailingSpace (reverse revRest))
        _ -> Nothing

    dropTrailingSpace :: [Inline] -> [Inline]
    dropTrailingSpace xs =
      case reverse xs of
        (Space : r) -> reverse r
        _ -> xs

lowerListItemAttrs
  :: Int -> Bool -> BuildAnim -> LowerState -> Attr -> (Attr, LowerState)
lowerListItemAttrs slideIdx autoStep defaultAnim st (ident, cls, kvs) =
  let hasExplicitClick =
        "click" `elem` map fst kvs || "click" `elem` cls || "always" `elem` cls
      cls1 =
        if autoStep && not hasExplicitClick
          then "click" : ensureAnimClass defaultAnim cls
          else cls
   in lowerAttrs slideIdx st (ident, cls1, kvs)
  where
    ensureAnimClass anim cs =
      if isJust (findAnimClass cs) || anim == AnimNone
        then cs
        else renderBuildAnim anim : cs

lowerInlines :: Int -> LowerState -> [Inline] -> ([Inline], LowerState)
lowerInlines _ st [] = ([], st)
lowerInlines slideIdx st (i : is) =
  let (i', st1) = lowerInline slideIdx st i
      (is', st2) = lowerInlines slideIdx st1 is
   in (i' : is', st2)

lowerInline :: Int -> LowerState -> Inline -> (Inline, LowerState)
lowerInline slideIdx st = \case
  Span attr inner ->
    let (attr', st1) = lowerAttrs slideIdx st attr
        (inner', st2) = lowerInlines slideIdx st1 inner
     in (Span attr' inner', st2)
  Math InlineMath tex ->
    ( RawInline
        (Format "html")
        ( "<span class=\"sn-math sn-math-inline\">"
            <> escapeHtmlText tex
            <> "</span>"
        )
    , st
    )
  Math DisplayMath tex ->
    ( RawInline
        (Format "html")
        ( "<div class=\"sn-math sn-math-display\">"
            <> escapeHtmlText tex
            <> "</div>"
        )
    , st
    )
  Emph inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Emph inner', st1)
  Strong inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Strong inner', st1)
  Strikeout inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Strikeout inner', st1)
  Underline inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Underline inner', st1)
  Superscript inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Superscript inner', st1)
  Subscript inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Subscript inner', st1)
  SmallCaps inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (SmallCaps inner', st1)
  Quoted qt inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Quoted qt inner', st1)
  Cite cites inner ->
    let (inner', st1) = lowerInlines slideIdx st inner
     in (Cite cites inner', st1)
  Link attr inner tgt ->
    let (attr', st1) = lowerAttrs slideIdx st attr
        (inner', st2) = lowerInlines slideIdx st1 inner
     in (Link attr' inner' tgt, st2)
  Image attr alt tgt ->
    let (attr', st1) = lowerAttrs slideIdx st attr
     in (Image attr' alt tgt, st1)
  other -> (other, st)

lowerAttrs :: Int -> LowerState -> Attr -> (Attr, LowerState)
lowerAttrs slideIdx st (ident, cls, kvs) =
  let (mClickSpec, st1) = resolveClickAttr slideIdx st cls kvs
      mAnim = (parseBuildAnim <$> lookup "anim" kvs) `orElse` findAnimClass cls
      mMove =
        lookup "move" kvs
          `orElse` ( if "move" `elem` cls && not (T.null ident)
                       then Just ident
                       else Nothing
                   )
      mClassAt = lookup "class-at" kvs
      mAfter = lookup "after" kvs
      mDur = lookup "dur" kvs
      mEase = lookup "ease" kvs
      mMark = lookup "mark" kvs
      isPin = "pin" `elem` cls || "abs" `elem` cls
      pinStyles =
        if not isPin
          then []
          else
            catMaybes
              [ fmap (\v -> "left:" <> normalizeCssLength v) (lookup "x" kvs `orElse` lookup "left" kvs)
              , fmap (\v -> "top:" <> normalizeCssLength v) (lookup "y" kvs `orElse` lookup "top" kvs)
              , fmap (\v -> "right:" <> normalizeCssLength v) (lookup "right" kvs)
              , fmap (\v -> "bottom:" <> normalizeCssLength v) (lookup "bottom" kvs)
              , fmap (\v -> "width:" <> normalizeCssLength v) (lookup "w" kvs `orElse` lookup "width" kvs)
              , fmap (\v -> "height:" <> normalizeCssLength v) (lookup "h" kvs `orElse` lookup "height" kvs)
              , fmap (\v -> "z-index:" <> v) (lookup "z" kvs `orElse` lookup "z-index" kvs)
              , fmap (\v -> "rotate:" <> normalizeCssAngle v) (lookup "rotate" kvs)
              , lookup "anchor" kvs >>= pinAnchorTranslate
              ]
      pinConsumed =
        if not isPin
          then []
          else
            [ "x"
            , "y"
            , "left"
            , "top"
            , "right"
            , "bottom"
            , "w"
            , "width"
            , "h"
            , "height"
            , "z"
            , "z-index"
            , "rotate"
            , "anchor"
            ]
      st2 = bumpFromClassAt mClassAt st1
      extraKvs =
        catMaybes
          [ (\c -> ("data-click", renderClickSpec c)) <$> mClickSpec
          , (\a -> ("data-anim", renderBuildAnim a)) <$> mAnim
          , ("data-move",) <$> mMove
          , ("data-anchor",) <$> mMark
          , ("data-class-at",) <$> mClassAt
          , ("data-delay",) <$> mAfter
          , ("data-dur",) <$> mDur
          , ("data-ease",) <$> mEase
          ]
      cleanedCls =
        ( if isJust mClickSpec && mClickSpec /= Just ClickAlways
            then ("sn-click" :)
            else id
        )
          . (if isJust mMove then ("sn-move" :) else id)
          . (if isJust mMark then ("sn-anchor" :) else id)
          . (if isPin then ("sn-pin" :) else id)
          $ filter (`notElem` ["click", "always", "pin", "abs"]) cls
      baseKvs =
        filter
          ( \(k, _) ->
              k
                `notElem` ( [ "click"
                            , "anim"
                            , "move"
                            , "mark"
                            , "class-at"
                            , "after"
                            , "dur"
                            , "ease"
                            ]
                              <> pinConsumed
                          )
          )
          kvs
      cleanedKvs = appendInlineStyle pinStyles baseKvs <> extraKvs
   in ((ident, cleanedCls, cleanedKvs), st2)

resolveClickAttr
  :: Int
  -> LowerState
  -> [Text]
  -> [(Text, Text)]
  -> (Maybe ClickSpec, LowerState)
resolveClickAttr slideIdx st cls kvs
  | "always" `elem` cls = (Just ClickAlways, st)
  | Just rawVal <- lookup "click" kvs =
      let trimmed = T.strip rawVal
       in if trimmed == "+0"
            then
              let c = max 1 st.nextClick
               in ( Just (ClickFrom c)
                  , st{nextClick = c, maxClick = max st.maxClick c}
                  )
            else case T.stripPrefix "+" trimmed >>= readMaybe . T.unpack of
              Just delta ->
                let c = max 0 (st.nextClick + delta)
                 in ( Just (if c == 0 then ClickAlways else ClickFrom c)
                    , st{nextClick = c, maxClick = max st.maxClick c}
                    )
              Nothing ->
                case parseClickSpec trimmed of
                  Right spec ->
                    let mx = clickMaxStep spec
                        nextC = case spec of
                          ClickAlways -> st.nextClick
                          ClickFrom n -> n
                          ClickRange lo _ -> lo
                     in ( Just spec
                        , st{nextClick = nextC, maxClick = max st.maxClick mx}
                        )
                  Left err ->
                    ( Nothing
                    , addDiag
                        (CompileDiagnostic DiagError (Just slideIdx) err)
                        st
                    )
  | "click" `elem` cls =
      let c = st.nextClick + 1
       in (Just (ClickFrom c), st{nextClick = c, maxClick = max st.maxClick c})
  | otherwise = (Nothing, st)

bumpFromClassAt :: Maybe Text -> LowerState -> LowerState
bumpFromClassAt Nothing st = st
bumpFromClassAt (Just spec) st =
  let nums = mapMaybe (readMaybe . T.unpack) (T.split (not . isDigit) spec)
      mx = foldl' max st.maxClick nums
   in st{maxClick = mx}

findAnimClass :: [Text] -> Maybe BuildAnim
findAnimClass [] = Nothing
findAnimClass (c : cs) =
  case parseBuildAnim c of
    AnimCustom _ -> findAnimClass cs
    known -> Just known

lowerCodeBlock :: Int -> LowerState -> Attr -> Text -> (Block, LowerState)
lowerCodeBlock slideIdx st attr@(ident, cls, kvs) code =
  let (baseAttr, st1) = lowerAttrs slideIdx st attr
      mHl = lookup "hl" kvs
      st2 = case mHl of
        Just hlSpec ->
          let steps = length (T.splitOn "|" hlSpec)
           in if steps > 1
                then
                  let endC = st1.nextClick + (steps - 1)
                   in st1{nextClick = endC, maxClick = max st1.maxClick endC}
                else st1
        Nothing -> st1
      lang = case filter (`notElem` ["numberLines", "sn-click", "sn-move"]) cls of
        (l : _) -> Just l
        [] -> Nothing
      mSyntax = lang >>= flip Sky.lookupSyntax Sky.defaultSyntaxMap
      highlightedHtml = case mSyntax of
        Just syn ->
          case Sky.tokenize
            (Sky.TokenizerConfig Sky.defaultSyntaxMap False)
            syn
            code of
            Right tokLines ->
              TL.toStrict
                $ BlazeText.renderHtml
                $ Sky.formatHtmlBlock
                  Sky.defaultFormatOpts
                    { Sky.numberLines = "numberLines" `elem` cls
                    }
                  tokLines
            Left _ -> fallbackPre code
        Nothing -> fallbackPre code
      (_, finalCls, finalKvs) = baseAttr
      extraHl = maybe [] (\h -> [("data-hl", h)]) mHl
      wrapperAttr =
        ( ident
        , "sn-code-block" : finalCls
        , filter (\(k, _) -> k /= "hl") finalKvs <> extraHl
        )
      wrapped =
        "<div"
          <> renderHtmlAttrs wrapperAttr
          <> ">"
          <> highlightedHtml
          <> "</div>"
   in (RawBlock (Format "html") wrapped, st2)
  where
    fallbackPre txt =
      "<pre class=\"sourceCode\"><code>"
        <> escapeHtmlText txt
        <> "</code></pre>"

extractFirstHeading :: [Block] -> Maybe Text
extractFirstHeading = go
  where
    go [] = Nothing
    go (Header lvl _ inlines : rest)
      | lvl >= 1 && lvl <= 6 =
          let t = T.strip (plainInlines inlines)
           in if T.null t then go rest else Just t
    go (Div (_, cls, _) inner : rest)
      | "notes" `elem` cls || "fragment" `elem` cls = go rest
      | otherwise = go inner `orElse` go rest
    go (_ : rest) = go rest

plainInlines :: [Inline] -> Text
plainInlines = T.concat . map go
  where
    go = \case
      Str t -> t
      Space -> " "
      SoftBreak -> " "
      LineBreak -> " "
      Emph xs -> plainInlines xs
      Underline xs -> plainInlines xs
      Strong xs -> plainInlines xs
      Strikeout xs -> plainInlines xs
      Superscript xs -> plainInlines xs
      Subscript xs -> plainInlines xs
      SmallCaps xs -> plainInlines xs
      Quoted _ xs -> plainInlines xs
      Code _ t -> t
      Span _ xs -> plainInlines xs
      Math _ t -> T.strip (T.replace "\\times" "×" t)
      Link _ xs _ -> plainInlines xs
      _ -> ""

extractHtmlComment :: Text -> Maybe Text
extractHtmlComment raw = do
  let s = T.strip raw
  afterOpen <- T.stripPrefix "<!--" s
  inside <- T.stripSuffix "-->" afterOpen
  pure (T.strip inside)

extractStyleTag :: Text -> Maybe Text
extractStyleTag raw = do
  let s = T.strip raw
  afterOpen <- T.stripPrefix "<style>" s
  inside <- T.stripSuffix "</style>" afterOpen
  pure (T.strip inside)

stripOuterSinglePara :: Text -> Text
stripOuterSinglePara raw =
  let s = T.strip raw
   in case T.stripPrefix "<p>" s >>= T.stripSuffix "</p>" of
        Just inner | not ("<p>" `T.isInfixOf` inner) -> inner
        _ -> s

renderHtmlAttrs :: Attr -> Text
renderHtmlAttrs (ident, cls, kvs) =
  let idPart =
        if T.null ident then [] else ["id=\"" <> escapeHtmlAttr ident <> "\""]
      clsPart =
        if null cls
          then []
          else ["class=\"" <> escapeHtmlAttr (T.unwords cls) <> "\""]
      kvParts = [k <> "=\"" <> escapeHtmlAttr v <> "\"" | (k, v) <- kvs]
      allParts = idPart <> clsPart <> kvParts
   in if null allParts then "" else " " <> T.unwords allParts

escapeHtmlText :: Text -> Text
escapeHtmlText =
  T.replace "&" "&amp;"
    . T.replace "<" "&lt;"
    . T.replace ">" "&gt;"

escapeHtmlAttr :: Text -> Text
escapeHtmlAttr =
  T.replace "\"" "&quot;" . escapeHtmlText

parseColumnRatio :: Text -> Text
parseColumnRatio raw =
  let parts = map T.strip (T.splitOn ":" raw)
      toFr p =
        case readMaybe (T.unpack p) :: Maybe Double of
          Just _ -> p <> "fr"
          Nothing -> p
   in T.unwords (map toFr parts)

normalizeCssLength :: Text -> Text
normalizeCssLength raw =
  let s = T.strip raw
   in case readMaybe (T.unpack s) :: Maybe Double of
        Just _ -> s <> "px"
        Nothing -> s

normalizeCssAngle :: Text -> Text
normalizeCssAngle raw =
  let s = T.strip raw
   in case readMaybe (T.unpack s) :: Maybe Double of
        Just _ -> s <> "deg"
        Nothing -> s

pinAnchorTranslate :: Text -> Maybe Text
pinAnchorTranslate raw = case T.toLower (T.strip raw) of
  "tl" -> Nothing
  "top-left" -> Nothing
  "nw" -> Nothing
  "tc" -> Just "translate:-50% 0"
  "top-center" -> Just "translate:-50% 0"
  "n" -> Just "translate:-50% 0"
  "tr" -> Just "translate:-100% 0"
  "top-right" -> Just "translate:-100% 0"
  "ne" -> Just "translate:-100% 0"
  "cl" -> Just "translate:0 -50%"
  "center-left" -> Just "translate:0 -50%"
  "w" -> Just "translate:0 -50%"
  "center" -> Just "translate:-50% -50%"
  "c" -> Just "translate:-50% -50%"
  "cr" -> Just "translate:-100% -50%"
  "center-right" -> Just "translate:-100% -50%"
  "e" -> Just "translate:-100% -50%"
  "bl" -> Just "translate:0 -100%"
  "bottom-left" -> Just "translate:0 -100%"
  "sw" -> Just "translate:0 -100%"
  "bc" -> Just "translate:-50% -100%"
  "bottom-center" -> Just "translate:-50% -100%"
  "s" -> Just "translate:-50% -100%"
  "br" -> Just "translate:-100% -100%"
  "bottom-right" -> Just "translate:-100% -100%"
  "se" -> Just "translate:-100% -100%"
  _ -> Nothing

appendInlineStyle :: [Text] -> [(Text, Text)] -> [(Text, Text)]
appendInlineStyle [] kvs = kvs
appendInlineStyle parts kvs =
  let added = T.intercalate ";" parts
   in case lookup "style" kvs of
        Nothing -> kvs <> [("style", added)]
        Just existing ->
          let merged =
                if T.null (T.strip existing)
                  then added
                  else existing <> ";" <> added
           in map
                (\(k, v) -> if k == "style" then ("style", merged) else (k, v))
                kvs
