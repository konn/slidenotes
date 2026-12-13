{-# LANGUAGE OverloadedStrings #-}

module Slidenotes.Compiler.Macros
  ( builtinKaTeXMacros
  , parseStyMacros
  , loadMacrosFile
  , loadAllMacros
  )
where

import Data.Char (isAlpha, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Yaml qualified as Yaml
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)

{- | Built-in KaTeX animation and Magic Move helper macros shipped with slidenotes.
User-defined macros in @.sty@ or YAML files can override these if needed.
-}
builtinKaTeXMacros :: Map Text Text
builtinKaTeXMacros =
  Map.fromList
    [ ("\\click", "\\htmlData{click=#1}{\\htmlClass{sn-click}{#2}}")
    , ("\\anim", "\\htmlData{click=#2,anim=#1}{\\htmlClass{sn-click sn-anim-#1}{#3}}")
    , ("\\hl", "\\htmlData{class-at=#1:sn-math-hl}{\\htmlClass{sn-math-hl-target}{#2}}")
    , ("\\move", "\\htmlData{move=#1}{\\htmlClass{sn-move}{#2}}")
    , ("\\mark", "\\htmlData{anchor=#1}{\\htmlClass{sn-anchor}{#2}}")
    ]

{- | Parse TeX macro definitions (@\\newcommand@, @\\renewcommand@,
@\\providecommand@, @\\DeclareMathOperator@) from a @.sty@ file.
-}
parseStyMacros :: Text -> Map Text Text
parseStyMacros = go Map.empty . stripComments
  where
    go !acc txt =
      case T.breakOn "\\" txt of
        (_, rest)
          | T.null rest -> acc
          | Just after <- stripCmd "newcommand" rest -> parseNewCmd acc after
          | Just after <- stripCmd "renewcommand" rest -> parseNewCmd acc after
          | Just after <- stripCmd "providecommand" rest ->
              parseNewCmd acc after
          | Just after <- stripCmd "DeclareMathOperator" rest ->
              parseMathOp acc after
          | otherwise -> go acc (T.drop 1 rest)

    parseNewCmd acc rest0 =
      let rest1 = dropStarAndSpace rest0
       in case readMacroName rest1 of
            Nothing -> go acc rest1
            Just (name, rest2) ->
              let rest3 = skipOptionalBrackets (T.stripStart rest2)
               in case readBraced (T.stripStart rest3) of
                    Nothing -> go acc rest3
                    Just (body, rest4) -> go (Map.insert name body acc) rest4

    parseMathOp acc rest0 =
      let (isStar, rest1) = takeStar rest0
       in case readMacroName (T.stripStart rest1) of
            Nothing -> go acc rest1
            Just (name, rest2) ->
              case readBraced (T.stripStart rest2) of
                Nothing -> go acc rest2
                Just (body, rest3) ->
                  let op =
                        if isStar
                          then "\\operatorname*{" <> body <> "}"
                          else "\\operatorname{" <> body <> "}"
                   in go (Map.insert name op acc) rest3

stripComments :: Text -> Text
stripComments = T.unlines . map stripLine . T.lines
  where
    stripLine = go False
      where
        go _ t | T.null t = ""
        go escaped t =
          case T.uncons t of
            Nothing -> ""
            Just ('\\', rest) -> T.cons '\\' (go (not escaped) rest)
            Just ('%', _) | not escaped -> ""
            Just (c, rest) -> T.cons c (go False rest)

stripCmd :: Text -> Text -> Maybe Text
stripCmd cmd txt = do
  after <- T.stripPrefix ("\\" <> cmd) txt
  case T.uncons after of
    Just (c, _) | isAlpha c -> Nothing
    _ -> Just after

takeStar :: Text -> (Bool, Text)
takeStar txt =
  case T.stripPrefix "*" (T.stripStart txt) of
    Just rest -> (True, rest)
    Nothing -> (False, txt)

dropStarAndSpace :: Text -> Text
dropStarAndSpace = T.stripStart . snd . takeStar

readMacroName :: Text -> Maybe (Text, Text)
readMacroName txt =
  case T.uncons (T.stripStart txt) of
    Just ('{', _) -> do
      (inside, rest) <- readBraced (T.stripStart txt)
      let trimmed = T.strip inside
      if "\\" `T.isPrefixOf` trimmed
        then Just (trimmed, rest)
        else Nothing
    Just ('\\', rest) ->
      let (ident, after) = T.span isAlpha rest
       in if T.null ident
            then case T.uncons rest of
              Just (c, afterSym) -> Just ("\\" <> T.singleton c, afterSym)
              Nothing -> Nothing
            else Just ("\\" <> ident, after)
    _ -> Nothing

skipOptionalBrackets :: Text -> Text
skipOptionalBrackets txt =
  case T.uncons (T.stripStart txt) of
    Just ('[', rest) ->
      case T.breakOn "]" rest of
        (_, after)
          | Just rest' <- T.stripPrefix "]" after -> skipOptionalBrackets rest'
          | otherwise -> txt
    _ -> txt

readBraced :: Text -> Maybe (Text, Text)
readBraced txt =
  case T.uncons txt of
    Just ('{', rest) -> go 1 False [] rest
    _ -> Nothing
  where
    go :: Int -> Bool -> [Char] -> Text -> Maybe (Text, Text)
    go 0 _ acc rest = Just (T.pack (reverse acc), rest)
    go depth escaped acc t =
      case T.uncons t of
        Nothing -> Nothing
        Just ('\\', rest) -> go depth (not escaped) ('\\' : acc) rest
        Just ('{', rest)
          | not escaped -> go (depth + 1) False ('{' : acc) rest
          | otherwise -> go depth False ('{' : acc) rest
        Just ('}', rest)
          | not escaped && depth == 1 -> Just (T.pack (reverse acc), rest)
          | not escaped -> go (depth - 1) False ('}' : acc) rest
          | otherwise -> go depth False ('}' : acc) rest
        Just (c, rest) -> go depth False (c : acc) rest

-- | Load macros from a @.sty@, @.tex@, @.yaml@, or @.yml@ file.
loadMacrosFile :: FilePath -> IO (Either Text (Map Text Text))
loadMacrosFile path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("Macro file not found: " <> T.pack path))
    else case map toLowerAscii (takeExtension path) of
      ".yaml" -> loadYamlMacros path
      ".yml" -> loadYamlMacros path
      _ -> Right . parseStyMacros <$> TIO.readFile path
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

loadYamlMacros :: FilePath -> IO (Either Text (Map Text Text))
loadYamlMacros path = do
  res <- Yaml.decodeFileEither path
  pure $ case res of
    Left err ->
      Left
        ( "Failed to parse YAML macros file "
            <> T.pack path
            <> ": "
            <> T.pack (Yaml.prettyPrintParseException err)
        )
    Right mp -> Right (Map.mapKeys normalizeMacroKey mp)

normalizeMacroKey :: Text -> Text
normalizeMacroKey k =
  let trimmed = T.dropWhile isSpace (T.dropWhileEnd isSpace k)
   in if "\\" `T.isPrefixOf` trimmed then trimmed else "\\" <> trimmed

{- | Load and merge macros in precedence order:
built-in macros < external macro files (in order) < inline config macros.
-}
loadAllMacros :: [FilePath] -> Map Text Text -> IO (Either Text (Map Text Text))
loadAllMacros files inlineMacros = go builtinKaTeXMacros files
  where
    go acc [] = pure (Right (Map.union inlineMacros acc))
    go acc (f : fs) = do
      res <- loadMacrosFile f
      case res of
        Left err -> pure (Left err)
        Right loaded -> go (Map.union loaded acc) fs
