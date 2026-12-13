module Slidenotes.Compiler
  ( CompileOptions (..)
  , defaultCompileOptions
  , CompileResult (..)
  , DiagSeverity (..)
  , CompileDiagnostic (..)
  , SourceDep (..)
  , PandocFilter (..)
  , compileDeckText
  , compileDeckFile
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory, (</>))

import Slidenotes.Compiler.Config (loadDeckConfigFile)
import Slidenotes.Compiler.Html (renderDeckHtml)
import Slidenotes.Compiler.Internal.IR
  ( CompileDiagnostic (..)
  , CompiledDeck (..)
  , DiagSeverity (..)
  , SourceDep (..)
  )
import Slidenotes.Compiler.Pandoc
  ( PandocFilter (..)
  , compileSlidesMarkdown
  )
import Slidenotes.Core.Manifest (DeckManifest)
import Slidenotes.Core.Types (DeckConfig, defaultDeckConfig)

data CompileOptions = CompileOptions
  { baseDir :: !FilePath
  , baseConfig :: !DeckConfig
  , filters :: ![PandocFilter]
  }

defaultCompileOptions :: CompileOptions
defaultCompileOptions =
  CompileOptions
    { baseDir = "."
    , baseConfig = defaultDeckConfig
    , filters = []
    }

data CompileResult = CompileResult
  { html :: !Text
  , manifest :: !DeckManifest
  , diagnostics :: ![CompileDiagnostic]
  , sourceDeps :: ![SourceDep]
  }
  deriving (Show, Eq)

-- | Compile a Markdown deck string into standalone prerendered HTML + manifest.
compileDeckText :: CompileOptions -> Text -> IO (Either Text CompileResult)
compileDeckText opts rawMd = do
  res <- compileSlidesMarkdown opts.baseDir opts.baseConfig opts.filters rawMd
  pure $
    fmap
      ( \deck ->
          CompileResult
            { html = renderDeckHtml deck
            , manifest = deck.manifest
            , diagnostics = deck.diagnostics
            , sourceDeps = deck.sourceDeps
            }
      )
      res

-- | Compile a Markdown deck file, auto-discovering sibling @slidenotes.toml@
-- or @slidenotes.yaml@ configuration if present.
compileDeckFile :: FilePath -> [PandocFilter] -> IO (Either Text CompileResult)
compileDeckFile mdPath filters = do
  exists <- doesFileExist mdPath
  if not exists
    then pure (Left ("Slide deck file not found: " <> T.pack mdPath))
    else do
      let dir = takeDirectory mdPath
      cfgRes <- discoverDeckConfig dir
      case cfgRes of
        Left err -> pure (Left err)
        Right (cfg, cfgDeps) -> do
          rawMd <- TIO.readFile mdPath
          let opts =
                CompileOptions
                  { baseDir = dir
                  , baseConfig = cfg
                  , filters
                  }
          res <- compileDeckText opts rawMd
          pure $
            fmap
              ( \cr ->
                  CompileResult
                    { html = cr.html
                    , manifest = cr.manifest
                    , diagnostics = cr.diagnostics
                    , sourceDeps = SourceDep mdPath : cfgDeps <> cr.sourceDeps
                    }
              )
              res

discoverDeckConfig :: FilePath -> IO (Either Text (DeckConfig, [SourceDep]))
discoverDeckConfig dir = do
  let tomlPath = dir </> "slidenotes.toml"
      yamlPath = dir </> "slidenotes.yaml"
      ymlPath = dir </> "slidenotes.yml"
  hasToml <- doesFileExist tomlPath
  if hasToml
    then fmap (\c -> (c, [SourceDep tomlPath])) <$> loadDeckConfigFile tomlPath
    else do
      hasYaml <- doesFileExist yamlPath
      if hasYaml
        then
          fmap (\c -> (c, [SourceDep yamlPath])) <$> loadDeckConfigFile yamlPath
        else do
          hasYml <- doesFileExist ymlPath
          if hasYml
            then
              fmap (\c -> (c, [SourceDep ymlPath]))
                <$> loadDeckConfigFile ymlPath
            else pure (Right (defaultDeckConfig, []))
