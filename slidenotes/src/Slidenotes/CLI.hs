-- | Command-line interface for the @slidenotes@ presentation compiler.
module Slidenotes.CLI
  ( Command (..)
  , commandParser
  , parserInfo
  , formatDiagnostic
  , executeCommand
  , runCLI
  )
where

import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesFileExist
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import Slidenotes.CLI.Scaffold
  ( InitOptions (..)
  , scaffoldDeck
  , scaffoldHaskellWidgets
  )
import Slidenotes.Compiler
  ( CompileDiagnostic (..)
  , CompileResult (..)
  , DiagSeverity (..)
  , compileDeckFile
  )
import Slidenotes.Core.Manifest (DeckManifest (..))
import Slidenotes.Core.Types (DeckConfig (..))

-- | Top-level CLI subcommands.
data Command
  = CmdBuild !FilePath !FilePath
  | CmdCheck !FilePath
  | CmdInit !InitOptions
  | CmdAddWidgets !FilePath
  deriving (Show, Eq)

-- | Parser for @slidenotes@ subcommands.
commandParser :: Parser Command
commandParser =
  subparser
    ( command
        "build"
        ( info
            ( CmdBuild
                <$> argument
                  str
                  ( metavar "SLIDES.md"
                      <> help "Input Pandoc Markdown slide deck"
                  )
                <*> strOption
                  ( long "out-dir"
                      <> short 'o'
                      <> metavar "DIR"
                      <> value "dist"
                      <> showDefault
                      <> help "Output directory for prerendered static HTML"
                  )
            )
            (progDesc "Compile a slide deck to prerendered static HTML")
        )
        <> command
          "check"
          ( info
              ( CmdCheck
                  <$> argument
                    str
                    ( metavar "SLIDES.md"
                        <> help "Input Pandoc Markdown slide deck"
                    )
              )
              ( progDesc
                  "Validate a slide deck and report diagnostics without writing output"
              )
          )
        <> command
          "init"
          ( info
              ( CmdInit
                  <$> ( InitOptions
                          <$> argument
                            str
                            ( metavar "DIR"
                                <> value "."
                                <> showDefault
                                <> help
                                  "Target directory for the new slide deck"
                            )
                          <*> ( T.pack
                                  <$> strOption
                                    ( long "title"
                                        <> metavar "TITLE"
                                        <> value "My Presentation"
                                        <> showDefault
                                        <> help "Initial deck title"
                                    )
                              )
                          <*> switch
                            ( long "with-haskell"
                                <> help
                                  "Also scaffold a Cabal widget library with HLS hie.yaml"
                            )
                      )
              )
              ( progDesc
                  "Initialize a new slidenotes deck (Pure Markdown or +Haskell widgets)"
              )
          )
        <> command
          "add-widgets"
          ( info
              ( CmdAddWidgets
                  <$> argument
                    str
                    ( metavar "DIR"
                        <> value "."
                        <> showDefault
                        <> help
                          "Existing deck directory to add a Cabal widget library to"
                    )
              )
              ( progDesc
                  "Add a standard Cabal widget library (slidenotes-widgets) to a deck"
              )
          )
    )

-- | Full 'Options.Applicative.ParserInfo' with help text.
parserInfo :: ParserInfo Command
parserInfo =
  info
    (commandParser <**> helper)
    ( fullDesc
        <> progDesc
          "slidenotes — Pandoc Markdown + Haskell FRP presentation compiler"
    )

-- | Format a 'Slidenotes.Compiler.CompileDiagnostic' for terminal output.
formatDiagnostic :: CompileDiagnostic -> Text
formatDiagnostic d =
  let sev = case d.severity of
        DiagWarning -> "WARN"
        DiagError -> "ERROR"
      loc = maybe "" (\n -> " (slide " <> T.pack (show (n + 1)) <> ")") d.slide
   in "[" <> sev <> "]" <> loc <> " " <> d.message

-- | Execute a parsed 'Command'.
executeCommand :: Command -> IO ()
executeCommand = \case
  CmdBuild mdPath outDir -> do
    cr <- runCompile mdPath
    createDirectoryIfMissing True outDir
    let outFile = outDir </> "index.html"
    TIO.writeFile outFile cr.html
    bundleDeckAssets cr.manifest.config.theme outDir
    putStrLn $
      "Built "
        <> show (length cr.manifest.slides)
        <> " slides -> "
        <> outFile
  CmdCheck mdPath -> do
    cr <- runCompile mdPath
    putStrLn $
      "OK: "
        <> show (length cr.manifest.slides)
        <> " slides, "
        <> show (length cr.diagnostics)
        <> " diagnostics."
  CmdInit opts -> do
    created <- scaffoldDeck opts
    putStrLn
      ( "Initialized deck in "
          <> opts.targetDir
          <> " ("
          <> show (length created)
          <> " files created)"
      )
  CmdAddWidgets dir -> do
    created <- scaffoldHaskellWidgets dir
    putStrLn
      ( "Added Cabal widget library in "
          <> dir
          <> " ("
          <> show (length created)
          <> " files created)"
      )

-- | Parse command-line arguments and execute the requested command.
runCLI :: IO ()
runCLI = execParser parserInfo >>= executeCommand

bundleDeckAssets :: Text -> FilePath -> IO ()
bundleDeckAssets themeName outDir = do
  copyIfExists ("themes" </> "base.css") (outDir </> "base.css")
  let chosenTheme = "themes" </> (T.unpack themeName <> ".css")
  hasChosen <- doesFileExist chosenTheme
  if hasChosen
    then copyFile chosenTheme (outDir </> "theme.css")
    else copyIfExists ("themes" </> "default.css") (outDir </> "theme.css")
  let rtOut = outDir </> "runtime"
  createDirectoryIfMissing True rtOut
  copyIfExists ("assets" </> "runtime" </> "boot.mjs") (rtOut </> "boot.mjs")
  copyIfExists
    ("assets" </> "runtime" </> "dom-bridge.mjs")
    (rtOut </> "dom-bridge.mjs")
  copyIfExists
    ("_build" </> "wasm" </> "slidenotes-runtime.wasm")
    (rtOut </> "slidenotes-runtime.wasm")
  copyIfExists
    ("_build" </> "wasm" </> "ghc_wasm_jsffi.js")
    (rtOut </> "ghc_wasm_jsffi.js")

copyIfExists :: FilePath -> FilePath -> IO ()
copyIfExists src dst = do
  exists <- doesFileExist src
  when exists (copyFile src dst)

runCompile :: FilePath -> IO CompileResult
runCompile mdPath = do
  res <- compileDeckFile mdPath []
  case res of
    Left err -> do
      hPutStrLn stderr ("Compile error: " <> T.unpack err)
      exitFailure
    Right cr -> do
      mapM_ (hPutStrLn stderr . T.unpack . formatDiagnostic) cr.diagnostics
      if any (\d -> d.severity == DiagError) cr.diagnostics
        then exitFailure
        else pure cr
