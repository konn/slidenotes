-- | Command-line interface for the @slidenotes@ presentation compiler,
-- live/LAN presenter server, and pure-Haskell CDP PDF exporter.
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
import Options.Applicative
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

import Slidenotes.CLI.Dev
  ( DevOptions (..)
  , WasmBuildOptions (..)
  , buildDeckToDir
  , buildDeckWasm
  , runDevServer
  )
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
import Slidenotes.Core.Types (DeckConfig (..), PresenterConfig (..))
import Slidenotes.Server.App (ServerConfig (..), runSlideServer)
import Slidenotes.Server.PDF
  ( PdfExportOptions (..)
  , defaultPdfExportOptions
  , exportDeckPdf
  )

-- | Top-level CLI subcommands.
data Command
  = CmdBuild !FilePath !FilePath !Bool !Int
  | CmdBuildWasm !WasmBuildOptions
  | CmdCheck !FilePath
  | CmdInit !InitOptions
  | CmdAddWidgets !FilePath
  | CmdServe !FilePath !FilePath !Text !Int !Bool !Bool !(Maybe Int)
  | CmdDev !DevOptions
  | CmdExportPdf !FilePath !FilePath !Bool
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
                <*> switch
                  ( long "with-wasm"
                      <> help
                        "Also compile the deck's custom Haskell Wasm runtime before bundling"
                  )
                <*> option
                  auto
                  ( long "jobs"
                      <> short 'j'
                      <> metavar "N"
                      <> value 4
                      <> showDefault
                      <> help "Parallel Cabal jobs when --with-wasm is enabled"
                  )
            )
            (progDesc "Compile a slide deck to prerendered static HTML")
        )
        <> command
          "build-wasm"
          ( info
              ( CmdBuildWasm
                  <$> ( WasmBuildOptions
                          <$> argument
                            str
                            ( metavar "DIR"
                                <> value "."
                                <> showDefault
                                <> help
                                  "Standalone Haskell deck directory (.cabal + cabal-wasm.project)"
                            )
                          <*> option
                            auto
                            ( long "jobs"
                                <> short 'j'
                                <> metavar "N"
                                <> value 4
                                <> showDefault
                                <> help
                                  "Parallel Cabal jobs for Wasm compilation"
                            )
                          <*> switch
                            ( long "fast"
                                <> help
                                  "Fast dev Wasm build (-O0, skip wasm-opt -Oz)"
                            )
                      )
              )
              ( progDesc
                  "Compile a deck's custom Haskell/Dunai Wasm runtime into _build/wasm/"
              )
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
        <> command
          "dev"
          ( info
              ( CmdDev
                  <$> ( DevOptions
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
                                <> help "Directory to build and serve from"
                            )
                          <*> ( T.pack
                                  <$> strOption
                                    ( long "bind"
                                        <> metavar "HOST"
                                        <> value "127.0.0.1"
                                        <> showDefault
                                        <> help "Bind host for dev server"
                                    )
                              )
                          <*> option
                            auto
                            ( long "port"
                                <> short 'p'
                                <> metavar "PORT"
                                <> value 3030
                                <> showDefault
                                <> help "HTTP/WebSocket port"
                            )
                          <*> flag
                            True
                            False
                            ( long "no-ghci"
                                <> help
                                  "Disable GHCi browser mode (GHCI_BROWSER=1) and use fast -O0 Wasm rebuilds instead"
                            )
                          <*> optional
                            ( option
                                auto
                                ( long "ghci-port"
                                    <> metavar "PORT"
                                    <> help
                                      "Port for GHCi Wasm dyld.mjs browser server (default: PORT + 1)"
                                )
                            )
                      )
              )
              ( progDesc
                  "Live development mode with file watching, instant CSS/HTML HMR, and default GHCi Wasm widget hot-reload"
              )
          )
        <> command
          "serve"
          ( info
              ( CmdServe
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
                        <> help "Directory to build and serve from"
                    )
                  <*> ( T.pack
                          <$> strOption
                            ( long "bind"
                                <> metavar "HOST"
                                <> value "0.0.0.0"
                                <> showDefault
                                <> help
                                  "Bind host for LAN presenter/remote access"
                            )
                      )
                  <*> option
                    auto
                    ( long "port"
                        <> short 'p'
                        <> metavar "PORT"
                        <> value 3030
                        <> showDefault
                        <> help "HTTP/WebSocket port"
                    )
                  <*> switch
                    ( long "watch"
                        <> short 'w'
                        <> help
                          "Watch deck files and live-reload changes in the browser"
                    )
                  <*> flag
                    True
                    False
                    ( long "no-ghci"
                        <> help
                          "With --watch: disable GHCi browser mode and use fast -O0 Wasm rebuilds"
                    )
                  <*> optional
                    ( option
                        auto
                        ( long "ghci-port"
                            <> metavar "PORT"
                            <> help
                              "With --watch: port for GHCi Wasm dyld.mjs server (default: PORT + 1)"
                        )
                    )
              )
              ( progDesc
                  "Build and serve a deck with LAN Presenter View & WebSocket sync"
              )
          )
        <> command
          "export-pdf"
          ( info
              ( CmdExportPdf
                  <$> argument
                    str
                    ( metavar "SLIDES.md"
                        <> help "Input Pandoc Markdown slide deck"
                    )
                  <*> strOption
                    ( long "output"
                        <> short 'o'
                        <> metavar "FILE.pdf"
                        <> value "slides.pdf"
                        <> showDefault
                        <> help "Output PDF path"
                    )
                  <*> switch
                    ( long "with-clicks"
                        <> help
                          "Export every incremental click step as a separate PDF page"
                    )
              )
              ( progDesc
                  "Export a deck to vector PDF via headless Chrome/Chromium CDP"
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
  CmdBuild mdPath outDir withWasm jobs -> do
    when withWasm $ do
      res <-
        buildDeckWasm
          WasmBuildOptions
            { deckDir = takeDirectory mdPath
            , jobs
            , fastDev = False
            }
      case res of
        Left err -> do
          hPutStrLn stderr ("Wasm build error:\n" <> T.unpack err)
          exitFailure
        Right outWasm ->
          putStrLn ("Built custom Wasm runtime -> " <> outWasm)
    cr <- buildDeckToDir formatDiagnostic mdPath outDir
    putStrLn $
      "Built "
        <> show (length cr.manifest.slides)
        <> " slides -> "
        <> (outDir </> "index.html")
  CmdBuildWasm opts -> do
    res <- buildDeckWasm opts
    case res of
      Left err -> do
        hPutStrLn stderr ("Wasm build error:\n" <> T.unpack err)
        exitFailure
      Right outWasm ->
        putStrLn ("Built custom Wasm runtime -> " <> outWasm)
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
  CmdDev opts ->
    runDevServer formatDiagnostic opts
  CmdServe mdPath outDir bindHost port watchMode useGhci ghciPort ->
    if watchMode
      then
        runDevServer
          formatDiagnostic
          DevOptions
            { mdPath
            , outDir
            , bindHost
            , port
            , useGhci
            , ghciPort
            }
      else do
        cr <- buildDeckToDir formatDiagnostic mdPath outDir
        runSlideServer
          ServerConfig
            { distDir = outDir
            , bindHost
            , port
            , annotationsFile = cr.manifest.config.presenter.annotationsFile
            , devGhciUrl = Nothing
            }
  CmdExportPdf mdPath pdfPath withClicks -> do
    let tmpDist = "_build" </> "pdf-dist"
    _ <- buildDeckToDir formatDiagnostic mdPath tmpDist
    let opts = (defaultPdfExportOptions tmpDist pdfPath){withClicks}
    res <- exportDeckPdf opts
    case res of
      Left err -> do
        hPutStrLn stderr ("PDF export error: " <> T.unpack err)
        exitFailure
      Right out -> putStrLn ("Exported PDF -> " <> out)

-- | Parse command-line arguments and execute the requested command.
runCLI :: IO ()
runCLI = execParser parserInfo >>= executeCommand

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
