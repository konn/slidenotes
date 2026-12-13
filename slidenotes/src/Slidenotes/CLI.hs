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
import Data.Text.IO qualified as TIO
import Options.Applicative
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesFileExist
  )
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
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
import Slidenotes.Core.Types (DeckConfig (..), PresenterConfig (..))
import Slidenotes.Server.App (ServerConfig (..), runSlideServer)
import Slidenotes.Server.PDF
  ( PdfExportOptions (..)
  , defaultPdfExportOptions
  , exportDeckPdf
  )

-- | Top-level CLI subcommands.
data Command
  = CmdBuild !FilePath !FilePath
  | CmdCheck !FilePath
  | CmdInit !InitOptions
  | CmdAddWidgets !FilePath
  | CmdServe !FilePath !FilePath !Text !Int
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
  CmdBuild mdPath outDir -> do
    cr <- buildDeckToDir mdPath outDir
    putStrLn $
      "Built "
        <> show (length cr.manifest.slides)
        <> " slides -> "
        <> (outDir </> "index.html")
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
  CmdServe mdPath outDir bindHost port -> do
    cr <- buildDeckToDir mdPath outDir
    runSlideServer
      ServerConfig
        { distDir = outDir
        , bindHost
        , port
        , annotationsFile = cr.manifest.config.presenter.annotationsFile
        }
  CmdExportPdf mdPath pdfPath withClicks -> do
    let tmpDist = "_build" </> "pdf-dist"
    _ <- buildDeckToDir mdPath tmpDist
    let opts = (defaultPdfExportOptions tmpDist pdfPath){withClicks}
    res <- exportDeckPdf opts
    case res of
      Left err -> do
        hPutStrLn stderr ("PDF export error: " <> T.unpack err)
        exitFailure
      Right out -> putStrLn ("Exported PDF -> " <> out)

buildDeckToDir :: FilePath -> FilePath -> IO CompileResult
buildDeckToDir mdPath outDir = do
  cr <- runCompile mdPath
  createDirectoryIfMissing True outDir
  TIO.writeFile (outDir </> "index.html") cr.html
  bundleDeckAssets (takeDirectory mdPath) cr.manifest.config.theme outDir
  pure cr

-- | Parse command-line arguments and execute the requested command.
runCLI :: IO ()
runCLI = execParser parserInfo >>= executeCommand

bundleDeckAssets :: FilePath -> Text -> FilePath -> IO ()
bundleDeckAssets deckDir themeName outDir = do
  copyFirstExists
    [ "themes" </> "base.css"
    , deckDir </> ".." </> ".." </> "themes" </> "base.css"
    ]
    (outDir </> "base.css")
  let themeFile = T.unpack themeName
      themeCandidates =
        [ deckDir </> themeFile
        , "themes" </> (themeFile <> ".css")
        , deckDir </> ".." </> ".." </> "themes" </> (themeFile <> ".css")
        , "themes" </> "default.css"
        , deckDir </> ".." </> ".." </> "themes" </> "default.css"
        ]
  copyFirstExists themeCandidates (outDir </> "theme.css")
  let customCss = deckDir </> "custom.css"
  hasCustom <- doesFileExist customCss
  when hasCustom $ do
    extra <- TIO.readFile customCss
    hasThemeOut <- doesFileExist (outDir </> "theme.css")
    baseCss <-
      if hasThemeOut
        then TIO.readFile (outDir </> "theme.css")
        else pure ""
    TIO.writeFile (outDir </> "theme.css") (baseCss <> "\n" <> extra)
  let rtOut = outDir </> "runtime"
  createDirectoryIfMissing True rtOut
  copyFirstExists
    [ "assets" </> "runtime" </> "boot.mjs"
    , deckDir </> ".." </> ".." </> "assets" </> "runtime" </> "boot.mjs"
    ]
    (rtOut </> "boot.mjs")
  copyFirstExists
    [ "assets" </> "runtime" </> "dom-bridge.mjs"
    , deckDir </> ".." </> ".." </> "assets" </> "runtime" </> "dom-bridge.mjs"
    ]
    (rtOut </> "dom-bridge.mjs")
  copyFirstExists
    [ deckDir </> "_build" </> "wasm" </> "slidenotes-runtime.wasm"
    , "_build" </> "wasm" </> "slidenotes-runtime.wasm"
    , deckDir </> ".." </> ".." </> "_build" </> "wasm" </> "slidenotes-runtime.wasm"
    ]
    (rtOut </> "slidenotes-runtime.wasm")
  copyFirstExists
    [ deckDir </> "_build" </> "wasm" </> "ghc_wasm_jsffi.js"
    , "_build" </> "wasm" </> "ghc_wasm_jsffi.js"
    , deckDir </> ".." </> ".." </> "_build" </> "wasm" </> "ghc_wasm_jsffi.js"
    ]
    (rtOut </> "ghc_wasm_jsffi.js")

copyFirstExists :: [FilePath] -> FilePath -> IO ()
copyFirstExists [] _ = pure ()
copyFirstExists (src : rest) dst = do
  exists <- doesFileExist src
  if exists
    then copyFile src dst
    else copyFirstExists rest dst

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
