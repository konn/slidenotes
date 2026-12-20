-- | Deck and user Cabal widget library scaffolding (@slidenotes init@ and
-- @slidenotes add-widgets@).
module Slidenotes.CLI.Scaffold
  ( InitOptions (..)
  , scaffoldDeck
  , scaffoldHaskellWidgets
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | Configuration for @slidenotes init@.
data InitOptions = InitOptions
  { targetDir :: !FilePath
  , deckTitle :: !Text
  , withHaskell :: !Bool
  }
  deriving (Show, Eq)

-- | Create a new @slidenotes@ deck directory (Pure Markdown by default, or
-- with a standard Cabal widget library + HLS @hie.yaml@ when @withHaskell = True@).
scaffoldDeck :: InitOptions -> IO [FilePath]
scaffoldDeck opts = do
  createDirectoryIfMissing True opts.targetDir
  let tomlPath = opts.targetDir </> "slidenotes.toml"
      mdPath = opts.targetDir </> "slides.md"
  created1 <- writeIfMissing tomlPath (sampleToml opts.deckTitle)
  created2 <-
    writeIfMissing mdPath (sampleSlides opts.deckTitle opts.withHaskell)
  widgetFiles <-
    if opts.withHaskell
      then scaffoldHaskellWidgets opts.targetDir
      else pure []
  pure (created1 <> created2 <> widgetFiles)

-- | Upgrade an existing deck directory with a standard Cabal widget library
-- (@slidenotes-widgets.cabal@, @cabal.project@, @hie.yaml@, @src/Widgets.hs@)
-- so HLS / IDE tooling works out of the box.
scaffoldHaskellWidgets :: FilePath -> IO [FilePath]
scaffoldHaskellWidgets dir = do
  createDirectoryIfMissing True (dir </> "src")
  createDirectoryIfMissing True (dir </> "app")
  createDirectoryIfMissing True (dir </> ".vscode")
  c1 <- writeIfMissing (dir </> "slidenotes-widgets.cabal") sampleWidgetsCabal
  c2 <- writeIfMissing (dir </> "cabal.project") sampleWidgetsProject
  c3 <- writeIfMissing (dir </> "cabal-wasm.project") sampleWidgetsWasmProject
  c4 <- writeIfMissing (dir </> "hie.yaml") sampleHieYaml
  c5 <- writeIfMissing (dir </> "src" </> "Widgets.hs") sampleWidgetsHs
  c6 <- writeIfMissing (dir </> "app" </> "Main.hs") sampleWidgetsMainHs
  c7 <- writeIfMissing (dir </> ".vscode" </> "tasks.json") sampleVsCodeTasks
  pure (c1 <> c2 <> c3 <> c4 <> c5 <> c6 <> c7)

writeIfMissing :: FilePath -> Text -> IO [FilePath]
writeIfMissing path content = do
  exists <- doesFileExist path
  if exists
    then pure []
    else do
      TIO.writeFile path content
      pure [path]

sampleToml :: Text -> Text
sampleToml title =
  T.unlines
    [ "[deck]"
    , "title = \"" <> T.replace "\"" "\\\"" title <> "\""
    , "theme = \"default\""
    , "aspect_ratio = \"16/9\""
    , "canvas_width = 1024"
    , "transition = \"fade\""
    , ""
    , "[deck.lists]"
    , "incremental = true"
    , "depth = 2"
    , "animation = \"fade\""
    , ""
    , "[markdown]"
    , "extensions = [\"+markdown_in_html_blocks\", \"+markdown_attribute\"]"
    , ""
    , "[code]"
    , "theme = \"pygments\""
    ]

sampleSlides :: Text -> Bool -> Text
sampleSlides title withHs =
  T.unlines $
    [ "---"
    , "layout: cover"
    , "---"
    , ""
    , "# " <> title <> " {#hero move=\"hero\"}"
    , ""
    , "[Built with slidenotes — Pandoc Markdown + Haskell FRP]{.subtitle}"
    , ""
    , "---"
    , "transition: magic-move"
    , "---"
    , ""
    , "# " <> title <> " {#hero move=\"hero\"}"
    , ""
    , "::: {.columns ratio=\"1:1\" gap=32}"
    , "::: {.column}"
    , "- [Always visible context]{.always}"
    , "- Smooth Keynote-style builds []{.pop}"
    , "- TikZ-style anchor connectors from `#id` or `\\mark`"
    , ":::"
    , "::: {.column}"
    ]
      <> ( if withHs
             then
               [ "::: {.widget name=\"PulseCircle\" steps=1}"
               , "::: {.slot name=\"caption\"}"
               , "Custom Dunai `StepCanvas` widget from `src/Widgets.hs`."
               , ":::"
               , ":::"
               ]
             else
               [ "::: {.widget name=\"Box\" color=\"blue\" label=\"Built-in Widget\"}"
               , "Pure Markdown + CSS + built-in widgets require zero Haskell code."
               , ":::"
               ]
         )
      <> [ ":::"
         , ":::"
         , ""
         , "::: notes"
         , "Press `s` for presenter view, `o` for overview, `l` for laser, `p` for pen, `f` for fullscreen."
         , ":::"
         ]
      <> if withHs
        then
          [ ""
          , "<!-- Edit src/Widgets.hs with HLS for custom Dunai FRP widgets. -->"
          ]
        else []

sampleWidgetsCabal :: Text
sampleWidgetsCabal =
  T.unlines
    [ "cabal-version: 3.4"
    , "name: slidenotes-widgets"
    , "version: 0.1.0.0"
    , "build-type: Simple"
    , ""
    , "library"
    , "  hs-source-dirs: src"
    , "  exposed-modules: Widgets"
    , "  default-language: GHC2021"
    , "  default-extensions:"
    , "    DisambiguateRecordFields"
    , "    DuplicateRecordFields"
    , "    LambdaCase"
    , "    NamedFieldPuns"
    , "    NoFieldSelectors"
    , "    OverloadedRecordDot"
    , "    OverloadedStrings"
    , "  ghc-options: -Wall"
    , "  build-depends:"
    , "    base >=4.18 && <5,"
    , "    containers >=0.6 && <0.9,"
    , "    dunai >=0.13 && <0.15,"
    , "    slidenotes-core >=0.1 && <0.2,"
    , "    slidenotes-frp >=0.1 && <0.2,"
    , "    text >=2.0 && <2.2,"
    , ""
    , "executable slidenotes-deck-runtime"
    , "  hs-source-dirs: app"
    , "  main-is: Main.hs"
    , "  default-language: GHC2021"
    , "  if arch(wasm32)"
    , "    ghc-options:"
    , "      -no-hs-main"
    , "      -optl-mexec-model=reactor"
    , "      \"-optl-Wl,--export=hs_start\""
    , "  else"
    , "    ghc-options:"
    , "      -fplugin=GHC.Wasm.FFI.Plugin"
    , "    build-depends:"
    , "      ghc-wasm-compat >=0.1 && <0.2,"
    , "  build-depends:"
    , "    base >=4.18 && <5,"
    , "    slidenotes-runtime >=0.1 && <0.2,"
    , "    slidenotes-widgets,"
    ]

sampleWidgetsProject :: Text
sampleWidgetsProject =
  T.unlines
    [ "packages: ./slidenotes-widgets.cabal"
    , ""
    , "source-repository-package"
    , "  type: git"
    , "  location: https://github.com/konn/ghc-wasm-earthly.git"
    , "  tag: e54c68f204b67507a757bcf7fe163b92bfc39805"
    , "  subdir: ghc-wasm-compat"
    ]

sampleWidgetsWasmProject :: Text
sampleWidgetsWasmProject =
  T.unlines
    [ "with-compiler: wasm32-wasi-ghc-9.12"
    , "with-hc-pkg: wasm32-wasi-ghc-pkg-9.12"
    , ""
    , "packages: ./slidenotes-widgets.cabal"
    , ""
    , "source-repository-package"
    , "  type: git"
    , "  location: https://github.com/konn/ghc-wasm-earthly.git"
    , "  tag: e54c68f204b67507a757bcf7fe163b92bfc39805"
    , "  subdir: ghc-wasm-compat"
    , ""
    , "tests: False"
    , "benchmarks: False"
    , ""
    , "package *"
    , "  documentation: False"
    , "  shared: True"
    ]

sampleVsCodeTasks :: Text
sampleVsCodeTasks =
  T.unlines
    [ "{"
    , "  \"version\": \"2.0.0\","
    , "  \"tasks\": ["
    , "    {"
    , "      \"label\": \"slidenotes: dev (live reload + GHCi Wasm)\","
    , "      \"type\": \"shell\","
    , "      \"command\": \"slidenotes dev slides.md -o _build/dist --port 3030\","
    , "      \"isBackground\": true,"
    , "      \"problemMatcher\": []"
    , "    },"
    , "    {"
    , "      \"label\": \"slidenotes: build-wasm\","
    , "      \"type\": \"shell\","
    , "      \"command\": \"slidenotes build-wasm . -j 4\","
    , "      \"group\": \"build\","
    , "      \"problemMatcher\": []"
    , "    },"
    , "    {"
    , "      \"label\": \"slidenotes: build (HTML + Wasm)\","
    , "      \"type\": \"shell\","
    , "      \"command\": \"slidenotes build slides.md -o dist --with-wasm -j 4\","
    , "      \"group\": { \"kind\": \"build\", \"isDefault\": true },"
    , "      \"problemMatcher\": []"
    , "    }"
    , "  ]"
    , "}"
    ]

sampleHieYaml :: Text
sampleHieYaml =
  T.unlines
    [ "cradle:"
    , "  cabal:"
    , "    - path: \"./src\""
    , "      component: \"lib:slidenotes-widgets\""
    , "    - path: \"./app\""
    , "      component: \"exe:slidenotes-deck-runtime\""
    ]

sampleWidgetsMainHs :: Text
sampleWidgetsMainHs =
  T.unlines
    [ "module Main (main) where"
    , ""
    , "import Slidenotes.Runtime (startSlidenotesWith)"
    , "import Widgets (customWidgets)"
    , ""
    , "-- SAFETY: Exported GHC Wasm reactor entry point called once by boot.mjs."
    , "foreign export javascript \"hs_start\" main :: IO ()"
    , ""
    , "main :: IO ()"
    , "main = startSlidenotesWith customWidgets"
    ]

sampleWidgetsHs :: Text
sampleWidgetsHs =
  T.unlines
    [ "{-# LANGUAGE PatternSynonyms #-}"
    , ""
    , "module Widgets"
    , "  ( customWidgets"
    , "  , pulseCircleWidget"
    , "  )"
    , "where"
    , ""
    , "import Control.Arrow ((&&&), (>>>))"
    , "import Data.Map.Strict qualified as Map"
    , "import Data.MonadicStreamFunction (arr)"
    , "import Data.Text (Text)"
    , "import Slidenotes.Core.Geometry (pattern Point)"
    , "import Slidenotes.FRP"
    , ""
    , "-- | Register custom deck widgets here."
    , "customWidgets :: WidgetRegistry"
    , "customWidgets ="
    , "  Map.union"
    , "    (Map.fromList [(\"PulseCircle\", pulseCircleWidget)])"
    , "    defaultWidgetRegistry"
    , ""
    , "-- | Example Dunai StepCanvas widget: expands smoothly on forward click 1,"
    , "-- and snaps immediately on backward or jump navigation."
    , "pulseCircleWidget :: WidgetProps -> WidgetMSF Text"
    , "pulseCircleWidget _wp ="
    , "  (stepLerp 1 0.5 easeOutBack 24 64 &&& arr id)"
    , "    >>> arr"
    , "      ( \\(radius, frame) ->"
    , "          let cx = frame.width / 2"
    , "              cy = frame.height / 2"
    , "              sc ="
    , "                withFill frame.palette.accent"
    , "                  (withOpacity 0.25 (circle (Point cx cy) radius))"
    , "                  <> withStroke frame.palette.accent"
    , "                    (withStrokeWidth 3 (circle (Point cx cy) radius))"
    , "           in renderSceneSvg frame.width frame.height sc"
    , "      )"
    ]
