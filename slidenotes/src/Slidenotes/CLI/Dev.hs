-- | Live development server orchestrator for @slidenotes dev@ and
-- @slidenotes serve --watch@: combines recursive deck file watching, instant
-- CSS\/HTML HMR, non-destructive browser error overlays, default
-- @GHCI_BROWSER=1@ live Haskell widget hot-swapping, and @--no-ghci@ fast
-- @-O0@ static Wasm dev rebuilds.
module Slidenotes.CLI.Dev
  ( DevOptions (..)
  , WasmBuildOptions (..)
  , buildDeckToDir
  , buildDeckWasm
  , tryBuildDeckToDir
  , bundleDeckAssets
  , bundleCssAssets
  , runDevServer
  )
where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (SomeException, catch, finally)
import Control.Monad (foldM, when)
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.IORef
  ( IORef
  , atomicModifyIORef'
  , newIORef
  , readIORef
  , writeIORef
  )
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getHomeDirectory
  , listDirectory
  , makeAbsolute
  )
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , proc
  , readCreateProcessWithExitCode
  )

import Slidenotes.Compiler
  ( CompileDiagnostic (..)
  , CompileResult (..)
  , DiagSeverity (..)
  , compileDeckFile
  )
import Slidenotes.Core.Manifest (DeckManifest (..))
import Slidenotes.Core.Types (DeckConfig (..), PresenterConfig (..))
import Slidenotes.Server.App
  ( ServerConfig (..)
  , notifyDeckReload
  , notifyDevClearError
  , notifyDevError
  , notifyHotCss
  , notifyHotDeck
  , runSlideServerWithHub
  )
import Slidenotes.Server.Ghci
  ( GhciCallbacks (..)
  , GhciConfig (..)
  , GhciSession
  , HaskellDeckProject (..)
  , claimGhciMainUrl
  , detectHaskellDeckProject
  , reloadGhciSession
  , restartGhciSession
  , startGhciSession
  , stopGhciSession
  )
import Slidenotes.Server.Hub (SyncHub, newSyncHub)
import Slidenotes.Server.Watcher
  ( WatchChange (..)
  , classifyFileName
  , watchDirectories
  )

-- | Configuration for @slidenotes dev@ / @slidenotes serve --watch@.
data DevOptions = DevOptions
  { mdPath :: !FilePath
  , outDir :: !FilePath
  , bindHost :: !Text
  , port :: !Int
  , useGhci :: !Bool
  , ghciPort :: !(Maybe Int)
  }
  deriving (Show, Eq)

-- | Compile a deck to @outDir@, exiting with failure on errors (used by
-- @slidenotes build@, @slidenotes serve@, and @slidenotes export-pdf@).
buildDeckToDir
  :: (CompileDiagnostic -> Text)
  -> FilePath
  -> FilePath
  -> IO CompileResult
buildDeckToDir fmtDiag mdPath outDir = do
  res <- tryBuildDeckToDir fmtDiag mdPath outDir
  case res of
    Left err -> do
      hPutStrLn stderr ("Compile error: " <> T.unpack err)
      exitFailure
    Right cr -> pure cr

-- | Compile a deck to @outDir@ without terminating the process on compile
-- errors (used by @slidenotes dev@ so errors surface in the browser overlay).
tryBuildDeckToDir
  :: (CompileDiagnostic -> Text)
  -> FilePath
  -> FilePath
  -> IO (Either Text CompileResult)
tryBuildDeckToDir fmtDiag mdPath outDir = do
  res <- compileDeckFile mdPath []
  case res of
    Left err -> pure (Left err)
    Right cr -> do
      let diagLines = map fmtDiag cr.diagnostics
      mapM_ (hPutStrLn stderr . T.unpack) diagLines
      if any (\d -> d.severity == DiagError) cr.diagnostics
        then pure (Left (T.unlines diagLines))
        else do
          createDirectoryIfMissing True outDir
          bundleDeckAssets
            (takeDirectory mdPath)
            cr.manifest.config.theme
            outDir
          rtHash <-
            hashFilesHex
              [ outDir </> "runtime" </> "slidenotes-runtime.wasm"
              , outDir </> "runtime" </> "ghc_wasm_jsffi.js"
              , outDir </> "runtime" </> "dom-bridge.mjs"
              , outDir </> "runtime" </> "boot.mjs"
              ]
          cssHash <-
            hashFilesHex
              [ outDir </> "base.css"
              , outDir </> "theme.css"
              ]
          let stampedHtml = stampAssetHashes rtHash cssHash cr.html
          TIO.writeFile (outDir </> "index.html") stampedHtml
          pure (Right cr{html = stampedHtml})

-- | Copy base + theme + custom CSS into @outDir@ (fast path for CSS-only HMR).
bundleCssAssets :: FilePath -> Text -> FilePath -> IO ()
bundleCssAssets deckDir themeName outDir = do
  createDirectoryIfMissing True outDir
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

-- | Bundle CSS and Wasm runtime assets alongside the compiled @index.html@.
bundleDeckAssets :: FilePath -> Text -> FilePath -> IO ()
bundleDeckAssets deckDir themeName outDir = do
  bundleCssAssets deckDir themeName outDir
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
  mapM_
    ( \sub -> do
        let srcDir = deckDir </> sub
        ex <- doesDirectoryExist srcDir
        when ex (copyDirectoryRecursive srcDir (outDir </> sub))
    )
    ["assets", "images", "public"]

-- | Run the live development server with real-time file watching, instant
-- CSS\/HTML HMR, error overlays, and GHCi Wasm (default) or fast @-O0@ Wasm
-- hot-reloading for Haskell widget decks.
runDevServer :: (CompileDiagnostic -> Text) -> DevOptions -> IO ()
runDevServer fmtDiag opts = do
  let deckDir = takeDirectory opts.mdPath
  initialRes <- tryBuildDeckToDir fmtDiag opts.mdPath opts.outDir
  let (initialTheme, initialAnn, initialErr) = case initialRes of
        Right cr ->
          ( cr.manifest.config.theme
          , cr.manifest.config.presenter.annotationsFile
          , Nothing
          )
        Left err -> ("default", Nothing, Just err)
  themeRef <- newIORef initialTheme
  revRef <- newIORef (1 :: Int)
  hub <- newSyncHub initialAnn
  case initialErr of
    Just err -> do
      hPutStrLn stderr ("[dev] Initial compile error:\n" <> T.unpack err)
      notifyDevError hub err
    Nothing ->
      putStrLn
        ( "[dev] Initial build ready -> "
            <> (opts.outDir </> "index.html")
        )

  mProject <- detectHaskellDeckProject deckDir
  mGhciSession <-
    case (mProject, opts.useGhci) of
      (Just proj, True) -> do
        let gPort = fromMaybe (opts.port + 1) opts.ghciPort
            gHost =
              if opts.bindHost == "0.0.0.0"
                then "127.0.0.1"
                else opts.bindHost
            cbs =
              GhciCallbacks
                { onStatus = putStrLn . T.unpack
                , onReloadOk = notifyDevClearError hub
                , onReloadError = \err -> do
                    hPutStrLn stderr ("[ghci] Error:\n" <> T.unpack err)
                    notifyDevError hub err
                , onRestarted = do
                    rev <- nextRev revRef
                    notifyDeckReload hub rev
                }
        sess <-
          startGhciSession
            GhciConfig
              { project = proj
              , ghciHost = gHost
              , ghciPort = gPort
              , assetsDir = opts.outDir
              , callbacks = cbs
              }
        pure (Just sess)
      (Just proj, False) -> do
        putStrLn
          ( "[dev] Haskell deck detected ("
              <> proj.cabalFile
              <> "); --no-ghci enabled -> using fast -O0 Wasm dev rebuilds."
          )
        pure Nothing
      (Nothing, _) -> do
        putStrLn "[dev] Pure Markdown deck -> instant CSS/HTML HMR enabled."
        pure Nothing

  watchRoots <- collectWatchRoots deckDir
  putStrLn ("[dev] Watching: " <> unwords watchRoots)
  watcherTid <-
    forkIO $
      watchDirectories
        watchRoots
        [opts.outDir]
        200
        ( handleWatchEvent
            fmtDiag
            opts
            deckDir
            themeRef
            revRef
            hub
            mProject
            mGhciSession
        )

  let srvCfg =
        ServerConfig
          { distDir = opts.outDir
          , bindHost = opts.bindHost
          , port = opts.port
          , annotationsFile = initialAnn
          , devGhciUrl = fmap claimGhciMainUrl mGhciSession
          }
  runSlideServerWithHub srvCfg hub
    `finally` do
      killThread watcherTid
      maybe (pure ()) stopGhciSession mGhciSession

handleWatchEvent
  :: (CompileDiagnostic -> Text)
  -> DevOptions
  -> FilePath
  -> IORef Text
  -> IORef Int
  -> SyncHub
  -> Maybe HaskellDeckProject
  -> Maybe GhciSession
  -> [FilePath]
  -> IO ()
handleWatchEvent
  fmtDiag
  opts
  deckDir
  themeRef
  revRef
  hub
  mProject
  mGhci
  changed = do
    let kind = foldMap classifyFileName changed
    case kind of
      ChangeNone -> pure ()
      ChangeCssOnly -> do
        putStrLn
          ( "[dev] CSS changed ("
              <> show (length changed)
              <> " file(s)) -> hot-reloading CSS"
          )
        themeName <- readIORef themeRef
        bundleCssAssets deckDir themeName opts.outDir
        rev <- nextRev revRef
        notifyHotCss hub rev
      ChangeDeckContent -> do
        putStrLn ("[dev] Deck content changed -> rebuilding HTML...")
        res <- tryBuildDeckToDir fmtDiag opts.mdPath opts.outDir
        case res of
          Left err -> do
            hPutStrLn stderr ("[dev] Compile error:\n" <> T.unpack err)
            notifyDevError hub err
          Right cr -> do
            writeIORef themeRef cr.manifest.config.theme
            rev <- nextRev revRef
            notifyDevClearError hub
            notifyHotDeck hub rev
            putStrLn
              ( "[dev] Hot-reloaded "
                  <> show (length cr.manifest.slides)
                  <> " slides (rev "
                  <> T.unpack rev
                  <> ")"
              )
      ChangeHaskellSource ->
        case (mGhci, mProject) of
          (Just sess, _) -> reloadGhciSession sess
          (Nothing, Just proj) -> do
            putStrLn
              "[dev] Haskell source changed -> running fast -O0 Wasm rebuild..."
            res <- buildFastDevWasm proj opts.outDir
            case res of
              Left err -> do
                hPutStrLn stderr ("[dev] Wasm build error:\n" <> T.unpack err)
                notifyDevError hub err
              Right () -> do
                rev <- nextRev revRef
                notifyDevClearError hub
                notifyDeckReload hub rev
                putStrLn
                  ("[dev] Rebuilt fast dev Wasm (rev " <> T.unpack rev <> ")")
          (Nothing, Nothing) -> pure ()
      ChangeCabalConfig ->
        case (mGhci, mProject) of
          (Just sess, _) -> restartGhciSession sess
          (Nothing, Just proj) -> do
            putStrLn
              "[dev] Cabal config changed -> running fast -O0 Wasm rebuild..."
            res <- buildFastDevWasm proj opts.outDir
            case res of
              Left err -> do
                hPutStrLn stderr ("[dev] Wasm build error:\n" <> T.unpack err)
                notifyDevError hub err
              Right () -> do
                rev <- nextRev revRef
                notifyDevClearError hub
                notifyDeckReload hub rev
          (Nothing, Nothing) -> pure ()

-- | Options for @slidenotes build-wasm@.
data WasmBuildOptions = WasmBuildOptions
  { deckDir :: !FilePath
  , jobs :: !Int
  , fastDev :: !Bool
  }
  deriving (Show, Eq)

-- | Compile a standalone Haskell deck's custom Wasm runtime into
-- @<deckDir>\/_build\/wasm\/{slidenotes-runtime.wasm,ghc_wasm_jsffi.js}@.
buildDeckWasm :: WasmBuildOptions -> IO (Either Text FilePath)
buildDeckWasm opts = do
  mProj <- detectHaskellDeckProject opts.deckDir
  case mProj of
    Nothing ->
      pure
        ( Left
            ( "No standalone Haskell deck project (.cabal + cabal-wasm.project) found in "
                <> T.pack opts.deckDir
            )
        )
    Just proj ->
      buildDeckWasmTo
        proj
        (max 1 opts.jobs)
        opts.fastDev
        (proj.projectDir </> "_build" </> "wasm")

-- | Fast @--no-ghci@ development Wasm build: compiles at @-O0@ and skips
-- @wasm-opt@ to cut incremental rebuild times roughly in half.
buildFastDevWasm :: HaskellDeckProject -> FilePath -> IO (Either Text ())
buildFastDevWasm proj outDir =
  fmap (const ()) <$> buildDeckWasmTo proj 4 True (outDir </> "runtime")

buildDeckWasmTo
  :: HaskellDeckProject -> Int -> Bool -> FilePath -> IO (Either Text FilePath)
buildDeckWasmTo proj jobs fastDev outWasmDir = do
  let buildDir = if fastDev then "dist-wasm-dev" else "dist-wasm"
      exeTarget = "exe:" <> T.unpack proj.executableName
      optFlags = ["-O0" | fastDev]
      cabalArgs =
        [ "--project-file=" <> proj.wasmProjectFile
        , "--builddir=" <> buildDir
        , "build"
        , "-j" <> show jobs
        ]
          <> optFlags
          <> [exeTarget]
  (ec1, out1, err1) <-
    runProc proj.projectDir "cabal" cabalArgs
  case ec1 of
    ExitFailure _ -> pure (Left (T.pack (err1 <> "\n" <> out1)))
    ExitSuccess -> do
      (ec2, out2, err2) <-
        runProc
          proj.projectDir
          "cabal"
          [ "--project-file=" <> proj.wasmProjectFile
          , "--builddir=" <> buildDir
          , "list-bin"
          , "-v0"
          , exeTarget
          ]
      case ec2 of
        ExitFailure _ -> pure (Left (T.pack err2))
        ExitSuccess -> do
          let wasmBin = lastNonEmptyLine out2
          mWasmGhc <-
            resolveTool
              "wasm32-wasi-ghc-9.12"
              ("wasm32-wasi-ghc" </> "bin" </> "wasm32-wasi-ghc-9.12")
          case mWasmGhc of
            Nothing ->
              pure
                ( Left
                    "wasm32-wasi-ghc-9.12 not found on PATH or under ~/.ghc-wasm/wasm32-wasi-ghc/bin"
                )
            Just wasmGhc -> do
              (ec3, libdirOut, err3) <-
                runProc proj.projectDir wasmGhc ["--print-libdir"]
              case ec3 of
                ExitFailure _ -> pure (Left (T.pack err3))
                ExitSuccess -> do
                  mNode <- resolveTool "node" ("nodejs" </> "bin" </> "node")
                  case mNode of
                    Nothing ->
                      pure
                        ( Left
                            "node executable not found on PATH or under ~/.ghc-wasm/nodejs/bin (needed for post-link.mjs)"
                        )
                    Just nodeBin -> do
                      absOutWasmDir <- makeAbsolute outWasmDir
                      let postLink =
                            lastNonEmptyLine libdirOut </> "post-link.mjs"
                          outJs = absOutWasmDir </> "ghc_wasm_jsffi.js"
                          outWasm = absOutWasmDir </> "slidenotes-runtime.wasm"
                      createDirectoryIfMissing True absOutWasmDir
                      (ec4, out4, err4) <-
                        runProc
                          proj.projectDir
                          nodeBin
                          [postLink, "-i", wasmBin, "-o", outJs]
                      case ec4 of
                        ExitFailure _ ->
                          pure (Left (T.pack (err4 <> "\n" <> out4)))
                        ExitSuccess ->
                          if fastDev
                            then do
                              copyFile wasmBin outWasm
                              pure (Right outWasm)
                            else do
                              mWasmOpt <-
                                resolveTool
                                  "wasm-opt"
                                  ("binaryen" </> "bin" </> "wasm-opt")
                              case mWasmOpt of
                                Nothing -> do
                                  copyFile wasmBin outWasm
                                  pure (Right outWasm)
                                Just wasmOpt -> do
                                  (ec5, out5, err5) <-
                                    runProc
                                      proj.projectDir
                                      wasmOpt
                                      [ "-Oz"
                                      , "--enable-bulk-memory"
                                      , "--enable-nontrapping-float-to-int"
                                      , "--enable-sign-ext"
                                      , "--enable-reference-types"
                                      , "--enable-simd"
                                      , wasmBin
                                      , "-o"
                                      , outWasm
                                      ]
                                  case ec5 of
                                    ExitFailure _ ->
                                      pure
                                        (Left (T.pack (err5 <> "\n" <> out5)))
                                    ExitSuccess -> pure (Right outWasm)

resolveTool :: String -> FilePath -> IO (Maybe FilePath)
resolveTool exeName ghcWasmRel = do
  mPath <- findExecutable exeName
  case mPath of
    Just p -> pure (Just p)
    Nothing -> do
      home <- getHomeDirectory `catch` (\(_ :: SomeException) -> pure "")
      let candidate = home </> ".ghc-wasm" </> ghcWasmRel
      ex <- doesFileExist candidate
      pure (if ex then Just candidate else Nothing)

runProc :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runProc dir exe args =
  readCreateProcessWithExitCode ((proc exe args){cwd = Just dir}) ""
    `catch` (\(e :: SomeException) -> pure (ExitFailure 1, "", show e))

lastNonEmptyLine :: String -> String
lastNonEmptyLine raw =
  case reverse (filter (not . null) (map stripCR (lines raw))) of
    (l : _) -> l
    [] -> ""
  where
    stripCR = dropWhileEnd (\c -> c == '\r' || c == ' ' || c == '\t')

collectWatchRoots :: FilePath -> IO [FilePath]
collectWatchRoots deckDir = do
  let extras =
        [ "themes"
        , "assets" </> "runtime"
        ]
  existingExtras <- filterMExists extras
  pure (deckDir : existingExtras)
  where
    filterMExists [] = pure []
    filterMExists (p : ps) = do
      ex <- doesDirectoryExist p
      rest <- filterMExists ps
      pure (if ex then p : rest else rest)

nextRev :: IORef Int -> IO Text
nextRev ref =
  atomicModifyIORef' ref (\n -> (n + 1, T.pack (show n)))

copyFirstExists :: [FilePath] -> FilePath -> IO ()
copyFirstExists [] _ = pure ()
copyFirstExists (src : rest) dst = do
  exists <- doesFileExist src
  if exists
    then copyFile src dst
    else copyFirstExists rest dst

copyDirectoryRecursive :: FilePath -> FilePath -> IO ()
copyDirectoryRecursive srcDir dstDir = do
  createDirectoryIfMissing True dstDir
  entries <- listDirectory srcDir
  mapM_
    ( \name -> do
        let src = srcDir </> name
            dst = dstDir </> name
        isDir <- doesDirectoryExist src
        if isDir
          then copyDirectoryRecursive src dst
          else do
            isFile <- doesFileExist src
            when isFile (copyFile src dst)
    )
    entries

-- | Compute a deterministic 64-bit FNV-1a hex fingerprint across all existing
-- files in the list so static hosts / mobile browsers (e.g. iOS Safari) never
-- serve mismatched @.wasm@ / @ghc_wasm_jsffi.js@ or stale CSS from cache.
hashFilesHex :: [FilePath] -> IO (Maybe Text)
hashFilesHex paths = do
  (foundAny, h) <- foldM stepFile (False, 14695981039346656037 :: Word64) paths
  if foundAny
    then
      let raw = showHex h ""
          padded = replicate (max 0 (16 - length raw)) '0' <> raw
       in pure (Just (T.pack padded))
    else pure Nothing
  where
    fnvPrime :: Word64
    fnvPrime = 1099511628211

    stepFile :: (Bool, Word64) -> FilePath -> IO (Bool, Word64)
    stepFile acc@(_, h0) path = do
      ex <- doesFileExist path
      if not ex
        then pure acc
        else do
          bs <- BS.readFile path
          let h1 = BS.foldl' (\h b -> (h `xor` fromIntegral b) * fnvPrime) h0 bs
              -- Mix file boundary separator to prevent concatenation collisions
              h2 = (h1 `xor` 0xff) * fnvPrime
          pure (True, h2)

-- | Append content-hash query parameters (@?v=...@) to runtime and CSS asset
-- URLs in the compiled @index.html@.
stampAssetHashes :: Maybe Text -> Maybe Text -> Text -> Text
stampAssetHashes mRtHash mCssHash html0 =
  let html1 = case mRtHash of
        Just h ->
          T.replace
            "src=\"runtime/boot.mjs\""
            ("src=\"runtime/boot.mjs?v=" <> h <> "\"")
            html0
        Nothing -> html0
   in case mCssHash of
        Just h ->
          T.replace
            "href=\"theme.css\""
            ("href=\"theme.css?v=" <> h <> "\"")
            ( T.replace
                "href=\"base.css\""
                ("href=\"base.css?v=" <> h <> "\"")
                html1
            )
        Nothing -> html1
