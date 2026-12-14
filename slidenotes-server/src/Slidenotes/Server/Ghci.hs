-- | Live GHC Wasm Browser GHCi (@GHCI_BROWSER=1@) supervisor for
-- @slidenotes dev@. Manages a background @wasm32-wasi-cabal repl@ session,
-- detects module load\/reload success or compiler errors, auto-invokes
-- @Main.main@ (triggering 'Slidenotes.Runtime.hotSwapWidgetRegistry'), and
-- automatically restarts when the browser tab reconnects or @.cabal@ changes.
module Slidenotes.Server.Ghci
  ( HaskellDeckProject (..)
  , GhciCallbacks (..)
  , GhciConfig (..)
  , GhciSession
  , parseCabalComponents
  , parseGhciMainUrl
  , detectHaskellDeckProject
  , ghciPromptSentinel
  , startGhciSession
  , getGhciMainUrl
  , reloadGhciSession
  , restartGhciSession
  , stopGhciSession
  )
where

import Control.Concurrent
  ( MVar
  , forkIO
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , readMVar
  , takeMVar
  , threadDelay
  , tryPutMVar
  , tryTakeMVar
  , withMVar
  )
import Control.Concurrent.STM
  ( TVar
  , atomically
  , newTVarIO
  , readTVarIO
  , writeTVar
  )
import Control.Exception (SomeException, catch)
import Control.Monad (unless, void)
import Data.Char (isSpace)
import Data.IORef
  ( IORef
  , modifyIORef'
  , newIORef
  , readIORef
  , writeIORef
  )
import Data.List (isInfixOf, sort)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesFileExist
  , listDirectory
  )
import System.Environment (getEnvironment)
import System.FilePath (takeExtension, (</>))
import System.IO
  ( BufferMode (..)
  , Handle
  , hClose
  , hFlush
  , hGetLine
  , hPutStrLn
  , hSetBuffering
  , stderr
  )
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (..)
  , createProcess
  , proc
  , terminateProcess
  , waitForProcess
  )

-- | Machine-readable GHCi prompt sentinel used to synchronize @:reload@ and
-- @Main.main@ invocations without depending on user @~/.ghci@ prompts.
ghciPromptSentinel :: Text
ghciPromptSentinel = "__SN_GHCI_READY__"

-- | Detected Cabal + Wasm project metadata for a Haskell-enabled slide deck.
data HaskellDeckProject = HaskellDeckProject
  { projectDir :: !FilePath
  , cabalFile :: !FilePath
  , wasmProjectFile :: !FilePath
  , libraryName :: !(Maybe Text)
  , executableName :: !Text
  , buildDir :: !FilePath
  }
  deriving (Show, Eq)

-- | Lifecycle callbacks invoked by the GHCi supervisor.
data GhciCallbacks = GhciCallbacks
  { onStatus :: !(Text -> IO ())
  , onReloadOk :: !(IO ())
  , onReloadError :: !(Text -> IO ())
  , onRestarted :: !(IO ())
  }

-- | Configuration for starting a @GHCI_BROWSER=1@ live session.
data GhciConfig = GhciConfig
  { project :: !HaskellDeckProject
  , ghciHost :: !Text
  , ghciPort :: !Int
  , assetsDir :: !FilePath
  , callbacks :: !GhciCallbacks
  }

data ActiveProc = ActiveProc
  { procHandle :: !ProcessHandle
  , stdinHandle :: !Handle
  , readySignal :: !(MVar ())
  , logRef :: !(IORef [Text])
  , errRef :: !(IORef [Text])
  }

-- | Running GHC Wasm Browser GHCi supervisor handle.
data GhciSession = GhciSession
  { config :: !GhciConfig
  , activeVar :: !(MVar (Maybe ActiveProc))
  , opLock :: !(MVar ())
  , stoppedVar :: !(TVar Bool)
  , liveUrlVar :: !(TVar (Maybe Text))
  , initScriptPath :: !FilePath
  }

-- | Extract the live @main.js@ URL announced by @dyld.mjs@ (e.g.
-- @Open http:\/\/127.0.0.1:51982\/main.html or import(\"http:\/\/127.0.0.1:51982\/main.js\") to boot ghci@).
parseGhciMainUrl :: Text -> Maybe Text
parseGhciMainUrl line =
  case T.breakOn "import(\"" line of
    (_, rest)
      | T.null rest -> Nothing
      | otherwise ->
          let after = T.drop (T.length "import(\"") rest
              url = T.takeWhile (/= '"') after
           in if "http://" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url
                then Just url
                else Nothing

-- | Read the currently active @dyld.mjs@ @main.js@ URL, if ready.
getGhciMainUrl :: GhciSession -> IO (Maybe Text)
getGhciMainUrl sess = readTVarIO sess.liveUrlVar

-- | Parse @(libraryNameIfPresent, firstExecutableName)@ from a @.cabal@ file.
parseCabalComponents :: Text -> (Maybe Text, Maybe Text)
parseCabalComponents raw =
  let ls = map T.strip (T.lines raw)
      pkgName =
        listToMaybe
          [ T.strip rest
          | l <- ls
          , Just rest <-
              [T.stripPrefix "name:" (T.toLower (T.take 5 l) <> T.drop 5 l)]
          , not (T.null (T.strip rest))
          ]
      hasLib =
        any
          ( \l ->
              let low = T.toLower l
               in low == "library" || "library " `T.isPrefixOf` low
          )
          ls
      firstExe =
        listToMaybe
          [ T.takeWhile (not . isSpace) (T.strip rest)
          | l <- ls
          , Just rest <- [stripPrefixCI "executable " l]
          , not (T.null (T.strip rest))
          ]
   in (if hasLib then pkgName else Nothing, firstExe)
  where
    stripPrefixCI pre txt
      | T.toLower (T.take (T.length pre) txt) == T.toLower pre =
          Just (T.drop (T.length pre) txt)
      | otherwise = Nothing

-- | Inspect @deckDir@ for a standalone Haskell widget project containing a
-- @.cabal@ file and @cabal-wasm.project@.
detectHaskellDeckProject :: FilePath -> IO (Maybe HaskellDeckProject)
detectHaskellDeckProject deckDir = do
  entries <-
    (sort <$> listDirectory deckDir)
      `catch` (\(_ :: SomeException) -> pure [])
  let cabalFiles = filter (\f -> takeExtension f == ".cabal") entries
  case cabalFiles of
    (cf : _) -> do
      let wasmProj = deckDir </> "cabal-wasm.project"
      hasWasmProj <- doesFileExist wasmProj
      if not hasWasmProj
        then pure Nothing
        else do
          content <-
            TIO.readFile (deckDir </> cf)
              `catch` (\(_ :: SomeException) -> pure "")
          case parseCabalComponents content of
            (mLib, Just exeName) ->
              pure
                ( Just
                    HaskellDeckProject
                      { projectDir = deckDir
                      , cabalFile = cf
                      , wasmProjectFile = "cabal-wasm.project"
                      , libraryName = mLib
                      , executableName = exeName
                      , buildDir = "dist-wasm"
                      }
                )
            _ -> pure Nothing
    [] -> pure Nothing

-- | Start a supervised @GHCI_BROWSER=1@ @cabal repl@ session that automatically
-- boots @Main.main@ once the browser connects and auto-restarts if the browser
-- tab disconnects or refreshes.
startGhciSession :: GhciConfig -> IO GhciSession
startGhciSession cfg = do
  absAssets <-
    canonicalizePath cfg.assetsDir
      `catch` (\(_ :: SomeException) -> pure cfg.assetsDir)
  createDirectoryIfMissing True absAssets
  let initScript = absAssets </> ".sn-ghci-init"
  TIO.writeFile
    initScript
    ( ":set prompt \""
        <> ghciPromptSentinel
        <> "\\n\"\n:set prompt-cont \"\"\n"
    )
  activeVar <- newMVar Nothing
  opLock <- newMVar ()
  stoppedVar <- newTVarIO False
  liveUrlVar <- newTVarIO Nothing
  let sess =
        GhciSession
          { config = cfg{assetsDir = absAssets}
          , activeVar
          , opLock
          , stoppedVar
          , liveUrlVar
          , initScriptPath = initScript
          }
  void (forkIO (supervisorLoop sess))
  pure sess

supervisorLoop :: GhciSession -> IO ()
supervisorLoop sess = do
  stopped <- readTVarIO sess.stoppedVar
  unless stopped $ do
    atomically (writeTVar sess.liveUrlVar Nothing)
    mProc <- spawnRepl sess
    case mProc of
      Nothing -> do
        threadDelay 1000000
        supervisorLoop sess
      Just ap -> do
        modifyMVar_ sess.activeVar (\_ -> pure (Just ap))
        -- Wait for child to exit (e.g. browser refresh closed dyld.mjs WS)
        void (waitForProcess ap.procHandle)
        atomically (writeTVar sess.liveUrlVar Nothing)
        modifyMVar_ sess.activeVar $ \case
          Just cur | cur.stdinHandle == ap.stdinHandle -> pure Nothing
          other -> pure other
        stoppedNow <- readTVarIO sess.stoppedVar
        unless stoppedNow $ do
          sess.config.callbacks.onStatus
            "[ghci] Browser disconnected or session ended; restarting GHCi session..."
          threadDelay 300000
          supervisorLoop sess

spawnRepl :: GhciSession -> IO (Maybe ActiveProc)
spawnRepl sess = do
  let cfg = sess.config
      proj = cfg.project
      targets =
        ("exe:" <> T.unpack proj.executableName)
          : maybe [] (\libName -> ["lib:" <> T.unpack libName]) proj.libraryName
      args =
        [ "--project-file=" <> proj.wasmProjectFile
        , "--builddir=" <> proj.buildDir
        , "repl"
        , "--enable-multi-repl"
        , "--repl-options=-ignore-dot-ghci"
        , "--repl-options=-ghci-script=" <> sess.initScriptPath
        ]
          <> targets
  baseEnv <- getEnvironment
  let overrides =
        [ ("GHCI_BROWSER", "1")
        , ("GHCI_BROWSER_HOST", T.unpack cfg.ghciHost)
        , ("GHCI_BROWSER_PORT", show cfg.ghciPort)
        , ("GHCI_BROWSER_ASSETS_DIR", cfg.assetsDir)
        , ("GHCI_BROWSER_REDIRECT_WASI_CONSOLE", "1")
        ]
      overrideKeys = map fst overrides
      childEnv =
        overrides <> filter (\(k, _) -> k `notElem` overrideKeys) baseEnv
      cp =
        (proc "cabal" args)
          { cwd = Just proj.projectDir
          , env = Just childEnv
          , std_in = CreatePipe
          , std_out = CreatePipe
          , std_err = CreatePipe
          }
  cfg.callbacks.onStatus
    ( "[ghci] Starting GHCI_BROWSER=1 on http://"
        <> cfg.ghciHost
        <> ":"
        <> T.pack (show cfg.ghciPort)
        <> " ("
        <> T.intercalate " " (map T.pack targets)
        <> ")"
    )
  res <-
    (Right <$> createProcess cp)
      `catch` (\(e :: SomeException) -> pure (Left (T.pack (show e))))
  case res of
    Left err -> do
      cfg.callbacks.onReloadError ("Failed to start cabal repl: " <> err)
      pure Nothing
    Right (Just hIn, Just hOut, Just hErr, ph) -> do
      hSetBuffering hIn LineBuffering
      hSetBuffering hOut LineBuffering
      hSetBuffering hErr LineBuffering
      readySignal <- newEmptyMVar
      logRef <- newIORef []
      errRef <- newIORef []
      bootedRef <- newIORef False
      let ap =
            ActiveProc
              { procHandle = ph
              , stdinHandle = hIn
              , readySignal
              , logRef
              , errRef
              }
      void $ forkIO (pumpStderr sess hErr errRef)
      void $ forkIO (pumpStdout sess ap hOut bootedRef)
      pure (Just ap)
    Right _ -> pure Nothing

pumpStderr :: GhciSession -> Handle -> IORef [Text] -> IO ()
pumpStderr sess hErr errRef = loop
  where
    loop = do
      eLine <-
        (Right <$> hGetLine hErr)
          `catch` (\(_ :: SomeException) -> pure (Left ()))
      case eLine of
        Left () -> pure ()
        Right line -> do
          let txt = T.pack line
          case parseGhciMainUrl txt of
            Just url -> atomically (writeTVar sess.liveUrlVar (Just url))
            Nothing -> pure ()
          modifyIORef' errRef (txt :)
          hPutStrLn stderr ("[ghci] " <> line)
          loop

pumpStdout :: GhciSession -> ActiveProc -> Handle -> IORef Bool -> IO ()
pumpStdout sess ap hOut bootedRef = loop
  where
    sentinelStr = T.unpack ghciPromptSentinel

    loop = do
      eLine <-
        (Right <$> hGetLine hOut)
          `catch` (\(_ :: SomeException) -> pure (Left ()))
      case eLine of
        Left () -> void (tryPutMVar ap.readySignal ())
        Right line -> do
          if sentinelStr `isInfixOf` line
            then do
              booted <- readIORef bootedRef
              if not booted
                then do
                  writeIORef bootedRef True
                  handleInitialLoad sess ap
                else void (tryPutMVar ap.readySignal ())
              loop
            else do
              let txt = T.pack line
              case parseGhciMainUrl txt of
                Just url -> atomically (writeTVar sess.liveUrlVar (Just url))
                Nothing -> pure ()
              modifyIORef' ap.logRef (txt :)
              putStrLn ("[ghci] " <> line)
              loop

handleInitialLoad :: GhciSession -> ActiveProc -> IO ()
handleInitialLoad sess ap = do
  outLines <- reverse <$> readIORef ap.logRef
  errLines <- reverse <$> readIORef ap.errRef
  writeIORef ap.logRef []
  writeIORef ap.errRef []
  let combined = outLines <> errLines
      failed = any (T.isPrefixOf "Failed,") outLines
  if failed
    then
      sess.config.callbacks.onReloadError
        (T.unlines (filter (not . T.null) combined))
    else do
      sess.config.callbacks.onStatus
        "[ghci] Modules loaded in browser; booting Main.main..."
      sess.config.callbacks.onReloadOk
      sendGhciLine ap "Main.main"

-- | Trigger an in-place @:reload@ + @Main.main@ hot-swap on the active GHCi
-- browser session (called when any @.hs@ file changes).
reloadGhciSession :: GhciSession -> IO ()
reloadGhciSession sess = withMVar sess.opLock $ \_ -> do
  mAp <- readMVar sess.activeVar
  case mAp of
    Nothing ->
      sess.config.callbacks.onStatus
        "[ghci] Waiting for browser GHCi session to connect..."
    Just ap -> do
      -- Drain any stale signal before issuing :reload
      drainMVar ap.readySignal
      writeIORef ap.logRef []
      writeIORef ap.errRef []
      sess.config.callbacks.onStatus "[ghci] Reloading Haskell modules..."
      sendGhciLine ap ":reload"
      -- Wait for :reload completion sentinel
      takeMVar ap.readySignal
      outLines <- reverse <$> readIORef ap.logRef
      errLines <- reverse <$> readIORef ap.errRef
      writeIORef ap.logRef []
      writeIORef ap.errRef []
      let failed =
            any (T.isPrefixOf "Failed,") outLines
              || any ("error:" `T.isInfixOf`) errLines
      if failed
        then do
          let msg = T.unlines (filter (not . T.null) (errLines <> outLines))
          sess.config.callbacks.onReloadError msg
        else do
          sess.config.callbacks.onReloadOk
          sendGhciLine ap "Main.main"
          -- Wait for Main.main hot-swap to finish
          takeMVar ap.readySignal
          sess.config.callbacks.onStatus "[ghci] Hot-swapped widgets live!"

-- | Terminate the current GHCi process (e.g. after @.cabal@ or dependency
-- changes) so the supervisor starts a clean session and notifies browsers.
restartGhciSession :: GhciSession -> IO ()
restartGhciSession sess = withMVar sess.opLock $ \_ -> do
  sess.config.callbacks.onStatus
    "[ghci] Cabal/project config changed; restarting GHCi session..."
  terminateActive sess
  sess.config.callbacks.onRestarted

-- | Permanently stop the GHCi supervisor and terminate any running child.
stopGhciSession :: GhciSession -> IO ()
stopGhciSession sess = do
  atomically (writeTVar sess.stoppedVar True)
  terminateActive sess

terminateActive :: GhciSession -> IO ()
terminateActive sess = do
  mAp <- readMVar sess.activeVar
  case mAp of
    Nothing -> pure ()
    Just ap -> do
      sendGhciLine ap ":quit"
      (hClose ap.stdinHandle) `catch` (\(_ :: SomeException) -> pure ())
      (terminateProcess ap.procHandle)
        `catch` (\(_ :: SomeException) -> pure ())

sendGhciLine :: ActiveProc -> String -> IO ()
sendGhciLine ap line =
  ( do
      hPutStrLn ap.stdinHandle line
      hFlush ap.stdinHandle
  )
    `catch` (\(_ :: SomeException) -> pure ())

drainMVar :: MVar a -> IO ()
drainMVar mv = do
  m <- tryTakeMVar mv
  case m of
    Nothing -> pure ()
    Just _ -> drainMVar mv
