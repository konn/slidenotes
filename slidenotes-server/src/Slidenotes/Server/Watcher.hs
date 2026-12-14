-- | Cross-platform recursive file watcher and change classifier for
-- @slidenotes dev@ (pure polling via @directory@ + @time@ with zero OS-specific
-- native C bindings).
module Slidenotes.Server.Watcher
  ( WatchChange (..)
  , FileStamp (..)
  , classifyFileName
  , classifyChangedPath
  , classifyChangedPaths
  , isIgnoredDirName
  , diffSnapshots
  , snapshotDirectories
  , watchDirectories
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch)
import Control.Monad (forM)
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Time.Clock (UTCTime)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , getFileSize
  , getModificationTime
  , listDirectory
  )
import System.FilePath
  ( splitDirectories
  , takeExtension
  , takeFileName
  , (</>)
  )

-- | Coarse severity classification of modified deck files, ordered so that
-- simultaneous edits coalesce cleanly via @max@ ('Semigroup').
data WatchChange
  = ChangeNone
  | ChangeCssOnly
  | ChangeDeckContent
  | ChangeHaskellSource
  | ChangeCabalConfig
  deriving (Show, Eq, Ord, Enum, Bounded)

instance Semigroup WatchChange where
  (<>) = max

instance Monoid WatchChange where
  mempty = ChangeNone

-- | File modification timestamp and byte size used to detect edits reliably
-- even within the same filesystem clock tick.
data FileStamp = FileStamp
  { modTime :: !UTCTime
  , fileSize :: !Integer
  }
  deriving (Show, Eq)

-- | Directory basenames always excluded from recursive deck watching.
isIgnoredDirName :: FilePath -> Bool
isIgnoredDirName name =
  name
    `elem` [ ".git"
           , ".slidenotes"
           , ".stack-work"
           , "_build"
           , "_site"
           , "dist"
           , "dist-newstyle"
           , "dist-wasm"
           , "dist-wasm-dev"
           , "dist-wasm-ghci"
           , "node_modules"
           ]

-- | Classify a filename (basename only, ignoring ancestor directories) into
-- the minimal rebuild\/HMR action required.
classifyFileName :: FilePath -> WatchChange
classifyFileName rawName
  | isTempFile name = ChangeNone
  | isCabalConfigFile name = ChangeCabalConfig
  | otherwise =
      case map toLower (takeExtension name) of
        ".cabal" -> ChangeCabalConfig
        ".hs" -> ChangeHaskellSource
        ".lhs" -> ChangeHaskellSource
        ".hsig" -> ChangeHaskellSource
        ".hs-boot" -> ChangeHaskellSource
        ".css" -> ChangeCssOnly
        ".md" -> ChangeDeckContent
        ".markdown" -> ChangeDeckContent
        ".toml" -> ChangeDeckContent
        ".yaml" -> ChangeDeckContent
        ".yml" -> ChangeDeckContent
        ".sty" -> ChangeDeckContent
        ".tex" -> ChangeDeckContent
        ".json" -> ChangeDeckContent
        ".svg" -> ChangeDeckContent
        ".png" -> ChangeDeckContent
        ".jpg" -> ChangeDeckContent
        ".jpeg" -> ChangeDeckContent
        ".webp" -> ChangeDeckContent
        ".gif" -> ChangeDeckContent
        ".woff2" -> ChangeDeckContent
        ".theme" -> ChangeDeckContent
        ".xml" -> ChangeDeckContent
        ".txt" -> ChangeDeckContent
        ".mjs" -> ChangeDeckContent
        ".js" -> ChangeDeckContent
        _ -> ChangeNone
  where
    name = takeFileName rawName

    isTempFile n =
      null n
        || n == ".DS_Store"
        || ".#" `isPrefixOf` n
        || "#" `isPrefixOf` n
        || "~" `isSuffixOf` n
        || ".swp" `isSuffixOf` n
        || ".swo" `isSuffixOf` n
        || ".tmp" `isSuffixOf` n
        || ".sn-ghci-init" `isPrefixOf` n

    isCabalConfigFile n =
      n
        `elem` [ "cabal.project"
               , "cabal.project.local"
               , "cabal.project.freeze"
               , "cabal-common.project"
               , "cabal-wasm.project"
               , "package.yaml"
               ]

-- | Classify a relative file path into the minimal rebuild\/HMR action required,
-- ignoring standard build\/VCS directories in the path.
classifyChangedPath :: FilePath -> WatchChange
classifyChangedPath rawPath
  | any isIgnoredDirName (splitDirectories rawPath) = ChangeNone
  | otherwise = classifyFileName rawPath

-- | Combine classifications of multiple simultaneously changed paths.
classifyChangedPaths :: [FilePath] -> WatchChange
classifyChangedPaths = foldMap classifyChangedPath

-- | Compute all paths added, removed, or modified between two directory snapshots.
diffSnapshots :: Map FilePath FileStamp -> Map FilePath FileStamp -> [FilePath]
diffSnapshots oldSnap newSnap =
  let addedOrChanged =
        [ p
        | (p, stamp) <- Map.toList newSnap
        , Map.lookup p oldSnap /= Just stamp
        ]
      removed =
        [ p
        | p <- Map.keys oldSnap
        , not (Map.member p newSnap)
        ]
   in addedOrChanged <> removed

-- | Recursively snapshot all relevant watchable files under @roots@, skipping
-- @excludedDirs@ (canonicalized) and standard build\/VCS directories.
snapshotDirectories
  :: [FilePath]
  -> [FilePath]
  -> IO (Map FilePath FileStamp)
snapshotDirectories roots excludedDirs = do
  canonExcluded <-
    catMaybes
      <$> mapM
        ( \d ->
            (Just <$> canonicalizePath d)
              `catch` (\(_ :: SomeException) -> pure Nothing)
        )
        excludedDirs
  maps <- mapM (scanRoot canonExcluded) roots
  pure (Map.unions maps)
  where
    scanRoot :: [FilePath] -> FilePath -> IO (Map FilePath FileStamp)
    scanRoot excl root = do
      isDir <- doesDirectoryExist root
      if isDir
        then do
          cRoot <-
            canonicalizePath root `catch` (\(_ :: SomeException) -> pure root)
          if isExcluded excl cRoot
            then pure Map.empty
            else walkDir excl cRoot ""
        else do
          isFile <- doesFileExist root
          if isFile
            then do
              cFile <-
                canonicalizePath root
                  `catch` (\(_ :: SomeException) -> pure root)
              if classifyChangedPath (takeFileName cFile) == ChangeNone
                then pure Map.empty
                else maybe Map.empty (Map.singleton cFile) <$> statFile cFile
            else pure Map.empty

    walkDir :: [FilePath] -> FilePath -> FilePath -> IO (Map FilePath FileStamp)
    walkDir excl dir relPrefix = do
      entries <-
        listDirectory dir `catch` (\(_ :: SomeException) -> pure [])
      subMaps <- forM entries $ \entry -> do
        let full = dir </> entry
            rel = if null relPrefix then entry else relPrefix </> entry
        if isIgnoredDirName entry || isExcluded excl full
          then pure Map.empty
          else do
            isDir <- doesDirectoryExist full
            if isDir
              then walkDir excl full rel
              else
                if classifyChangedPath rel == ChangeNone
                  then pure Map.empty
                  else maybe Map.empty (Map.singleton full) <$> statFile full
      pure (Map.unions subMaps)

    isExcluded :: [FilePath] -> FilePath -> Bool
    isExcluded excl target =
      any (\e -> target == e || (e <> "/") `isPrefixOf` target) excl

    statFile :: FilePath -> IO (Maybe FileStamp)
    statFile p =
      ( do
          mt <- getModificationTime p
          sz <- getFileSize p
          pure (Just FileStamp{modTime = mt, fileSize = sz})
      )
        `catch` (\(_ :: SomeException) -> pure Nothing)

-- | Continuously watch @roots@ (excluding @excludedDirs@) at @intervalMs@
-- resolution, debouncing rapid multi-file saves until consecutive snapshots
-- settle, then invoking @onChanged@ with the modified paths.
watchDirectories
  :: [FilePath]
  -> [FilePath]
  -> Int
  -> ([FilePath] -> IO ())
  -> IO ()
watchDirectories roots excludedDirs intervalMs onChanged = do
  snap0 <- snapshotDirectories roots excludedDirs
  loop snap0
  where
    delayUs = max 50000 (intervalMs * 1000)

    loop prevSnap = do
      threadDelay delayUs
      curSnap <- snapshotDirectories roots excludedDirs
      let changed = diffSnapshots prevSnap curSnap
      if null changed
        then loop curSnap
        else do
          -- Short settle wait so atomic editor saves / multi-file writes coalesce
          threadDelay 120000
          settledSnap <- snapshotDirectories roots excludedDirs
          let allChanged = diffSnapshots prevSnap settledSnap
          if null allChanged
            then loop settledSnap
            else do
              onChanged allChanged
              loop settledSnap
