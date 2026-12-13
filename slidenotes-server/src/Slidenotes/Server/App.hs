-- | Warp + WAI static deck server and WebSocket sync endpoint (@/ws@) for
-- live reload, presenter display (@/presenter@), and LAN remote (@/remote@).
module Slidenotes.Server.App
  ( ServerConfig (..)
  , defaultServerConfig
  , mkWaiApplication
  , runSlideServer
  , notifyDeckReload
  , mimeTypeForPath
  )
where

import Control.Exception (SomeException, bracket, catch)
import Control.Monad (forever)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BSL
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WebSockets qualified as WaiWS
import Network.WebSockets qualified as WS
import System.Directory (doesFileExist)
import System.FilePath
  ( joinPath
  , normalise
  , takeExtension
  , (</>)
  )

import Slidenotes.Core.Protocol (ClientRole (..), SyncMessage (..))
import Slidenotes.Server.Hub
  ( SyncHub
  , broadcastMessage
  , handleIncomingMessage
  , newSyncHub
  , registerClient
  , snapshotSyncMessages
  , unregisterClient
  )

-- | Configuration for the local / LAN presentation server.
data ServerConfig = ServerConfig
  { distDir :: !FilePath
  , bindHost :: !Text
  , port :: !Int
  , annotationsFile :: !(Maybe FilePath)
  }
  deriving (Show, Eq)

-- | Default development & LAN presenter server settings.
defaultServerConfig :: FilePath -> ServerConfig
defaultServerConfig distDir =
  ServerConfig
    { distDir
    , bindHost = "0.0.0.0"
    , port = 3030
    , annotationsFile = Nothing
    }

-- | Build the WAI 'Wai.Application' combining static asset serving with the
-- @/ws@ WebSocket sync endpoint.
mkWaiApplication :: FilePath -> SyncHub -> Wai.Application
mkWaiApplication distDir hub =
  WaiWS.websocketsOr
    WS.defaultConnectionOptions
    (wsApp hub)
    (staticApp distDir)

-- | Start the Warp server and print local + presenter/remote URLs.
runSlideServer :: ServerConfig -> IO ()
runSlideServer cfg = do
  hub <- newSyncHub cfg.annotationsFile
  let settings =
        Warp.setPort cfg.port $
          Warp.setHost (fromString (T.unpack cfg.bindHost)) Warp.defaultSettings
  putStrLn
    ( "slidenotes server listening on http://"
        <> T.unpack cfg.bindHost
        <> ":"
        <> show cfg.port
    )
  putStrLn ("  Deck      : http://127.0.0.1:" <> show cfg.port <> "/")
  putStrLn ("  Presenter : http://127.0.0.1:" <> show cfg.port <> "/presenter")
  putStrLn ("  Remote    : http://127.0.0.1:" <> show cfg.port <> "/remote")
  Warp.runSettings settings (mkWaiApplication cfg.distDir hub)

-- | Push a live-reload signal to all connected browsers.
notifyDeckReload :: SyncHub -> Text -> IO ()
notifyDeckReload hub rev = broadcastMessage hub Nothing (MsgReloadDeck rev)

wsApp :: SyncHub -> WS.ServerApp
wsApp hub pending = do
  conn <- WS.acceptRequest pending
  WS.withPingThread conn 25 (pure ()) $
    bracket
      (registerClient hub RoleProjector conn)
      (unregisterClient hub)
      ( \cid -> do
          catchup <- snapshotSyncMessages hub
          mapM_ (WS.sendTextData conn . Aeson.encode) catchup
          forever
            ( do
                raw <- WS.receiveData conn :: IO BSL.ByteString
                case Aeson.eitherDecode raw of
                  Right (msg :: SyncMessage) ->
                    handleIncomingMessage hub cid msg
                  Left _ -> pure ()
            )
            `catch` (\(_ :: SomeException) -> pure ())
      )

staticApp :: FilePath -> Wai.Application
staticApp distDir req respond = do
  let pathSegs = Wai.pathInfo req
      relPath = case pathSegs of
        [] -> "index.html"
        ["presenter"] -> "index.html"
        ["remote"] -> "index.html"
        segs
          | any
              (\s -> s == ".." || T.isInfixOf "/" s || T.isInfixOf "\\" s)
              segs ->
              ""
          | otherwise ->
              normalise (joinPath (map T.unpack segs))
  if null relPath
    then respond (Wai.responseLBS HTTP.status400 [] "Invalid path")
    else do
      let fullPath = distDir </> relPath
      exists <- doesFileExist fullPath
      if not exists
        then respond (Wai.responseLBS HTTP.status404 [] "Not found")
        else do
          bytes <- BSL.readFile fullPath
          let hdrs =
                [ (HTTP.hContentType, mimeTypeForPath fullPath)
                , ("Cache-Control", "no-store")
                ]
          respond (Wai.responseLBS HTTP.status200 hdrs bytes)

-- | Determine the HTTP @Content-Type@ header for a bundled deck file.
mimeTypeForPath :: FilePath -> ByteString
mimeTypeForPath p = case takeExtension p of
  ".html" -> "text/html; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".mjs" -> "text/javascript; charset=utf-8"
  ".wasm" -> "application/wasm"
  ".json" -> "application/json; charset=utf-8"
  ".svg" -> "image/svg+xml"
  ".png" -> "image/png"
  ".jpg" -> "image/jpeg"
  ".jpeg" -> "image/jpeg"
  ".webp" -> "image/webp"
  ".woff2" -> "font/woff2"
  _ -> "application/octet-stream"
