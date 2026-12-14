-- | Warp + WAI static deck server and WebSocket sync endpoint (@/ws@) for
-- live reload, presenter display (@/presenter@), and LAN remote (@/remote@).
module Slidenotes.Server.App
  ( ServerConfig (..)
  , defaultServerConfig
  , mkWaiApplication
  , mkWaiApplicationWithGhci
  , runSlideServer
  , runSlideServerWithHub
  , notifyDeckReload
  , notifyHotCss
  , notifyHotDeck
  , notifyDevError
  , notifyDevClearError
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
import Data.Text.Encoding qualified as TE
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
  , devGhciUrl :: !(Maybe (IO (Maybe Text)))
  }

-- | Default development & LAN presenter server settings.
defaultServerConfig :: FilePath -> ServerConfig
defaultServerConfig distDir =
  ServerConfig
    { distDir
    , bindHost = "0.0.0.0"
    , port = 3030
    , annotationsFile = Nothing
    , devGhciUrl = Nothing
    }

-- | Build the WAI 'Wai.Application' combining static asset serving with the
-- @/ws@ WebSocket sync endpoint.
mkWaiApplication :: FilePath -> SyncHub -> Wai.Application
mkWaiApplication distDir = mkWaiApplicationWithGhci distDir Nothing

-- | Build the WAI 'Wai.Application', optionally intercepting
-- @/runtime/boot.mjs@ and @/__sn_ghci_url@ to bootstrap a live
-- @GHCI_BROWSER=1@ Wasm session.
mkWaiApplicationWithGhci
  :: FilePath
  -> Maybe (IO (Maybe Text))
  -> SyncHub
  -> Wai.Application
mkWaiApplicationWithGhci distDir mGhciUrl hub =
  WaiWS.websocketsOr
    WS.defaultConnectionOptions
    (wsApp hub)
    (staticApp distDir mGhciUrl)

-- | Start the Warp server and print local + presenter/remote URLs.
runSlideServer :: ServerConfig -> IO ()
runSlideServer cfg = do
  hub <- newSyncHub cfg.annotationsFile
  runSlideServerWithHub cfg hub

-- | Start the Warp server using an externally managed 'SyncHub' (for live
-- development watchers and GHCi supervisors).
runSlideServerWithHub :: ServerConfig -> SyncHub -> IO ()
runSlideServerWithHub cfg hub = do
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
  case cfg.devGhciUrl of
    Just _ ->
      putStrLn
        "  GHCi Wasm : enabled (dynamic dyld.mjs session via /__sn_ghci_url)"
    Nothing -> pure ()
  Warp.runSettings
    settings
    (mkWaiApplicationWithGhci cfg.distDir cfg.devGhciUrl hub)

-- | Push a full page reload signal to all connected browsers.
notifyDeckReload :: SyncHub -> Text -> IO ()
notifyDeckReload hub rev = broadcastMessage hub Nothing (MsgReloadDeck rev)

-- | Push an in-place CSS hot-reload signal to all connected browsers.
notifyHotCss :: SyncHub -> Text -> IO ()
notifyHotCss hub rev = broadcastMessage hub Nothing (MsgHotCss rev)

-- | Push an in-place HTML\/manifest hot-reload signal to all connected browsers.
notifyHotDeck :: SyncHub -> Text -> IO ()
notifyHotDeck hub rev = broadcastMessage hub Nothing (MsgHotDeck rev)

-- | Display a dev-mode compiler error overlay in all connected browsers.
notifyDevError :: SyncHub -> Text -> IO ()
notifyDevError hub errMsg = broadcastMessage hub Nothing (MsgDevError errMsg)

-- | Dismiss the dev-mode compiler error overlay in all connected browsers.
notifyDevClearError :: SyncHub -> IO ()
notifyDevClearError hub = broadcastMessage hub Nothing MsgDevClearError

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

staticApp :: FilePath -> Maybe (IO (Maybe Text)) -> Wai.Application
staticApp distDir mGhciUrl req respond = do
  let pathSegs = Wai.pathInfo req
  case (mGhciUrl, pathSegs) of
    (Just getUrl, ["__sn_ghci_url"]) -> do
      mUrl <- getUrl
      let body = Aeson.encode (Aeson.object ["url" Aeson..= mUrl])
          hdrs =
            [ (HTTP.hContentType, "application/json; charset=utf-8")
            , ("Cache-Control", "no-store")
            ]
      respond (Wai.responseLBS HTTP.status200 hdrs body)
    (Just _, ["runtime", "boot.mjs"]) -> do
      let hdrs =
            [ (HTTP.hContentType, "text/javascript; charset=utf-8")
            , ("Cache-Control", "no-store")
            ]
      respond
        ( Wai.responseLBS
            HTTP.status200
            hdrs
            (BSL.fromStrict (TE.encodeUtf8 ghciBootModule))
        )
    _ -> do
      let relPath = case pathSegs of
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

ghciBootModule :: Text
ghciBootModule =
  T.unlines
    [ "// Auto-generated slidenotes dev boot shim connecting to GHCI_BROWSER=1"
    , "import { installSnBridge } from \"./dom-bridge.mjs\";"
    , "installSnBridge();"
    , "window.__snBridge.ensureDevSync();"
    , "window.__snBridge.setDevStatusBadge(\"GHCi Wasm: waiting for session...\");"
    , "async function connectGhci() {"
    , "  for (let attempt = 1; attempt <= 240; attempt++) {"
    , "    try {"
    , "      const resp = await fetch(\"/__sn_ghci_url\", { cache: \"no-store\" });"
    , "      if (resp.ok) {"
    , "        const data = await resp.json();"
    , "        if (data && typeof data.url === \"string\" && data.url.length > 0) {"
    , "          window.__snBridge.setDevStatusBadge(\"GHCi Wasm: loading modules...\");"
    , "          await import(data.url);"
    , "          const waitForMount = setInterval(() => {"
    , "            const host = document.getElementById(\"sn-slide-host\");"
    , "            if (host && host.children.length > 0) {"
    , "              clearInterval(waitForMount);"
    , "              window.__snBridge.setDevStatusBadge(\"\");"
    , "            }"
    , "          }, 120);"
    , "          return;"
    , "        }"
    , "      }"
    , "    } catch (_err) {"
    , "      // dyld.mjs HTTP server still booting or restarting"
    , "    }"
    , "    await new Promise((r) => setTimeout(r, 250));"
    , "  }"
    , "  window.__snBridge.setDevStatusBadge(\"\");"
    , "  window.__snBridge.showDevErrorOverlay("
    , "    \"Timed out waiting for GHCi Wasm dyld.mjs session.\\n\" +"
    , "    \"Check terminal logs or run slidenotes dev --no-ghci.\""
    , "  );"
    , "}"
    , "connectGhci();"
    ]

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
