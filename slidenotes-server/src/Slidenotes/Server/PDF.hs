-- | Pure-Haskell zero-Node headless Chrome / Chromium CDP PDF exporter.
-- Serves the compiled static deck on an ephemeral localhost port, drives
-- headless Chrome over Chrome DevTools Protocol WebSockets (@Page.navigate@,
-- @Runtime.evaluate@ waiting for @window.__slidenotesReady@, @Page.printToPDF@),
-- and writes the resulting vector PDF.
module Slidenotes.Server.PDF
  ( PdfExportOptions (..)
  , defaultPdfExportOptions
  , discoverChromeBinary
  , cdpNavigateCmd
  , cdpEvalReadyCmd
  , cdpPrintToPdfCmd
  , parseCdpPdfResult
  , exportDeckPdf
  )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, catch)
import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.Socket qualified as Sock
import Network.Socket.ByteString qualified as SockBS
import Network.Wai.Handler.Warp qualified as Warp
import Network.WebSockets qualified as WS
import System.Directory (doesFileExist, findExecutable)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , terminateProcess
  )

import Slidenotes.Server.App (mkWaiApplication)
import Slidenotes.Server.Hub (newSyncHub)

-- | Options controlling PDF export via headless Chrome CDP.
data PdfExportOptions = PdfExportOptions
  { distDir :: !FilePath
  , outputPdf :: !FilePath
  , withClicks :: !Bool
  , chromePath :: !(Maybe FilePath)
  , timeoutSec :: !Int
  }
  deriving (Show, Eq)

-- | Default PDF export options (@clicks=final@, 30s timeout, auto-detected Chrome).
defaultPdfExportOptions :: FilePath -> FilePath -> PdfExportOptions
defaultPdfExportOptions distDir outputPdf =
  PdfExportOptions
    { distDir
    , outputPdf
    , withClicks = False
    , chromePath = Nothing
    , timeoutSec = 30
    }

-- | Locate a Chrome / Chromium / Edge executable on macOS or Linux.
discoverChromeBinary :: Maybe FilePath -> IO (Maybe FilePath)
discoverChromeBinary (Just explicit) = do
  ok <- doesFileExist explicit
  pure (if ok then Just explicit else Nothing)
discoverChromeBinary Nothing = firstPresent candidates
  where
    candidates =
      [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
      , "/Applications/Chromium.app/Contents/MacOS/Chromium"
      , "/Applications/Brave Browser.app/Contents/MacOS/Brave Browser"
      ]
    exeNames = ["google-chrome", "chromium", "chromium-browser", "chrome"]
    firstPresent [] = firstExe exeNames
    firstPresent (p : ps) = do
      ok <- doesFileExist p
      if ok then pure (Just p) else firstPresent ps
    firstExe [] = pure Nothing
    firstExe (e : es) = do
      m <- findExecutable e
      case m of
        Just p -> pure (Just p)
        Nothing -> firstExe es

-- | Build a CDP @Page.navigate@ JSON-RPC command.
cdpNavigateCmd :: Int -> Text -> BSL.ByteString
cdpNavigateCmd reqId url =
  Aeson.encode $
    Aeson.object
      [ "id" .= reqId
      , "method" .= ("Page.navigate" :: Text)
      , "params" .= Aeson.object ["url" .= url]
      ]

-- | Build a CDP @Runtime.evaluate@ command checking @window.__slidenotesReady@.
cdpEvalReadyCmd :: Int -> BSL.ByteString
cdpEvalReadyCmd reqId =
  Aeson.encode $
    Aeson.object
      [ "id" .= reqId
      , "method" .= ("Runtime.evaluate" :: Text)
      , "params"
          .= Aeson.object
            [ "expression" .= ("Boolean(window.__slidenotesReady)" :: Text)
            , "returnByValue" .= True
            ]
      ]

-- | Build a CDP @Page.printToPDF@ JSON-RPC command honoring @@page@ CSS size.
cdpPrintToPdfCmd :: Int -> BSL.ByteString
cdpPrintToPdfCmd reqId =
  Aeson.encode $
    Aeson.object
      [ "id" .= reqId
      , "method" .= ("Page.printToPDF" :: Text)
      , "params"
          .= Aeson.object
            [ "printBackground" .= True
            , "preferCSSPageSize" .= True
            , "marginTop" .= (0 :: Double)
            , "marginBottom" .= (0 :: Double)
            , "marginLeft" .= (0 :: Double)
            , "marginRight" .= (0 :: Double)
            ]
      ]

-- | Extract and base64-decode PDF bytes from a CDP @Page.printToPDF@ response.
parseCdpPdfResult :: Int -> BSL.ByteString -> Either Text ByteString
parseCdpPdfResult expectedId raw =
  case Aeson.eitherDecode raw of
    Left err -> Left ("Invalid CDP JSON: " <> T.pack err)
    Right (Object obj) ->
      case KM.lookup "id" obj of
        Just (Number n)
          | round n == expectedId ->
              case KM.lookup "result" obj of
                Just (Object resObj) ->
                  case KM.lookup "data" resObj of
                    Just (String b64) ->
                      case B64.decode (TE.encodeUtf8 b64) of
                        Left err ->
                          Left ("Invalid base64 PDF payload: " <> T.pack err)
                        Right bytes -> Right bytes
                    _ -> Left "CDP printToPDF result missing base64 data field"
                _ -> Left "CDP response missing result object"
        _ -> Left "CDP response id mismatch"
    Right _ -> Left "Expected JSON object in CDP response"

-- | Export a compiled @slidenotes@ deck directory to a vector PDF using
-- headless Chrome/Chromium over Chrome DevTools Protocol (zero Node.js).
exportDeckPdf :: PdfExportOptions -> IO (Either Text FilePath)
exportDeckPdf opts = do
  mChrome <- discoverChromeBinary opts.chromePath
  case mChrome of
    Nothing ->
      pure
        ( Left
            "Chrome/Chromium binary not found. Install Google Chrome/Chromium or pass --chrome PATH."
        )
    Just chromeBin -> do
      hub <- newSyncHub Nothing
      (deckPort, deckSock) <- Warp.openFreePort
      cdpPort <- pickFreePort
      bracket
        ( forkIO
            ( Warp.runSettingsSocket
                Warp.defaultSettings
                deckSock
                (mkWaiApplication opts.distDir hub)
            )
        )
        (\tid -> killThread tid >> Sock.close deckSock)
        $ \_ -> do
          let query =
                if opts.withClicks then "?print&clicks=steps" else "?print"
              targetUrl =
                "http://127.0.0.1:" <> T.pack (show deckPort) <> "/" <> query
              chromeArgs =
                [ "--headless=new"
                , "--disable-gpu"
                , "--no-first-run"
                , "--no-default-browser-check"
                , "--remote-debugging-port=" <> show cdpPort
                , "about:blank"
                ]
              cp =
                (proc chromeBin chromeArgs)
                  { std_out = NoStream
                  , std_err = NoStream
                  }
          bracket
            (createProcess cp)
            (\(_, _, _, ph) -> terminateProcess ph)
            $ \_ -> do
              mWsPath <- waitForCdpTarget cdpPort (opts.timeoutSec * 5)
              case mWsPath of
                Nothing ->
                  pure
                    ( Left
                        "Timed out waiting for headless Chrome DevTools endpoint"
                    )
                Just wsPath -> do
                  pdfRes <-
                    runCdpSession cdpPort wsPath targetUrl (opts.timeoutSec * 5)
                  case pdfRes of
                    Left err -> pure (Left err)
                    Right bytes -> do
                      BS.writeFile opts.outputPdf bytes
                      pure (Right opts.outputPdf)

pickFreePort :: IO Int
pickFreePort = do
  (p, s) <- Warp.openFreePort
  Sock.close s
  pure p

waitForCdpTarget :: Int -> Int -> IO (Maybe String)
waitForCdpTarget _ 0 = pure Nothing
waitForCdpTarget port retries = do
  res <- fetchCdpTargetPath port `catch` (\(_ :: SomeException) -> pure Nothing)
  case res of
    Just p -> pure (Just p)
    Nothing -> do
      threadDelay 200000
      waitForCdpTarget port (retries - 1)

-- | Minimal HTTP/1.1 GET /json/list over loopback TCP (no extra HTTP client dep).
fetchCdpTargetPath :: Int -> IO (Maybe String)
fetchCdpTargetPath port = do
  addrs <-
    Sock.getAddrInfo
      (Just Sock.defaultHints{Sock.addrSocketType = Sock.Stream})
      (Just "127.0.0.1")
      (Just (show port))
  case addrs of
    [] -> pure Nothing
    (addr : _) ->
      bracket
        ( Sock.socket
            (Sock.addrFamily addr)
            (Sock.addrSocketType addr)
            (Sock.addrProtocol addr)
        )
        Sock.close
        $ \sock -> do
          Sock.connect sock (Sock.addrAddress addr)
          let req =
                "GET /json/list HTTP/1.1\r\nHost: 127.0.0.1:"
                  <> TE.encodeUtf8 (T.pack (show port))
                  <> "\r\nConnection: close\r\n\r\n"
          sendAllBytes sock req
          rawResp <- recvAllBytes sock
          let (_, bodyWithSep) = BS.breakSubstring "\r\n\r\n" rawResp
              body = BS.drop 4 bodyWithSep
          pure (extractPageWsPath (BSL.fromStrict body))

extractPageWsPath :: BSL.ByteString -> Maybe String
extractPageWsPath body =
  case Aeson.decode body of
    Just (Array arr) -> firstPage (foldr (:) [] arr)
    _ -> Nothing
  where
    firstPage [] = Nothing
    firstPage (Object o : rest)
      | KM.lookup "type" o == Just (String "page")
      , Just (String wsUrl) <- KM.lookup "webSocketDebuggerUrl" o =
          case T.breakOn "/devtools/" wsUrl of
            (_, path) | not (T.null path) -> Just (T.unpack path)
            _ -> firstPage rest
    firstPage (_ : rest) = firstPage rest

runCdpSession :: Int -> String -> Text -> Int -> IO (Either Text ByteString)
runCdpSession port wsPath targetUrl maxPolls =
  ( WS.runClient "127.0.0.1" port wsPath $ \conn -> do
      WS.sendTextData conn (cdpNavigateCmd 1 targetUrl)
      waitReady conn 10 maxPolls
      WS.sendTextData conn (cdpPrintToPdfCmd 999)
      waitForPdf conn 999
  )
    `catch` ( \(e :: SomeException) ->
                pure (Left ("CDP session failed: " <> T.pack (show e)))
            )
  where
    waitReady _ _ 0 = pure ()
    waitReady conn reqId n = do
      threadDelay 200000
      WS.sendTextData conn (cdpEvalReadyCmd reqId)
      ready <- readUntilId conn reqId
      if ready then pure () else waitReady conn (reqId + 1) (n - 1)

    readUntilId conn reqId = do
      msg <- WS.receiveData conn :: IO BSL.ByteString
      case Aeson.decode msg of
        Just (Object o)
          | Just (Number n) <- KM.lookup "id" o
          , round n == reqId ->
              pure (isTrueEvalResult o)
        _ -> readUntilId conn reqId

    isTrueEvalResult o =
      case KM.lookup "result" o of
        Just (Object r1) ->
          case KM.lookup "result" r1 of
            Just (Object r2) -> KM.lookup "value" r2 == Just (Bool True)
            _ -> False
        _ -> False

    waitForPdf conn reqId = do
      msg <- WS.receiveData conn :: IO BSL.ByteString
      case parseCdpPdfResult reqId msg of
        Right bytes -> pure (Right bytes)
        Left err
          | "id mismatch" `T.isInfixOf` err -> waitForPdf conn reqId
          | otherwise -> pure (Left err)

sendAllBytes :: Sock.Socket -> ByteString -> IO ()
sendAllBytes = SockBS.sendAll

recvAllBytes :: Sock.Socket -> IO ByteString
recvAllBytes sock = go []
  where
    go acc = do
      chunk <- SockBS.recv sock 4096
      if BS.null chunk
        then pure (BS.concat (reverse acc))
        else go (chunk : acc)
