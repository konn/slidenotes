-- | STM broadcast hub synchronizing projector, presenter, and LAN remote
-- clients over WebSockets, with optional JSON ink persistence.
module Slidenotes.Server.Hub
  ( ClientId (..)
  , HubState (..)
  , emptyHubState
  , applyHubMessage
  , SyncHub
  , newSyncHub
  , registerClient
  , unregisterClient
  , handleIncomingMessage
  , broadcastMessage
  , snapshotSyncMessages
  , loadAnnotationsIfPresent
  , saveAnnotationsIfConfigured
  )
where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , readTVarIO
  , writeTVar
  )
import Control.Exception (SomeException, catch)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Network.WebSockets qualified as WS
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  )
import System.FilePath (takeDirectory)

import Slidenotes.Core.Protocol
  ( ClientRole (..)
  , InkStroke (..)
  , SyncMessage (..)
  , SyncNavPayload (..)
  , TimerPayload (..)
  )
import Slidenotes.Core.Types (SlideIndex (..))

-- | Monotonically allocated identifier for a connected WebSocket client.
newtype ClientId = ClientId{unClientId :: Int}
  deriving (Show, Eq, Ord)

-- | Pure replicated presentation session state held by the hub.
data HubState = HubState
  { lastNav :: !(Maybe SyncNavPayload)
  , lastTimer :: !(Maybe TimerPayload)
  , inkBySlide :: !(Map Int [InkStroke])
  }
  deriving (Show, Eq)

-- | Initial empty 'HubState'.
emptyHubState :: HubState
emptyHubState =
  HubState
    { lastNav = Nothing
    , lastTimer = Nothing
    , inkBySlide = Map.empty
    }

-- | Purely apply an incoming 'SyncMessage' to 'HubState'.
applyHubMessage :: SyncMessage -> HubState -> HubState
applyHubMessage msg HubState{lastNav, lastTimer, inkBySlide} = case msg of
  MsgSyncNav nav ->
    HubState{lastNav = Just nav, lastTimer, inkBySlide}
  MsgPresenterTimer tp ->
    HubState{lastNav, lastTimer = Just tp, inkBySlide}
  MsgInkStroke stroke ->
    let k = stroke.slide.unSlideIndex
        updated = Map.insertWith (\new old -> old <> new) k [stroke] inkBySlide
     in HubState{lastNav, lastTimer, inkBySlide = updated}
  MsgInkUndo sIdx ->
    let k = sIdx.unSlideIndex
        dropLast xs = case reverse xs of
          [] -> []
          (_ : rest) -> reverse rest
        updated = Map.adjust dropLast k inkBySlide
     in HubState{lastNav, lastTimer, inkBySlide = updated}
  MsgInkClear sIdx ->
    let updated = Map.delete sIdx.unSlideIndex inkBySlide
     in HubState{lastNav, lastTimer, inkBySlide = updated}
  _ -> HubState{lastNav, lastTimer, inkBySlide}

data ConnectedClient = ConnectedClient
  { role :: !ClientRole
  , conn :: !WS.Connection
  }

-- | Live concurrent WebSocket sync hub.
data SyncHub = SyncHub
  { nextIdVar :: !(TVar Int)
  , clientsVar :: !(TVar (Map ClientId ConnectedClient))
  , stateVar :: !(TVar HubState)
  , annotationsFile :: !(Maybe FilePath)
  }

-- | Create a new 'SyncHub', optionally backed by a JSON annotations file.
newSyncHub :: Maybe FilePath -> IO SyncHub
newSyncHub annotationsFile = do
  nextIdVar <- newTVarIO 1
  clientsVar <- newTVarIO Map.empty
  initialState <- loadAnnotationsIfPresent annotationsFile
  stateVar <- newTVarIO initialState
  pure SyncHub{nextIdVar, clientsVar, stateVar, annotationsFile}

-- | Register a newly connected WebSocket client and return its 'ClientId'.
registerClient :: SyncHub -> ClientRole -> WS.Connection -> IO ClientId
registerClient hub role conn =
  atomically $ do
    cid <- ClientId <$> readTVar hub.nextIdVar
    writeTVar hub.nextIdVar (cid.unClientId + 1)
    modifyTVar' hub.clientsVar (Map.insert cid ConnectedClient{role, conn})
    pure cid

-- | Remove a disconnected client from the hub.
unregisterClient :: SyncHub -> ClientId -> IO ()
unregisterClient hub cid =
  atomically (modifyTVar' hub.clientsVar (Map.delete cid))

-- | Return initial catch-up 'SyncMessage's for a newly joined client.
snapshotSyncMessages :: SyncHub -> IO [SyncMessage]
snapshotSyncMessages hub = do
  st <- readTVarIO hub.stateVar
  let navMsg = maybe [] (\n -> [MsgSyncNav n]) st.lastNav
      timerMsg = maybe [] (\t -> [MsgPresenterTimer t]) st.lastTimer
      inkMsgs =
        [ MsgInkStroke s
        | (_, strokes) <- Map.toAscList st.inkBySlide
        , s <- strokes
        ]
  pure (navMsg <> timerMsg <> inkMsgs)

-- | Update hub state, optionally persist ink, and fan out to all other clients.
handleIncomingMessage :: SyncHub -> ClientId -> SyncMessage -> IO ()
handleIncomingMessage hub sender msg = do
  case msg of
    MsgHello newRole ->
      atomically $
        modifyTVar'
          hub.clientsVar
          ( Map.adjust
              (\c -> ConnectedClient{role = newRole, conn = c.conn})
              sender
          )
    _ -> do
      atomically (modifyTVar' hub.stateVar (applyHubMessage msg))
      case msg of
        MsgInkStroke _ -> saveAnnotationsIfConfigured hub
        MsgInkUndo _ -> saveAnnotationsIfConfigured hub
        MsgInkClear _ -> saveAnnotationsIfConfigured hub
        _ -> pure ()
      broadcastMessage hub (Just sender) msg

-- | Broadcast a 'SyncMessage' to every connected client (excluding @mSender@).
broadcastMessage :: SyncHub -> Maybe ClientId -> SyncMessage -> IO ()
broadcastMessage hub mSender msg = do
  clients <- readTVarIO hub.clientsVar
  let payload = Aeson.encode msg
  mapM_
    ( \(cid, c) ->
        if Just cid == mSender
          then pure ()
          else
            WS.sendTextData c.conn payload
              `catch` (\(_ :: SomeException) -> unregisterClient hub cid)
    )
    (Map.toList clients)

-- | Load persisted ink strokes from disk when @annotationsFile@ is configured.
loadAnnotationsIfPresent :: Maybe FilePath -> IO HubState
loadAnnotationsIfPresent Nothing = pure emptyHubState
loadAnnotationsIfPresent (Just path) = do
  exists <- doesFileExist path
  if not exists
    then pure emptyHubState
    else do
      raw <- BSL.readFile path
      pure $ case Aeson.decode raw of
        Just mp ->
          HubState{lastNav = Nothing, lastTimer = Nothing, inkBySlide = mp}
        Nothing -> emptyHubState

-- | Persist current ink strokes to disk if @annotationsFile@ is configured.
saveAnnotationsIfConfigured :: SyncHub -> IO ()
saveAnnotationsIfConfigured hub =
  case hub.annotationsFile of
    Nothing -> pure ()
    Just path -> do
      st <- readTVarIO hub.stateVar
      createDirectoryIfMissing True (takeDirectory path)
      BSL.writeFile path (Aeson.encode st.inkBySlide)
