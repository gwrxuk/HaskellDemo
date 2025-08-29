module ClimateMonitor.CQRS.EventStore
  ( -- * Event Store Operations
    EventStore (..)
  , createEventStore
  , appendEvent
  , appendEvents
  , readEvents
  , readEventsByType
  , readEventsFromVersion
  
  -- * Event Stream Operations
  , EventStream (..)
  , streamEvents
  , subscribeToEvents
  
  -- * Snapshots
  , Snapshot (..)
  , saveSnapshot
  , loadSnapshot
  ) where

import Control.Concurrent.STM
import Control.Monad (forM_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (encode, decode)
import Data.ByteString.Lazy (toStrict, fromStrict)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Database.PostgreSQL.Simple (Connection)

import qualified ClimateMonitor.Types as Types
import qualified ClimateMonitor.CQRS.Events as Events
import qualified ClimateMonitor.Database.Queries as Q

-- | Event store interface
data EventStore = EventStore
  { esConnection :: Connection
  , esVersion :: TVar Int
  , esSubscribers :: TVar [EventStream -> IO ()]
  }

-- | Event stream for real-time event processing
data EventStream = EventStream
  { streamId :: UUID
  , streamEvents :: [Events.ClimateEvent]
  , streamVersion :: Int
  } deriving (Eq, Show)

-- | Snapshot for event sourcing optimization
data Snapshot = Snapshot
  { snapshotId :: UUID
  , snapshotVersion :: Int
  , snapshotData :: Text
  , snapshotTimestamp :: Types.UTCTime
  } deriving (Eq, Show)

-- | Create a new event store
createEventStore :: Connection -> IO EventStore
createEventStore conn = do
  versionVar <- newTVarIO 0
  subscribersVar <- newTVarIO []
  pure $ EventStore
    { esConnection = conn
    , esVersion = versionVar
    , esSubscribers = subscribersVar
    }

-- | Append a single event to the store
appendEvent :: MonadIO m => EventStore -> Events.ClimateEvent -> m (Either Text Types.StoredEvent)
appendEvent eventStore event = appendEvents eventStore [event] >>= \case
  Left err -> pure $ Left err
  Right [storedEvent] -> pure $ Right storedEvent
  Right _ -> pure $ Left "Unexpected number of events returned"

-- | Append multiple events to the store
appendEvents :: MonadIO m => EventStore -> [Events.ClimateEvent] -> m (Either Text [Types.StoredEvent])
appendEvents eventStore events = liftIO $ do
  now <- getCurrentTime
  currentVersion <- readTVarIO (esVersion eventStore)
  
  -- Create stored events with metadata
  storedEvents <- mapM (createStoredEvent now currentVersion) (zip [1..] events)
  
  -- Store events in database
  result <- sequence <$> mapM (storeEvent (esConnection eventStore)) storedEvents
  
  case result of
    Left err -> pure $ Left err
    Right _ -> do
      -- Update version
      let newVersion = currentVersion + length events
      atomically $ writeTVar (esVersion eventStore) newVersion
      
      -- Notify subscribers
      notifySubscribers eventStore events newVersion
      
      pure $ Right storedEvents

-- | Create stored event with metadata
createStoredEvent :: Types.UTCTime -> Int -> (Int, Events.ClimateEvent) -> IO Types.StoredEvent
createStoredEvent timestamp baseVersion (offset, event) = do
  eventId <- nextRandom
  let metadata = Types.EventMetadata
        { Types.emEventId = Types.EventId eventId
        , Types.emTimestamp = timestamp
        , Types.emVersion = baseVersion + offset
        , Types.emCorrelationId = Nothing  -- Could be set based on command context
        , Types.emCausationId = Nothing
        }
      eventData = TE.decodeUtf8 . toStrict . Events.encodeEvent $ event
  
  pure $ Types.StoredEvent
    { Types.seMetadata = metadata
    , Types.seEventType = Events.eventTypeName event
    , Types.seEventData = eventData
    }

-- | Store event in database
storeEvent :: Connection -> Types.StoredEvent -> IO (Either Text ())
storeEvent conn storedEvent = do
  result <- try $ Q.insertEvent conn storedEvent
  case result of
    Left ex -> pure $ Left $ T.pack $ show ex
    Right _ -> pure $ Right ()
  where
    try :: IO a -> IO (Either IOError a)
    try action = do
      result <- Control.Exception.try action
      case result of
        Left ex -> pure $ Left ex
        Right val -> pure $ Right val

-- | Read events from the store
readEvents :: MonadIO m => EventStore -> Int -> Int -> m (Either Text [Types.StoredEvent])
readEvents eventStore offset limit = liftIO $ do
  result <- try $ Q.getEvents (esConnection eventStore) offset limit
  case result of
    Left ex -> pure $ Left $ T.pack $ show ex
    Right events -> pure $ Right events
  where
    try :: IO a -> IO (Either IOError a)
    try action = do
      result <- Control.Exception.try action
      case result of
        Left ex -> pure $ Left ex
        Right val -> pure $ Right val

-- | Read events by type
readEventsByType :: MonadIO m => EventStore -> Text -> m (Either Text [Types.StoredEvent])
readEventsByType eventStore eventType = liftIO $ do
  result <- try $ Q.getEventsByType (esConnection eventStore) eventType
  case result of
    Left ex -> pure $ Left $ T.pack $ show ex
    Right events -> pure $ Right events
  where
    try :: IO a -> IO (Either IOError a)
    try action = do
      result <- Control.Exception.try action
      case result of
        Left ex -> pure $ Left ex
        Right val -> pure $ Right val

-- | Read events from a specific version
readEventsFromVersion :: MonadIO m => EventStore -> Int -> m (Either Text [Types.StoredEvent])
readEventsFromVersion eventStore version = liftIO $ do
  result <- try $ Q.getEventsAfterVersion (esConnection eventStore) version
  case result of
    Left ex -> pure $ Left $ T.pack $ show ex
    Right events -> pure $ Right events
  where
    try :: IO a -> IO (Either IOError a)
    try action = do
      result <- Control.Exception.try action
      case result of
        Left ex -> pure $ Left ex
        Right val -> pure $ Right val

-- | Stream events for real-time processing
streamEvents :: MonadIO m => EventStore -> Int -> m EventStream
streamEvents eventStore fromVersion = liftIO $ do
  streamId <- nextRandom
  currentVersion <- readTVarIO (esVersion eventStore)
  
  -- Read events from the specified version
  eventsResult <- readEventsFromVersion eventStore fromVersion
  case eventsResult of
    Left _ -> pure $ EventStream streamId [] currentVersion
    Right storedEvents -> do
      -- Convert stored events back to domain events
      let events = mapMaybe convertStoredEvent storedEvents
      pure $ EventStream streamId events currentVersion

-- | Convert stored event back to domain event
convertStoredEvent :: Types.StoredEvent -> Maybe Events.ClimateEvent
convertStoredEvent storedEvent = 
  decode . fromStrict . TE.encodeUtf8 $ Types.seEventData storedEvent

-- | Subscribe to new events
subscribeToEvents :: MonadIO m => EventStore -> (EventStream -> IO ()) -> m ()
subscribeToEvents eventStore callback = liftIO $ do
  atomically $ do
    subscribers <- readTVar (esSubscribers eventStore)
    writeTVar (esSubscribers eventStore) (callback : subscribers)

-- | Notify all subscribers of new events
notifySubscribers :: EventStore -> [Events.ClimateEvent] -> Int -> IO ()
notifySubscribers eventStore events version = do
  streamId <- nextRandom
  let eventStream = EventStream streamId events version
  subscribers <- readTVarIO (esSubscribers eventStore)
  forM_ subscribers $ \callback -> do
    -- Run callback in separate thread to avoid blocking
    _ <- Control.Concurrent.Async.async $ callback eventStream
    pure ()

-- | Save snapshot for optimization
saveSnapshot :: MonadIO m => EventStore -> UUID -> Int -> Text -> m (Either Text ())
saveSnapshot eventStore aggregateId version snapshotData = liftIO $ do
  now <- getCurrentTime
  let snapshot = Snapshot
        { snapshotId = aggregateId
        , snapshotVersion = version
        , snapshotData = snapshotData
        , snapshotTimestamp = now
        }
  
  -- In a real implementation, this would save to a snapshots table
  -- For now, we'll just return success
  pure $ Right ()

-- | Load snapshot for optimization
loadSnapshot :: MonadIO m => EventStore -> UUID -> m (Either Text (Maybe Snapshot))
loadSnapshot eventStore aggregateId = liftIO $ do
  -- In a real implementation, this would load from a snapshots table
  -- For now, we'll just return Nothing (no snapshot found)
  pure $ Right Nothing

-- Required imports that were missing
import qualified Control.Exception
import qualified Control.Concurrent.Async
