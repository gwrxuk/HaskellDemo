module ClimateMonitor.Database.Queries
  ( -- * Weather Data Queries
    insertWeatherData
  , getWeatherData
  , getWeatherDataByStation
  , getWeatherDataInTimeRange
  , getLatestWeatherData
  
  -- * Climate Events Queries
  , insertClimateEvent
  , getClimateEvents
  , getActiveClimateEvents
  , getClimateEventsByType
  , getClimateEventsByLocation
  
  -- * Weather Station Queries
  , insertWeatherStation
  , getWeatherStations
  , getActiveWeatherStations
  , getWeatherStationById
  , updateWeatherStationStatus
  
  -- * Climate Alerts Queries
  , insertClimateAlert
  , getActiveAlerts
  , getAlertsByLevel
  , deactivateAlert
  , cleanupExpiredAlerts
  
  -- * Event Store Queries
  , insertEvent
  , getEvents
  , getEventsByType
  , getEventsAfterVersion
  
  -- * Analytics Queries
  , getTemperatureTrends
  , getExtremeWeatherStats
  , getStationStatistics
  ) where

import Database.Beam
import Database.Beam.Postgres
import Database.PostgreSQL.Simple (Connection)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.UUID (UUID)

import ClimateMonitor.Database.Schema
import qualified ClimateMonitor.Types as T

-- | Insert weather data
insertWeatherData :: MonadIO m => Connection -> T.WeatherData -> m ()
insertWeatherData conn wd = liftIO $ runBeamPostgres conn $ do
  runInsert $ insert (_weatherData climateMonitorDb) $ insertValues
    [ WeatherData
        { _wdId = T.wdId wd
        , _wdStationId = T.wdStationId wd
        , _wdTimestamp = T.wdTimestamp wd
        , _wdTemperature = T.wdTemperature wd
        , _wdHumidity = T.wdHumidity wd
        , _wdPressure = T.wdPressure wd
        , _wdWindSpeed = T.wdWindSpeed wd
        , _wdWindDirection = T.wdWindDirection wd
        , _wdRainfall = T.wdRainfall wd
        , _wdVisibility = T.wdVisibility wd
        , _wdUvIndex = T.wdUvIndex wd
        }
    ]

-- | Get weather data with pagination
getWeatherData :: MonadIO m => Connection -> Int -> Int -> m [WeatherData]
getWeatherData conn offset limit = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    limit_ (fromIntegral limit) $ 
    offset_ (fromIntegral offset) $
    orderBy_ (desc_ . _wdTimestamp) $
    all_ (_weatherData climateMonitorDb)

-- | Get weather data by station
getWeatherDataByStation :: MonadIO m => Connection -> Text -> Int -> m [WeatherData]
getWeatherDataByStation conn stationId limit = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    limit_ (fromIntegral limit) $
    orderBy_ (desc_ . _wdTimestamp) $
    filter_ (\wd -> _wdStationId wd ==. val_ stationId) $
    all_ (_weatherData climateMonitorDb)

-- | Get weather data in time range
getWeatherDataInTimeRange :: MonadIO m => Connection -> UTCTime -> UTCTime -> m [WeatherData]
getWeatherDataInTimeRange conn startTime endTime = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (desc_ . _wdTimestamp) $
    filter_ (\wd -> _wdTimestamp wd >=. val_ startTime &&. _wdTimestamp wd <=. val_ endTime) $
    all_ (_weatherData climateMonitorDb)

-- | Get latest weather data for all stations
getLatestWeatherData :: MonadIO m => Connection -> m [WeatherData]
getLatestWeatherData conn = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ do
    wd <- all_ (_weatherData climateMonitorDb)
    guard_ $ not_ $ exists_ $ do
      wd' <- all_ (_weatherData climateMonitorDb)
      guard_ $ _wdStationId wd' ==. _wdStationId wd &&.
               _wdTimestamp wd' >. _wdTimestamp wd
    pure wd

-- | Insert climate event
insertClimateEvent :: MonadIO m => Connection -> T.ClimateEvent -> m ()
insertClimateEvent conn ce = liftIO $ runBeamPostgres conn $ do
  runInsert $ insert (_climateEvents climateMonitorDb) $ insertValues
    [ ClimateEvent
        { _ceId = T.ceId ce
        , _ceType = show (T.ceType ce)
        , _ceLocation = T.ceLocation ce
        , _ceLatitude = T.ceLatitude ce
        , _ceLongitude = T.ceLongitude ce
        , _ceStartTime = T.ceStartTime ce
        , _ceEndTime = T.ceEndTime ce
        , _ceIntensity = T.ceIntensity ce
        , _ceDescription = T.ceDescription ce
        , _ceAffectedArea = T.ceAffectedArea ce
        , _ceEstimatedDamage = T.ceEstimatedDamage ce
        }
    ]

-- | Get climate events with pagination
getClimateEvents :: MonadIO m => Connection -> Int -> Int -> m [ClimateEvent]
getClimateEvents conn offset limit = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    limit_ (fromIntegral limit) $ 
    offset_ (fromIntegral offset) $
    orderBy_ (desc_ . _ceStartTime) $
    all_ (_climateEvents climateMonitorDb)

-- | Get active climate events (no end time)
getActiveClimateEvents :: MonadIO m => Connection -> m [ClimateEvent]
getActiveClimateEvents conn = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (desc_ . _ceStartTime) $
    filter_ (\ce -> isNothing_ (_ceEndTime ce)) $
    all_ (_climateEvents climateMonitorDb)

-- | Get climate events by type
getClimateEventsByType :: MonadIO m => Connection -> T.ExtremeWeatherType -> m [ClimateEvent]
getClimateEventsByType conn eventType = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (desc_ . _ceStartTime) $
    filter_ (\ce -> _ceType ce ==. val_ (show eventType)) $
    all_ (_climateEvents climateMonitorDb)

-- | Get climate events by location
getClimateEventsByLocation :: MonadIO m => Connection -> Text -> m [ClimateEvent]
getClimateEventsByLocation conn location = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (desc_ . _ceStartTime) $
    filter_ (\ce -> _ceLocation ce `like_` val_ ("%" <> location <> "%")) $
    all_ (_climateEvents climateMonitorDb)

-- | Insert weather station
insertWeatherStation :: MonadIO m => Connection -> T.WeatherStation -> m ()
insertWeatherStation conn ws = liftIO $ runBeamPostgres conn $ do
  runInsert $ insert (_weatherStations climateMonitorDb) $ insertValues
    [ WeatherStation
        { _wsId = T.wsId ws
        , _wsName = T.wsName ws
        , _wsLatitude = T.wsLatitude ws
        , _wsLongitude = T.wsLongitude ws
        , _wsElevation = T.wsElevation ws
        , _wsCountry = T.wsCountry ws
        , _wsRegion = T.wsRegion ws
        , _wsActive = T.wsActive ws
        , _wsInstallationDate = T.wsInstallationDate ws
        }
    ]

-- | Get all weather stations
getWeatherStations :: MonadIO m => Connection -> m [WeatherStation]
getWeatherStations conn = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (asc_ . _wsName) $
    all_ (_weatherStations climateMonitorDb)

-- | Get active weather stations
getActiveWeatherStations :: MonadIO m => Connection -> m [WeatherStation]
getActiveWeatherStations conn = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (asc_ . _wsName) $
    filter_ (\ws -> _wsActive ws ==. val_ True) $
    all_ (_weatherStations climateMonitorDb)

-- | Get weather station by ID
getWeatherStationById :: MonadIO m => Connection -> Text -> m (Maybe WeatherStation)
getWeatherStationById conn stationId = liftIO $ runBeamPostgres conn $ do
  stations <- runSelectReturningList $ select $ 
    filter_ (\ws -> _wsId ws ==. val_ stationId) $
    all_ (_weatherStations climateMonitorDb)
  pure $ case stations of
    [station] -> Just station
    _ -> Nothing

-- | Update weather station status
updateWeatherStationStatus :: MonadIO m => Connection -> Text -> Bool -> m ()
updateWeatherStationStatus conn stationId active = liftIO $ runBeamPostgres conn $ do
  runUpdate $ update (_weatherStations climateMonitorDb)
    (\ws -> _wsActive ws <-. val_ active)
    (\ws -> _wsId ws ==. val_ stationId)

-- | Insert climate alert
insertClimateAlert :: MonadIO m => Connection -> T.ClimateAlert -> m ()
insertClimateAlert conn ca = liftIO $ runBeamPostgres conn $ do
  runInsert $ insert (_climateAlerts climateMonitorDb) $ insertValues
    [ ClimateAlert
        { _caId = T.caId ca
        , _caLevel = show (T.caLevel ca)
        , _caType = show (T.caType ca)
        , _caLocation = T.caLocation ca
        , _caMessage = T.caMessage ca
        , _caIssuedAt = T.caIssuedAt ca
        , _caValidUntil = T.caValidUntil ca
        , _caActive = T.caActive ca
        }
    ]

-- | Get active alerts
getActiveAlerts :: MonadIO m => Connection -> m [ClimateAlert]
getActiveAlerts conn = liftIO $ do
  now <- getCurrentTime
  runBeamPostgres conn $ do
    runSelectReturningList $ select $ 
      orderBy_ (desc_ . _caIssuedAt) $
      filter_ (\ca -> _caActive ca ==. val_ True &&. _caValidUntil ca >. val_ now) $
      all_ (_climateAlerts climateMonitorDb)

-- | Get alerts by level
getAlertsByLevel :: MonadIO m => Connection -> T.AlertLevel -> m [ClimateAlert]
getAlertsByLevel conn level = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (desc_ . _caIssuedAt) $
    filter_ (\ca -> _caLevel ca ==. val_ (show level) &&. _caActive ca ==. val_ True) $
    all_ (_climateAlerts climateMonitorDb)

-- | Deactivate alert
deactivateAlert :: MonadIO m => Connection -> UUID -> m ()
deactivateAlert conn alertId = liftIO $ runBeamPostgres conn $ do
  runUpdate $ update (_climateAlerts climateMonitorDb)
    (\ca -> _caActive ca <-. val_ False)
    (\ca -> _caId ca ==. val_ alertId)

-- | Cleanup expired alerts
cleanupExpiredAlerts :: MonadIO m => Connection -> m Int
cleanupExpiredAlerts conn = liftIO $ do
  now <- getCurrentTime
  runBeamPostgres conn $ do
    runUpdate $ update (_climateAlerts climateMonitorDb)
      (\ca -> _caActive ca <-. val_ False)
      (\ca -> _caValidUntil ca <. val_ now &&. _caActive ca ==. val_ True)

-- | Insert event into event store
insertEvent :: MonadIO m => Connection -> T.StoredEvent -> m ()
insertEvent conn se = liftIO $ runBeamPostgres conn $ do
  runInsert $ insert (_storedEvents climateMonitorDb) $ insertValues
    [ StoredEvent
        { _seId = let T.EventId uuid = T.emEventId (T.seMetadata se) in uuid
        , _seEventType = T.seEventType se
        , _seEventData = T.seEventData se
        , _seTimestamp = T.emTimestamp (T.seMetadata se)
        , _seVersion = T.emVersion (T.seMetadata se)
        , _seCorrelationId = T.emCorrelationId (T.seMetadata se)
        , _seCausationId = T.emCausationId (T.seMetadata se)
        }
    ]

-- | Get events from event store
getEvents :: MonadIO m => Connection -> Int -> Int -> m [StoredEvent]
getEvents conn offset limit = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    limit_ (fromIntegral limit) $ 
    offset_ (fromIntegral offset) $
    orderBy_ (asc_ . _seTimestamp) $
    all_ (_storedEvents climateMonitorDb)

-- | Get events by type
getEventsByType :: MonadIO m => Connection -> Text -> m [StoredEvent]
getEventsByType conn eventType = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (asc_ . _seTimestamp) $
    filter_ (\se -> _seEventType se ==. val_ eventType) $
    all_ (_storedEvents climateMonitorDb)

-- | Get events after a specific version
getEventsAfterVersion :: MonadIO m => Connection -> Int -> m [StoredEvent]
getEventsAfterVersion conn version = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ 
    orderBy_ (asc_ . _seTimestamp) $
    filter_ (\se -> _seVersion se >. val_ version) $
    all_ (_storedEvents climateMonitorDb)

-- | Get temperature trends for analytics
getTemperatureTrends :: MonadIO m => Connection -> UTCTime -> UTCTime -> m [(UTCTime, Scientific)]
getTemperatureTrends conn startTime endTime = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ do
    wd <- all_ (_weatherData climateMonitorDb)
    guard_ $ _wdTimestamp wd >=. val_ startTime &&. _wdTimestamp wd <=. val_ endTime
    pure (_wdTimestamp wd, _wdTemperature wd)

-- | Get extreme weather statistics
getExtremeWeatherStats :: MonadIO m => Connection -> UTCTime -> UTCTime -> m [(Text, Int)]
getExtremeWeatherStats conn startTime endTime = liftIO $ runBeamPostgres conn $ do
  runSelectReturningList $ select $ do
    ce <- all_ (_climateEvents climateMonitorDb)
    guard_ $ _ceStartTime ce >=. val_ startTime &&. _ceStartTime ce <=. val_ endTime
    pure (_ceType ce, 1) -- This would need proper aggregation in a real implementation

-- | Get weather station statistics
getStationStatistics :: MonadIO m => Connection -> Text -> UTCTime -> UTCTime -> m (Maybe (Scientific, Scientific, Scientific))
getStationStatistics conn stationId startTime endTime = liftIO $ runBeamPostgres conn $ do
  results <- runSelectReturningList $ select $ do
    wd <- all_ (_weatherData climateMonitorDb)
    guard_ $ _wdStationId wd ==. val_ stationId &&.
             _wdTimestamp wd >=. val_ startTime &&.
             _wdTimestamp wd <=. val_ endTime
    pure (_wdTemperature wd, _wdHumidity wd, _wdPressure wd)
  
  case results of
    [] -> pure Nothing
    temps -> do
      let (temperatures, humidities, pressures) = unzip3 temps
          avgTemp = sum temperatures / fromIntegral (length temperatures)
          avgHumidity = sum humidities / fromIntegral (length humidities)
          avgPressure = sum pressures / fromIntegral (length pressures)
      pure $ Just (avgTemp, avgHumidity, avgPressure)
