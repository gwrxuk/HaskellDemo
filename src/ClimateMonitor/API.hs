{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module ClimateMonitor.API
  ( -- * API Definition
    ClimateAPI
  , climateAPI
  
  -- * API Handlers
  , server
  , ClimateServer
  
  -- * Individual Endpoints
  , WeatherDataAPI
  , ClimateEventsAPI
  , WeatherStationsAPI
  , AlertsAPI
  , AnalyticsAPI
  , HealthAPI
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Proxy (Proxy(..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Database.PostgreSQL.Simple (Connection)
import Servant

import qualified ClimateMonitor.Types as T
import qualified ClimateMonitor.Database.Queries as Q
import qualified ClimateMonitor.CQRS.Commands as Cmd
import qualified ClimateMonitor.CQRS.EventStore as ES

-- | Weather Data API endpoints
type WeatherDataAPI = 
  "weather" :> (
    -- Get weather data with pagination and filters
    QueryParam "station" Text :>
    QueryParam "start" UTCTime :>
    QueryParam "end" UTCTime :>
    QueryParam "limit" Int :>
    QueryParam "offset" Int :>
    Get '[JSON] T.WeatherDataResponse
    
    :<|> -- Post new weather data
    ReqBody '[JSON] T.WeatherData :>
    Post '[JSON] NoContent
    
    :<|> -- Get latest weather data for all stations
    "latest" :> Get '[JSON] [T.WeatherData]
    
    :<|> -- Get weather data by station
    Capture "stationId" Text :>
    QueryParam "limit" Int :>
    Get '[JSON] [T.WeatherData]
  )

-- | Climate Events API endpoints
type ClimateEventsAPI = 
  "events" :> (
    -- Get climate events with pagination
    QueryParam "limit" Int :>
    QueryParam "offset" Int :>
    Get '[JSON] [T.ClimateEvent]
    
    :<|> -- Get active climate events
    "active" :> Get '[JSON] [T.ClimateEvent]
    
    :<|> -- Get events by type
    "type" :> Capture "eventType" T.ExtremeWeatherType :>
    Get '[JSON] [T.ClimateEvent]
    
    :<|> -- Get events by location
    "location" :> Capture "location" Text :>
    Get '[JSON] [T.ClimateEvent]
    
    :<|> -- Create new climate event
    ReqBody '[JSON] T.ClimateEvent :>
    Post '[JSON] NoContent
  )

-- | Weather Stations API endpoints
type WeatherStationsAPI = 
  "stations" :> (
    -- Get all weather stations
    Get '[JSON] [T.WeatherStation]
    
    :<|> -- Get active weather stations
    "active" :> Get '[JSON] [T.WeatherStation]
    
    :<|> -- Get station by ID
    Capture "stationId" Text :>
    Get '[JSON] (Maybe T.WeatherStation)
    
    :<|> -- Register new station
    ReqBody '[JSON] T.WeatherStation :>
    Post '[JSON] NoContent
    
    :<|> -- Update station status
    Capture "stationId" Text :>
    "status" :>
    ReqBody '[JSON] Bool :>
    Put '[JSON] NoContent
  )

-- | Alerts API endpoints
type AlertsAPI = 
  "alerts" :> (
    -- Get active alerts
    Get '[JSON] T.AlertsResponse
    
    :<|> -- Get alerts by level
    "level" :> Capture "level" T.AlertLevel :>
    Get '[JSON] [T.ClimateAlert]
    
    :<|> -- Issue new alert
    ReqBody '[JSON] T.ClimateAlert :>
    Post '[JSON] NoContent
    
    :<|> -- Deactivate alert
    Capture "alertId" UUID :>
    Delete '[JSON] NoContent
  )

-- | Analytics API endpoints
type AnalyticsAPI = 
  "analytics" :> (
    -- Temperature trends
    "temperature-trends" :>
    QueryParam "start" UTCTime :>
    QueryParam "end" UTCTime :>
    Get '[JSON] [(UTCTime, Double)]
    
    :<|> -- Extreme weather statistics
    "extreme-weather" :>
    QueryParam "start" UTCTime :>
    QueryParam "end" UTCTime :>
    Get '[JSON] [(Text, Int)]
    
    :<|> -- Station statistics
    "station" :> Capture "stationId" Text :>
    "stats" :>
    QueryParam "start" UTCTime :>
    QueryParam "end" UTCTime :>
    Get '[JSON] (Maybe (Double, Double, Double))
  )

-- | Health check API
type HealthAPI = 
  "health" :> Get '[JSON] Text

-- | Complete Climate Monitoring API
type ClimateAPI = 
  "api" :> "v1" :> (
    WeatherDataAPI
    :<|> ClimateEventsAPI
    :<|> WeatherStationsAPI
    :<|> AlertsAPI
    :<|> AnalyticsAPI
    :<|> HealthAPI
  )

-- | API Proxy
climateAPI :: Proxy ClimateAPI
climateAPI = Proxy

-- | Server type
type ClimateServer = Connection -> ES.EventStore -> Server ClimateAPI

-- | Main server implementation
server :: ClimateServer
server conn eventStore = 
  weatherDataServer conn eventStore
  :<|> climateEventsServer conn eventStore
  :<|> weatherStationsServer conn eventStore
  :<|> alertsServer conn eventStore
  :<|> analyticsServer conn
  :<|> healthServer

-- | Weather Data server implementation
weatherDataServer :: Connection -> ES.EventStore -> Server WeatherDataAPI
weatherDataServer conn eventStore = 
  getWeatherDataHandler conn
  :<|> postWeatherDataHandler conn eventStore
  :<|> getLatestWeatherDataHandler conn
  :<|> getWeatherDataByStationHandler conn

-- | Get weather data with filters
getWeatherDataHandler :: Connection 
                      -> Maybe Text 
                      -> Maybe UTCTime 
                      -> Maybe UTCTime 
                      -> Maybe Int 
                      -> Maybe Int 
                      -> Handler T.WeatherDataResponse
getWeatherDataHandler conn maybeStation maybeStart maybeEnd maybeLimit maybeOffset = do
  let limit = maybe 50 id maybeLimit
      offset = maybe 0 id maybeOffset
  
  weatherData <- case (maybeStation, maybeStart, maybeEnd) of
    (Just station, _, _) -> liftIO $ Q.getWeatherDataByStation conn station limit
    (_, Just start, Just end) -> liftIO $ Q.getWeatherDataInTimeRange conn start end
    _ -> liftIO $ Q.getWeatherData conn offset limit
  
  -- Convert from database types to API types
  let apiWeatherData = map convertWeatherData weatherData
      total = length apiWeatherData
      page = offset `div` limit + 1
  
  pure $ T.WeatherDataResponse
    { T.wdrData = apiWeatherData
    , T.wdrTotal = total
    , T.wdrPage = page
    , T.wdrPerPage = limit
    }

-- | Post new weather data
postWeatherDataHandler :: Connection -> ES.EventStore -> T.WeatherData -> Handler NoContent
postWeatherDataHandler conn eventStore weatherData = do
  -- Use CQRS command to handle the weather data
  let cmd = Cmd.RecordWeatherData $ Cmd.RecordWeatherDataCmd
        { Cmd.rwdcStationId = T.wdStationId weatherData
        , Cmd.rwdcTemperature = T.wdTemperature weatherData
        , Cmd.rwdcHumidity = T.wdHumidity weatherData
        , Cmd.rwdcPressure = T.wdPressure weatherData
        , Cmd.rwdcWindSpeed = T.wdWindSpeed weatherData
        , Cmd.rwdcWindDirection = T.wdWindDirection weatherData
        , Cmd.rwdcRainfall = T.wdRainfall weatherData
        , Cmd.rwdcVisibility = T.wdVisibility weatherData
        , Cmd.rwdcUvIndex = T.wdUvIndex weatherData
        }
  
  result <- liftIO $ Cmd.handleCommand conn cmd
  case result of
    Cmd.CommandSuccess events -> do
      -- Append events to event store
      _ <- liftIO $ ES.appendEvents eventStore events
      pure NoContent
    Cmd.CommandFailure err -> 
      throwError $ err500 { errBody = "Command failed: " <> show err }

-- | Get latest weather data
getLatestWeatherDataHandler :: Connection -> Handler [T.WeatherData]
getLatestWeatherDataHandler conn = do
  weatherData <- liftIO $ Q.getLatestWeatherData conn
  pure $ map convertWeatherData weatherData

-- | Get weather data by station
getWeatherDataByStationHandler :: Connection -> Text -> Maybe Int -> Handler [T.WeatherData]
getWeatherDataByStationHandler conn stationId maybeLimit = do
  let limit = maybe 100 id maybeLimit
  weatherData <- liftIO $ Q.getWeatherDataByStation conn stationId limit
  pure $ map convertWeatherData weatherData

-- | Climate Events server implementation
climateEventsServer :: Connection -> ES.EventStore -> Server ClimateEventsAPI
climateEventsServer conn _eventStore = 
  getClimateEventsHandler conn
  :<|> getActiveClimateEventsHandler conn
  :<|> getClimateEventsByTypeHandler conn
  :<|> getClimateEventsByLocationHandler conn
  :<|> postClimateEventHandler conn

-- | Get climate events
getClimateEventsHandler :: Connection -> Maybe Int -> Maybe Int -> Handler [T.ClimateEvent]
getClimateEventsHandler conn maybeLimit maybeOffset = do
  let limit = maybe 50 id maybeLimit
      offset = maybe 0 id maybeOffset
  events <- liftIO $ Q.getClimateEvents conn offset limit
  pure $ map convertClimateEvent events

-- | Get active climate events
getActiveClimateEventsHandler :: Connection -> Handler [T.ClimateEvent]
getActiveClimateEventsHandler conn = do
  events <- liftIO $ Q.getActiveClimateEvents conn
  pure $ map convertClimateEvent events

-- | Get climate events by type
getClimateEventsByTypeHandler :: Connection -> T.ExtremeWeatherType -> Handler [T.ClimateEvent]
getClimateEventsByTypeHandler conn eventType = do
  events <- liftIO $ Q.getClimateEventsByType conn eventType
  pure $ map convertClimateEvent events

-- | Get climate events by location
getClimateEventsByLocationHandler :: Connection -> Text -> Handler [T.ClimateEvent]
getClimateEventsByLocationHandler conn location = do
  events <- liftIO $ Q.getClimateEventsByLocation conn location
  pure $ map convertClimateEvent events

-- | Post new climate event
postClimateEventHandler :: Connection -> T.ClimateEvent -> Handler NoContent
postClimateEventHandler conn climateEvent = do
  liftIO $ Q.insertClimateEvent conn climateEvent
  pure NoContent

-- | Weather Stations server implementation
weatherStationsServer :: Connection -> ES.EventStore -> Server WeatherStationsAPI
weatherStationsServer conn eventStore = 
  getWeatherStationsHandler conn
  :<|> getActiveWeatherStationsHandler conn
  :<|> getWeatherStationByIdHandler conn
  :<|> postWeatherStationHandler conn eventStore
  :<|> putWeatherStationStatusHandler conn eventStore

-- | Get all weather stations
getWeatherStationsHandler :: Connection -> Handler [T.WeatherStation]
getWeatherStationsHandler conn = do
  stations <- liftIO $ Q.getWeatherStations conn
  pure $ map convertWeatherStation stations

-- | Get active weather stations
getActiveWeatherStationsHandler :: Connection -> Handler [T.WeatherStation]
getActiveWeatherStationsHandler conn = do
  stations <- liftIO $ Q.getActiveWeatherStations conn
  pure $ map convertWeatherStation stations

-- | Get weather station by ID
getWeatherStationByIdHandler :: Connection -> Text -> Handler (Maybe T.WeatherStation)
getWeatherStationByIdHandler conn stationId = do
  maybeStation <- liftIO $ Q.getWeatherStationById conn stationId
  pure $ fmap convertWeatherStation maybeStation

-- | Register new weather station
postWeatherStationHandler :: Connection -> ES.EventStore -> T.WeatherStation -> Handler NoContent
postWeatherStationHandler conn eventStore station = do
  let cmd = Cmd.RegisterStation $ Cmd.RegisterStationCmd
        { Cmd.rscId = T.wsId station
        , Cmd.rscName = T.wsName station
        , Cmd.rscLatitude = T.wsLatitude station
        , Cmd.rscLongitude = T.wsLongitude station
        , Cmd.rscElevation = T.wsElevation station
        , Cmd.rscCountry = T.wsCountry station
        , Cmd.rscRegion = T.wsRegion station
        }
  
  result <- liftIO $ Cmd.handleCommand conn cmd
  case result of
    Cmd.CommandSuccess events -> do
      _ <- liftIO $ ES.appendEvents eventStore events
      pure NoContent
    Cmd.CommandFailure err -> 
      throwError $ err500 { errBody = "Command failed: " <> show err }

-- | Update weather station status
putWeatherStationStatusHandler :: Connection -> ES.EventStore -> Text -> Bool -> Handler NoContent
putWeatherStationStatusHandler conn eventStore stationId active = do
  let cmd = Cmd.UpdateStationStatus $ Cmd.UpdateStationStatusCmd
        { Cmd.usscStationId = stationId
        , Cmd.usscActive = active
        }
  
  result <- liftIO $ Cmd.handleCommand conn cmd
  case result of
    Cmd.CommandSuccess events -> do
      _ <- liftIO $ ES.appendEvents eventStore events
      pure NoContent
    Cmd.CommandFailure err -> 
      throwError $ err500 { errBody = "Command failed: " <> show err }

-- | Alerts server implementation
alertsServer :: Connection -> ES.EventStore -> Server AlertsAPI
alertsServer conn eventStore = 
  getActiveAlertsHandler conn
  :<|> getAlertsByLevelHandler conn
  :<|> postAlertHandler conn eventStore
  :<|> deleteAlertHandler conn eventStore

-- | Get active alerts
getActiveAlertsHandler :: Connection -> Handler T.AlertsResponse
getActiveAlertsHandler conn = do
  alerts <- liftIO $ Q.getActiveAlerts conn
  let apiAlerts = map convertClimateAlert alerts
      activeCount = length apiAlerts
  pure $ T.AlertsResponse
    { T.arAlerts = apiAlerts
    , T.arActiveCount = activeCount
    }

-- | Get alerts by level
getAlertsByLevelHandler :: Connection -> T.AlertLevel -> Handler [T.ClimateAlert]
getAlertsByLevelHandler conn level = do
  alerts <- liftIO $ Q.getAlertsByLevel conn level
  pure $ map convertClimateAlert alerts

-- | Issue new alert
postAlertHandler :: Connection -> ES.EventStore -> T.ClimateAlert -> Handler NoContent
postAlertHandler conn eventStore alert = do
  liftIO $ Q.insertClimateAlert conn alert
  pure NoContent

-- | Deactivate alert
deleteAlertHandler :: Connection -> ES.EventStore -> UUID -> Handler NoContent
deleteAlertHandler conn eventStore alertId = do
  let cmd = Cmd.DeactivateAlert $ Cmd.DeactivateAlertCmd
        { Cmd.dacAlertId = alertId
        }
  
  result <- liftIO $ Cmd.handleCommand conn cmd
  case result of
    Cmd.CommandSuccess events -> do
      _ <- liftIO $ ES.appendEvents eventStore events
      pure NoContent
    Cmd.CommandFailure err -> 
      throwError $ err500 { errBody = "Command failed: " <> show err }

-- | Analytics server implementation
analyticsServer :: Connection -> Server AnalyticsAPI
analyticsServer conn = 
  getTemperatureTrendsHandler conn
  :<|> getExtremeWeatherStatsHandler conn
  :<|> getStationStatsHandler conn

-- | Get temperature trends
getTemperatureTrendsHandler :: Connection -> Maybe UTCTime -> Maybe UTCTime -> Handler [(UTCTime, Double)]
getTemperatureTrendsHandler conn maybeStart maybeEnd = do
  case (maybeStart, maybeEnd) of
    (Just start, Just end) -> do
      trends <- liftIO $ Q.getTemperatureTrends conn start end
      pure $ map (\(time, temp) -> (time, fromRational . toRational $ temp)) trends
    _ -> throwError $ err400 { errBody = "Start and end time required" }

-- | Get extreme weather statistics
getExtremeWeatherStatsHandler :: Connection -> Maybe UTCTime -> Maybe UTCTime -> Handler [(Text, Int)]
getExtremeWeatherStatsHandler conn maybeStart maybeEnd = do
  case (maybeStart, maybeEnd) of
    (Just start, Just end) -> liftIO $ Q.getExtremeWeatherStats conn start end
    _ -> throwError $ err400 { errBody = "Start and end time required" }

-- | Get station statistics
getStationStatsHandler :: Connection -> Text -> Maybe UTCTime -> Maybe UTCTime -> Handler (Maybe (Double, Double, Double))
getStationStatsHandler conn stationId maybeStart maybeEnd = do
  case (maybeStart, maybeEnd) of
    (Just start, Just end) -> do
      maybeStats <- liftIO $ Q.getStationStatistics conn stationId start end
      pure $ fmap (\(t, h, p) -> (fromRational . toRational $ t, fromRational . toRational $ h, fromRational . toRational $ p)) maybeStats
    _ -> throwError $ err400 { errBody = "Start and end time required" }

-- | Health check handler
healthServer :: Handler Text
healthServer = pure "Climate Monitor API is healthy"

-- | Convert database weather data to API type
convertWeatherData :: Q.WeatherData -> T.WeatherData
convertWeatherData wd = T.WeatherData
  { T.wdId = Q._wdId wd
  , T.wdStationId = Q._wdStationId wd
  , T.wdTimestamp = Q._wdTimestamp wd
  , T.wdTemperature = Q._wdTemperature wd
  , T.wdHumidity = Q._wdHumidity wd
  , T.wdPressure = Q._wdPressure wd
  , T.wdWindSpeed = Q._wdWindSpeed wd
  , T.wdWindDirection = Q._wdWindDirection wd
  , T.wdRainfall = Q._wdRainfall wd
  , T.wdVisibility = Q._wdVisibility wd
  , T.wdUvIndex = Q._wdUvIndex wd
  }

-- | Convert database climate event to API type
convertClimateEvent :: Q.ClimateEvent -> T.ClimateEvent
convertClimateEvent ce = T.ClimateEvent
  { T.ceId = Q._ceId ce
  , T.ceType = read (Q._ceType ce)  -- This assumes valid enum values in DB
  , T.ceLocation = Q._ceLocation ce
  , T.ceLatitude = Q._ceLatitude ce
  , T.ceLongitude = Q._ceLongitude ce
  , T.ceStartTime = Q._ceStartTime ce
  , T.ceEndTime = Q._ceEndTime ce
  , T.ceIntensity = Q._ceIntensity ce
  , T.ceDescription = Q._ceDescription ce
  , T.ceAffectedArea = Q._ceAffectedArea ce
  , T.ceEstimatedDamage = Q._ceEstimatedDamage ce
  }

-- | Convert database weather station to API type
convertWeatherStation :: Q.WeatherStation -> T.WeatherStation
convertWeatherStation ws = T.WeatherStation
  { T.wsId = Q._wsId ws
  , T.wsName = Q._wsName ws
  , T.wsLatitude = Q._wsLatitude ws
  , T.wsLongitude = Q._wsLongitude ws
  , T.wsElevation = Q._wsElevation ws
  , T.wsCountry = Q._wsCountry ws
  , T.wsRegion = Q._wsRegion ws
  , T.wsActive = Q._wsActive ws
  , T.wsInstallationDate = Q._wsInstallationDate ws
  }

-- | Convert database climate alert to API type
convertClimateAlert :: Q.ClimateAlert -> T.ClimateAlert
convertClimateAlert ca = T.ClimateAlert
  { T.caId = Q._caId ca
  , T.caLevel = read (Q._caLevel ca)  -- This assumes valid enum values in DB
  , T.caType = read (Q._caType ca)
  , T.caLocation = Q._caLocation ca
  , T.caMessage = Q._caMessage ca
  , T.caIssuedAt = Q._caIssuedAt ca
  , T.caValidUntil = Q._caValidUntil ca
  , T.caActive = Q._caActive ca
  }
