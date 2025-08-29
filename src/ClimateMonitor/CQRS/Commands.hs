module ClimateMonitor.CQRS.Commands
  ( -- * Command Types
    ClimateCommand (..)
  , RecordWeatherDataCmd (..)
  , RegisterStationCmd (..)
  , IssueAlertCmd (..)
  , DeactivateAlertCmd (..)
  , UpdateStationStatusCmd (..)
  
  -- * Command Handlers
  , CommandHandler
  , handleCommand
  , validateCommand
  
  -- * Command Results
  , CommandResult (..)
  , CommandError (..)
  ) where

import Control.Monad (when, unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime, addUTCTime)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Database.PostgreSQL.Simple (Connection)

import qualified ClimateMonitor.Types as Types
import qualified ClimateMonitor.CQRS.Events as Events
import qualified ClimateMonitor.Database.Queries as Q

-- | Command types for the climate monitoring system
data ClimateCommand
  = RecordWeatherData RecordWeatherDataCmd
  | RegisterStation RegisterStationCmd
  | IssueAlert IssueAlertCmd
  | DeactivateAlert DeactivateAlertCmd
  | UpdateStationStatus UpdateStationStatusCmd
  deriving (Eq, Show)

-- | Record weather data command
data RecordWeatherDataCmd = RecordWeatherDataCmd
  { rwdcStationId :: Text
  , rwdcTemperature :: Scientific
  , rwdcHumidity :: Scientific
  , rwdcPressure :: Scientific
  , rwdcWindSpeed :: Scientific
  , rwdcWindDirection :: Scientific
  , rwdcRainfall :: Scientific
  , rwdcVisibility :: Scientific
  , rwdcUvIndex :: Maybe Scientific
  } deriving (Eq, Show)

-- | Register weather station command
data RegisterStationCmd = RegisterStationCmd
  { rscId :: Text
  , rscName :: Text
  , rscLatitude :: Scientific
  , rscLongitude :: Scientific
  , rscElevation :: Scientific
  , rscCountry :: Text
  , rscRegion :: Text
  } deriving (Eq, Show)

-- | Issue alert command
data IssueAlertCmd = IssueAlertCmd
  { iacLevel :: Types.AlertLevel
  , iacType :: Types.ExtremeWeatherType
  , iacLocation :: Text
  , iacMessage :: Text
  , iacValidHours :: Int  -- Hours from now
  } deriving (Eq, Show)

-- | Deactivate alert command
data DeactivateAlertCmd = DeactivateAlertCmd
  { dacAlertId :: UUID
  } deriving (Eq, Show)

-- | Update station status command
data UpdateStationStatusCmd = UpdateStationStatusCmd
  { usscStationId :: Text
  , usscActive :: Bool
  } deriving (Eq, Show)

-- | Command execution results
data CommandResult
  = CommandSuccess [Events.ClimateEvent]
  | CommandFailure CommandError
  deriving (Eq, Show)

-- | Command validation and execution errors
data CommandError
  = ValidationError Text
  | StationNotFound Text
  | AlertNotFound UUID
  | DatabaseError Text
  | ExternalServiceError Text
  deriving (Eq, Show)

-- | Command handler type
type CommandHandler m = Connection -> ClimateCommand -> m CommandResult

-- | Main command handler
handleCommand :: MonadIO m => CommandHandler m
handleCommand conn cmd = do
  validationResult <- validateCommand conn cmd
  case validationResult of
    Left err -> pure $ CommandFailure err
    Right _ -> executeCommand conn cmd

-- | Validate command before execution
validateCommand :: MonadIO m => Connection -> ClimateCommand -> m (Either CommandError ())
validateCommand conn = \case
  RecordWeatherData rwdCmd -> validateRecordWeatherData conn rwdCmd
  RegisterStation rsCmd -> validateRegisterStation rsCmd
  IssueAlert iaCmd -> validateIssueAlert iaCmd
  DeactivateAlert daCmd -> validateDeactivateAlert conn daCmd
  UpdateStationStatus ussCmd -> validateUpdateStationStatus conn ussCmd

-- | Execute validated command
executeCommand :: MonadIO m => Connection -> ClimateCommand -> m CommandResult
executeCommand conn = \case
  RecordWeatherData rwdCmd -> executeRecordWeatherData conn rwdCmd
  RegisterStation rsCmd -> executeRegisterStation conn rsCmd
  IssueAlert iaCmd -> executeIssueAlert conn iaCmd
  DeactivateAlert daCmd -> executeDeactivateAlert conn daCmd
  UpdateStationStatus ussCmd -> executeUpdateStationStatus conn ussCmd

-- | Validate record weather data command
validateRecordWeatherData :: MonadIO m => Connection -> RecordWeatherDataCmd -> m (Either CommandError ())
validateRecordWeatherData conn cmd = do
  -- Check if station exists and is active
  maybeStation <- Q.getWeatherStationById conn (rwdcStationId cmd)
  case maybeStation of
    Nothing -> pure $ Left $ StationNotFound (rwdcStationId cmd)
    Just station -> 
      if Types.wsActive station
        then validateWeatherDataValues cmd
        else pure $ Left $ ValidationError "Station is not active"

-- | Validate weather data values
validateWeatherDataValues :: Monad m => RecordWeatherDataCmd -> m (Either CommandError ())
validateWeatherDataValues cmd = pure $
  case () of
    _ | rwdcTemperature cmd < -100 || rwdcTemperature cmd > 100 ->
        Left $ ValidationError "Temperature out of range (-100°C to 100°C)"
    _ | rwdcHumidity cmd < 0 || rwdcHumidity cmd > 100 ->
        Left $ ValidationError "Humidity out of range (0% to 100%)"
    _ | rwdcPressure cmd < 0 ->
        Left $ ValidationError "Pressure cannot be negative"
    _ | rwdcWindSpeed cmd < 0 ->
        Left $ ValidationError "Wind speed cannot be negative"
    _ | rwdcWindDirection cmd < 0 || rwdcWindDirection cmd >= 360 ->
        Left $ ValidationError "Wind direction out of range (0° to 359°)"
    _ | rwdcRainfall cmd < 0 ->
        Left $ ValidationError "Rainfall cannot be negative"
    _ | rwdcVisibility cmd < 0 ->
        Left $ ValidationError "Visibility cannot be negative"
    _ -> Right ()

-- | Validate register station command
validateRegisterStation :: Monad m => RegisterStationCmd -> m (Either CommandError ())
validateRegisterStation cmd = pure $
  case () of
    _ | T.null (rscId cmd) ->
        Left $ ValidationError "Station ID cannot be empty"
    _ | T.null (rscName cmd) ->
        Left $ ValidationError "Station name cannot be empty"
    _ | rscLatitude cmd < -90 || rscLatitude cmd > 90 ->
        Left $ ValidationError "Latitude out of range (-90° to 90°)"
    _ | rscLongitude cmd < -180 || rscLongitude cmd > 180 ->
        Left $ ValidationError "Longitude out of range (-180° to 180°)"
    _ | T.null (rscCountry cmd) ->
        Left $ ValidationError "Country cannot be empty"
    _ -> Right ()

-- | Validate issue alert command
validateIssueAlert :: Monad m => IssueAlertCmd -> m (Either CommandError ())
validateIssueAlert cmd = pure $
  case () of
    _ | T.null (iacLocation cmd) ->
        Left $ ValidationError "Alert location cannot be empty"
    _ | T.null (iacMessage cmd) ->
        Left $ ValidationError "Alert message cannot be empty"
    _ | iacValidHours cmd <= 0 ->
        Left $ ValidationError "Alert validity must be positive"
    _ -> Right ()

-- | Validate deactivate alert command
validateDeactivateAlert :: MonadIO m => Connection -> DeactivateAlertCmd -> m (Either CommandError ())
validateDeactivateAlert conn cmd = do
  alerts <- Q.getActiveAlerts conn
  let alertExists = any (\alert -> Types.caId alert == dacAlertId cmd) alerts
  pure $ if alertExists
    then Right ()
    else Left $ AlertNotFound (dacAlertId cmd)

-- | Validate update station status command
validateUpdateStationStatus :: MonadIO m => Connection -> UpdateStationStatusCmd -> m (Either CommandError ())
validateUpdateStationStatus conn cmd = do
  maybeStation <- Q.getWeatherStationById conn (usscStationId cmd)
  pure $ case maybeStation of
    Nothing -> Left $ StationNotFound (usscStationId cmd)
    Just _ -> Right ()

-- | Execute record weather data command
executeRecordWeatherData :: MonadIO m => Connection -> RecordWeatherDataCmd -> m CommandResult
executeRecordWeatherData conn cmd = do
  now <- liftIO getCurrentTime
  weatherId <- liftIO nextRandom
  
  let weatherData = Types.WeatherData
        { Types.wdId = weatherId
        , Types.wdStationId = rwdcStationId cmd
        , Types.wdTimestamp = now
        , Types.wdTemperature = rwdcTemperature cmd
        , Types.wdHumidity = rwdcHumidity cmd
        , Types.wdPressure = rwdcPressure cmd
        , Types.wdWindSpeed = rwdcWindSpeed cmd
        , Types.wdWindDirection = rwdcWindDirection cmd
        , Types.wdRainfall = rwdcRainfall cmd
        , Types.wdVisibility = rwdcVisibility cmd
        , Types.wdUvIndex = rwdcUvIndex cmd
        }
  
  Q.insertWeatherData conn weatherData
  
  let event = Events.WeatherDataReceived $ Events.WeatherDataEvent
        { Events.wdeStationId = rwdcStationId cmd
        , Events.wdeTimestamp = now
        , Events.wdeTemperature = rwdcTemperature cmd
        , Events.wdeHumidity = rwdcHumidity cmd
        , Events.wdePressure = rwdcPressure cmd
        , Events.wdeWindSpeed = rwdcWindSpeed cmd
        , Events.wdeWindDirection = rwdcWindDirection cmd
        , Events.wdeRainfall = rwdcRainfall cmd
        , Events.wdeVisibility = rwdcVisibility cmd
        , Events.wdeUvIndex = rwdcUvIndex cmd
        }
  
  -- Check for extreme weather conditions and generate additional events
  extremeEvents <- checkExtremeWeather weatherData
  
  pure $ CommandSuccess (event : extremeEvents)

-- | Execute register station command
executeRegisterStation :: MonadIO m => Connection -> RegisterStationCmd -> m CommandResult
executeRegisterStation conn cmd = do
  now <- liftIO getCurrentTime
  
  let station = Types.WeatherStation
        { Types.wsId = rscId cmd
        , Types.wsName = rscName cmd
        , Types.wsLatitude = rscLatitude cmd
        , Types.wsLongitude = rscLongitude cmd
        , Types.wsElevation = rscElevation cmd
        , Types.wsCountry = rscCountry cmd
        , Types.wsRegion = rscRegion cmd
        , Types.wsActive = True
        , Types.wsInstallationDate = now
        }
  
  Q.insertWeatherStation conn station
  
  let event = Events.StationRegistered $ Events.StationEvent
        { Events.seId = rscId cmd
        , Events.seName = rscName cmd
        , Events.seLatitude = rscLatitude cmd
        , Events.seLongitude = rscLongitude cmd
        , Events.seElevation = rscElevation cmd
        , Events.seCountry = rscCountry cmd
        , Events.seRegion = rscRegion cmd
        }
  
  pure $ CommandSuccess [event]

-- | Execute issue alert command
executeIssueAlert :: MonadIO m => Connection -> IssueAlertCmd -> m CommandResult
executeIssueAlert conn cmd = do
  now <- liftIO getCurrentTime
  alertId <- liftIO nextRandom
  let validUntil = addUTCTime (fromIntegral (iacValidHours cmd * 3600)) now
  
  let alert = Types.ClimateAlert
        { Types.caId = alertId
        , Types.caLevel = iacLevel cmd
        , Types.caType = iacType cmd
        , Types.caLocation = iacLocation cmd
        , Types.caMessage = iacMessage cmd
        , Types.caIssuedAt = now
        , Types.caValidUntil = validUntil
        , Types.caActive = True
        }
  
  Q.insertClimateAlert conn alert
  
  let event = Events.AlertIssued $ Events.AlertEvent
        { Events.aeLevel = iacLevel cmd
        , Events.aeType = iacType cmd
        , Events.aeLocation = iacLocation cmd
        , Events.aeMessage = iacMessage cmd
        , Events.aeValidUntil = validUntil
        }
  
  pure $ CommandSuccess [event]

-- | Execute deactivate alert command
executeDeactivateAlert :: MonadIO m => Connection -> DeactivateAlertCmd -> m CommandResult
executeDeactivateAlert conn cmd = do
  Q.deactivateAlert conn (dacAlertId cmd)
  let event = Events.AlertDeactivated (dacAlertId cmd)
  pure $ CommandSuccess [event]

-- | Execute update station status command
executeUpdateStationStatus :: MonadIO m => Connection -> UpdateStationStatusCmd -> m CommandResult
executeUpdateStationStatus conn cmd = do
  Q.updateWeatherStationStatus conn (usscStationId cmd) (usscActive cmd)
  let event = Events.StationStatusChanged (usscStationId cmd) (usscActive cmd)
  pure $ CommandSuccess [event]

-- | Check for extreme weather conditions
checkExtremeWeather :: MonadIO m => Types.WeatherData -> m [Events.ClimateEvent]
checkExtremeWeather wd = do
  let temp = Types.wdTemperature wd
      windSpeed = Types.wdWindSpeed wd
      rainfall = Types.wdRainfall wd
  
  extremeEvents <- liftIO $ do
    events <- sequence $ concat
      [ if temp > 40 then [createHeatwaveEvent wd] else []
      , if temp < -20 then [createBlizzardEvent wd] else []
      , if windSpeed > 32 then [createHurricaneEvent wd] else []  -- 32 m/s ≈ 115 km/h
      , if rainfall > 50 then [createFloodEvent wd] else []  -- 50mm in one reading
      ]
    pure events
  
  pure $ map Events.ExtremeWeatherDetected extremeEvents

-- | Create heatwave event
createHeatwaveEvent :: Types.WeatherData -> IO Types.ClimateEvent
createHeatwaveEvent wd = do
  eventId <- nextRandom
  pure $ Types.ClimateEvent
    { Types.ceId = eventId
    , Types.ceType = Types.Heatwave
    , Types.ceLocation = Types.wdStationId wd
    , Types.ceLatitude = 0  -- Would need station coordinates
    , Types.ceLongitude = 0
    , Types.ceStartTime = Types.wdTimestamp wd
    , Types.ceEndTime = Nothing
    , Types.ceIntensity = min 10 (Types.wdTemperature wd / 5)  -- Rough intensity calculation
    , Types.ceDescription = "Extreme high temperature detected"
    , Types.ceAffectedArea = 100  -- km²
    , Types.ceEstimatedDamage = Nothing
    }

-- | Create blizzard event
createBlizzardEvent :: Types.WeatherData -> IO Types.ClimateEvent
createBlizzardEvent wd = do
  eventId <- nextRandom
  pure $ Types.ClimateEvent
    { Types.ceId = eventId
    , Types.ceType = Types.Blizzard
    , Types.ceLocation = Types.wdStationId wd
    , Types.ceLatitude = 0
    , Types.ceLongitude = 0
    , Types.ceStartTime = Types.wdTimestamp wd
    , Types.ceEndTime = Nothing
    , Types.ceIntensity = min 10 (abs (Types.wdTemperature wd) / 5)
    , Types.ceDescription = "Extreme low temperature detected"
    , Types.ceAffectedArea = 100
    , Types.ceEstimatedDamage = Nothing
    }

-- | Create hurricane event
createHurricaneEvent :: Types.WeatherData -> IO Types.ClimateEvent
createHurricaneEvent wd = do
  eventId <- nextRandom
  pure $ Types.ClimateEvent
    { Types.ceId = eventId
    , Types.ceType = Types.Hurricane
    , Types.ceLocation = Types.wdStationId wd
    , Types.ceLatitude = 0
    , Types.ceLongitude = 0
    , Types.ceStartTime = Types.wdTimestamp wd
    , Types.ceEndTime = Nothing
    , Types.ceIntensity = min 10 (Types.wdWindSpeed wd / 5)
    , Types.ceDescription = "Extreme wind speed detected"
    , Types.ceAffectedArea = 500
    , Types.ceEstimatedDamage = Nothing
    }

-- | Create flood event
createFloodEvent :: Types.WeatherData -> IO Types.ClimateEvent
createFloodEvent wd = do
  eventId <- nextRandom
  pure $ Types.ClimateEvent
    { Types.ceId = eventId
    , Types.ceType = Types.Flood
    , Types.ceLocation = Types.wdStationId wd
    , Types.ceLatitude = 0
    , Types.ceLongitude = 0
    , Types.ceStartTime = Types.wdTimestamp wd
    , Types.ceEndTime = Nothing
    , Types.ceIntensity = min 10 (Types.wdRainfall wd / 10)
    , Types.ceDescription = "Heavy rainfall detected"
    , Types.ceAffectedArea = 200
    , Types.ceEstimatedDamage = Nothing
    }
