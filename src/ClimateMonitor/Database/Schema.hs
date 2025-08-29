{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE ImpredicativeTypes #-}

module ClimateMonitor.Database.Schema
  ( -- * Database Schema
    ClimateMonitorDb (..)
  , climateMonitorDb
  
  -- * Table Definitions
  , WeatherDataT (..)
  , WeatherData
  , WeatherDataId
  , PrimaryKey (..)
  
  , ClimateEventT (..)
  , ClimateEvent
  , ClimateEventId
  
  , WeatherStationT (..)
  , WeatherStation
  , WeatherStationId
  
  , ClimateAlertT (..)
  , ClimateAlert
  , ClimateAlertId
  
  , StoredEventT (..)
  , StoredEvent
  , StoredEventId
  
  -- * Migration Functions
  , createTables
  , dropTables
  ) where

import Database.Beam
import Database.Beam.Postgres
import Database.Beam.Postgres.Syntax (PgDataTypeSyntax)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)

-- | Weather data table
data WeatherDataT f = WeatherData
  { _wdId :: Columnar f UUID
  , _wdStationId :: Columnar f Text
  , _wdTimestamp :: Columnar f UTCTime
  , _wdTemperature :: Columnar f Scientific
  , _wdHumidity :: Columnar f Scientific
  , _wdPressure :: Columnar f Scientific
  , _wdWindSpeed :: Columnar f Scientific
  , _wdWindDirection :: Columnar f Scientific
  , _wdRainfall :: Columnar f Scientific
  , _wdVisibility :: Columnar f Scientific
  , _wdUvIndex :: Columnar f (Maybe Scientific)
  } deriving (Generic, Beamable)

type WeatherData = WeatherDataT Identity
type WeatherDataId = PrimaryKey WeatherDataT Identity

instance Table WeatherDataT where
  data PrimaryKey WeatherDataT f = WeatherDataId (Columnar f UUID)
    deriving (Generic, Beamable)
  primaryKey = WeatherDataId . _wdId

-- | Climate events table
data ClimateEventT f = ClimateEvent
  { _ceId :: Columnar f UUID
  , _ceType :: Columnar f Text
  , _ceLocation :: Columnar f Text
  , _ceLatitude :: Columnar f Scientific
  , _ceLongitude :: Columnar f Scientific
  , _ceStartTime :: Columnar f UTCTime
  , _ceEndTime :: Columnar f (Maybe UTCTime)
  , _ceIntensity :: Columnar f Scientific
  , _ceDescription :: Columnar f Text
  , _ceAffectedArea :: Columnar f Scientific
  , _ceEstimatedDamage :: Columnar f (Maybe Scientific)
  } deriving (Generic, Beamable)

type ClimateEvent = ClimateEventT Identity
type ClimateEventId = PrimaryKey ClimateEventT Identity

instance Table ClimateEventT where
  data PrimaryKey ClimateEventT f = ClimateEventId (Columnar f UUID)
    deriving (Generic, Beamable)
  primaryKey = ClimateEventId . _ceId

-- | Weather stations table
data WeatherStationT f = WeatherStation
  { _wsId :: Columnar f Text
  , _wsName :: Columnar f Text
  , _wsLatitude :: Columnar f Scientific
  , _wsLongitude :: Columnar f Scientific
  , _wsElevation :: Columnar f Scientific
  , _wsCountry :: Columnar f Text
  , _wsRegion :: Columnar f Text
  , _wsActive :: Columnar f Bool
  , _wsInstallationDate :: Columnar f UTCTime
  } deriving (Generic, Beamable)

type WeatherStation = WeatherStationT Identity
type WeatherStationId = PrimaryKey WeatherStationT Identity

instance Table WeatherStationT where
  data PrimaryKey WeatherStationT f = WeatherStationId (Columnar f Text)
    deriving (Generic, Beamable)
  primaryKey = WeatherStationId . _wsId

-- | Climate alerts table
data ClimateAlertT f = ClimateAlert
  { _caId :: Columnar f UUID
  , _caLevel :: Columnar f Text
  , _caType :: Columnar f Text
  , _caLocation :: Columnar f Text
  , _caMessage :: Columnar f Text
  , _caIssuedAt :: Columnar f UTCTime
  , _caValidUntil :: Columnar f UTCTime
  , _caActive :: Columnar f Bool
  } deriving (Generic, Beamable)

type ClimateAlert = ClimateAlertT Identity
type ClimateAlertId = PrimaryKey ClimateAlertT Identity

instance Table ClimateAlertT where
  data PrimaryKey ClimateAlertT f = ClimateAlertId (Columnar f UUID)
    deriving (Generic, Beamable)
  primaryKey = ClimateAlertId . _caId

-- | Event store table for event sourcing
data StoredEventT f = StoredEvent
  { _seId :: Columnar f UUID
  , _seEventType :: Columnar f Text
  , _seEventData :: Columnar f Text
  , _seTimestamp :: Columnar f UTCTime
  , _seVersion :: Columnar f Int
  , _seCorrelationId :: Columnar f (Maybe UUID)
  , _seCausationId :: Columnar f (Maybe UUID)
  } deriving (Generic, Beamable)

type StoredEvent = StoredEventT Identity
type StoredEventId = PrimaryKey StoredEventT Identity

instance Table StoredEventT where
  data PrimaryKey StoredEventT f = StoredEventId (Columnar f UUID)
    deriving (Generic, Beamable)
  primaryKey = StoredEventId . _seId

-- | Main database schema
data ClimateMonitorDb f = ClimateMonitorDb
  { _weatherData :: f (TableEntity WeatherDataT)
  , _climateEvents :: f (TableEntity ClimateEventT)
  , _weatherStations :: f (TableEntity WeatherStationT)
  , _climateAlerts :: f (TableEntity ClimateAlertT)
  , _storedEvents :: f (TableEntity StoredEventT)
  } deriving (Generic, Database be)

climateMonitorDb :: DatabaseSettings be ClimateMonitorDb
climateMonitorDb = defaultDbSettings

-- | Create all tables
createTables :: Connection -> IO ()
createTables conn = runBeamPostgres conn $ do
  runNoReturn $ createTable (unCheckDatabase climateMonitorDb ^. weatherStations)
    (weatherStation ->
      [ weatherStationId weatherStation `references_` _wsId
      , check_ (_wsLatitude weatherStation >=. val_ (-90) &&. _wsLatitude weatherStation <=. val_ 90)
      , check_ (_wsLongitude weatherStation >=. val_ (-180) &&. _wsLongitude weatherStation <=. val_ 180)
      ])

  runNoReturn $ createTable (unCheckDatabase climateMonitorDb ^. weatherData)
    (weatherData_ ->
      [ weatherDataId weatherData_ `references_` _wdId
      , _wdStationId weatherData_ `references_` _wsId (unCheckDatabase climateMonitorDb ^. weatherStations)
      , check_ (_wdTemperature weatherData_ >=. val_ (-100) &&. _wdTemperature weatherData_ <=. val_ 100)
      , check_ (_wdHumidity weatherData_ >=. val_ 0 &&. _wdHumidity weatherData_ <=. val_ 100)
      , check_ (_wdPressure weatherData_ >=. val_ 0)
      , check_ (_wdWindSpeed weatherData_ >=. val_ 0)
      , check_ (_wdRainfall weatherData_ >=. val_ 0)
      , check_ (_wdVisibility weatherData_ >=. val_ 0)
      ])

  runNoReturn $ createTable (unCheckDatabase climateMonitorDb ^. climateEvents)
    (climateEvent ->
      [ climateEventId climateEvent `references_` _ceId
      , check_ (_ceLatitude climateEvent >=. val_ (-90) &&. _ceLatitude climateEvent <=. val_ 90)
      , check_ (_ceLongitude climateEvent >=. val_ (-180) &&. _ceLongitude climateEvent <=. val_ 180)
      , check_ (_ceIntensity climateEvent >=. val_ 1 &&. _ceIntensity climateEvent <=. val_ 10)
      , check_ (_ceAffectedArea climateEvent >=. val_ 0)
      ])

  runNoReturn $ createTable (unCheckDatabase climateMonitorDb ^. climateAlerts)
    (climateAlert ->
      [ climateAlertId climateAlert `references_` _caId
      ])

  runNoReturn $ createTable (unCheckDatabase climateMonitorDb ^. storedEvents)
    (storedEvent ->
      [ storedEventId storedEvent `references_` _seId
      , check_ (_seVersion storedEvent >=. val_ 1)
      ])

  -- Create indexes for performance
  runNoReturn $ pgCreateIndex "idx_weather_data_timestamp" 
    (unCheckDatabase climateMonitorDb ^. weatherData) 
    (\wd -> [_wdTimestamp wd])

  runNoReturn $ pgCreateIndex "idx_weather_data_station" 
    (unCheckDatabase climateMonitorDb ^. weatherData) 
    (\wd -> [_wdStationId wd])

  runNoReturn $ pgCreateIndex "idx_climate_events_location" 
    (unCheckDatabase climateMonitorDb ^. climateEvents) 
    (\ce -> [_ceLocation ce])

  runNoReturn $ pgCreateIndex "idx_climate_events_time" 
    (unCheckDatabase climateMonitorDb ^. climateEvents) 
    (\ce -> [_ceStartTime ce])

  runNoReturn $ pgCreateIndex "idx_climate_alerts_active" 
    (unCheckDatabase climateMonitorDb ^. climateAlerts) 
    (\ca -> [_caActive ca, _caValidUntil ca])

  runNoReturn $ pgCreateIndex "idx_stored_events_timestamp" 
    (unCheckDatabase climateMonitorDb ^. storedEvents) 
    (\se -> [_seTimestamp se])

-- | Drop all tables (for testing)
dropTables :: Connection -> IO ()
dropTables conn = runBeamPostgres conn $ do
  runNoReturn $ dropTable (unCheckDatabase climateMonitorDb ^. storedEvents)
  runNoReturn $ dropTable (unCheckDatabase climateMonitorDb ^. climateAlerts)
  runNoReturn $ dropTable (unCheckDatabase climateMonitorDb ^. climateEvents)
  runNoReturn $ dropTable (unCheckDatabase climateMonitorDb ^. weatherData)
  runNoReturn $ dropTable (unCheckDatabase climateMonitorDb ^. weatherStations)
