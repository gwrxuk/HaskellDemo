{-# LANGUAGE DeriveAnyClass #-}

module ClimateMonitor.Types
  ( -- * Core Types
    WeatherData (..)
  , ClimateEvent (..)
  , ExtremeWeatherType (..)
  , WeatherStation (..)
  , AlertLevel (..)
  , ClimateAlert (..)
  
  -- * API Types
  , WeatherDataRequest (..)
  , WeatherDataResponse (..)
  , AlertsResponse (..)
  
  -- * Event Sourcing Types
  , EventId (..)
  , EventMetadata (..)
  , StoredEvent (..)
  
  -- * Configuration Types
  , DatabaseConfig (..)
  , ServerConfig (..)
  , AppConfig (..)
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)

-- | Core weather data structure
data WeatherData = WeatherData
  { wdId :: UUID
  , wdStationId :: Text
  , wdTimestamp :: UTCTime
  , wdTemperature :: Scientific  -- Celsius
  , wdHumidity :: Scientific     -- Percentage
  , wdPressure :: Scientific     -- hPa
  , wdWindSpeed :: Scientific    -- m/s
  , wdWindDirection :: Scientific -- degrees
  , wdRainfall :: Scientific     -- mm
  , wdVisibility :: Scientific   -- km
  , wdUvIndex :: Maybe Scientific
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Types of extreme weather events
data ExtremeWeatherType
  = Hurricane
  | Tornado
  | Flood
  | Drought
  | Heatwave
  | Blizzard
  | Wildfire
  | Earthquake
  deriving (Eq, Show, Generic, FromJSON, ToJSON, Enum, Bounded)

-- | Climate event representing significant weather occurrences
data ClimateEvent = ClimateEvent
  { ceId :: UUID
  , ceType :: ExtremeWeatherType
  , ceLocation :: Text
  , ceLatitude :: Scientific
  , ceLongitude :: Scientific
  , ceStartTime :: UTCTime
  , ceEndTime :: Maybe UTCTime
  , ceIntensity :: Scientific    -- Scale 1-10
  , ceDescription :: Text
  , ceAffectedArea :: Scientific -- km²
  , ceEstimatedDamage :: Maybe Scientific -- USD
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Weather monitoring station
data WeatherStation = WeatherStation
  { wsId :: Text
  , wsName :: Text
  , wsLatitude :: Scientific
  , wsLongitude :: Scientific
  , wsElevation :: Scientific  -- meters
  , wsCountry :: Text
  , wsRegion :: Text
  , wsActive :: Bool
  , wsInstallationDate :: UTCTime
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Alert severity levels
data AlertLevel
  = Info
  | Warning
  | Severe
  | Critical
  deriving (Eq, Show, Generic, FromJSON, ToJSON, Enum, Bounded, Ord)

-- | Climate alerts for extreme conditions
data ClimateAlert = ClimateAlert
  { caId :: UUID
  , caLevel :: AlertLevel
  , caType :: ExtremeWeatherType
  , caLocation :: Text
  , caMessage :: Text
  , caIssuedAt :: UTCTime
  , caValidUntil :: UTCTime
  , caActive :: Bool
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | API Request types
data WeatherDataRequest = WeatherDataRequest
  { wdrStationId :: Maybe Text
  , wdrStartTime :: Maybe UTCTime
  , wdrEndTime :: Maybe UTCTime
  , wdrLimit :: Maybe Int
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

data WeatherDataResponse = WeatherDataResponse
  { wdrData :: [WeatherData]
  , wdrTotal :: Int
  , wdrPage :: Int
  , wdrPerPage :: Int
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

data AlertsResponse = AlertsResponse
  { arAlerts :: [ClimateAlert]
  , arActiveCount :: Int
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Event Sourcing Types
newtype EventId = EventId UUID
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

data EventMetadata = EventMetadata
  { emEventId :: EventId
  , emTimestamp :: UTCTime
  , emVersion :: Int
  , emCorrelationId :: Maybe UUID
  , emCausationId :: Maybe UUID
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

data StoredEvent = StoredEvent
  { seMetadata :: EventMetadata
  , seEventType :: Text
  , seEventData :: Text  -- JSON serialized event data
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Configuration Types
data DatabaseConfig = DatabaseConfig
  { dbHost :: Text
  , dbPort :: Int
  , dbName :: Text
  , dbUser :: Text
  , dbPassword :: Text
  , dbPoolSize :: Int
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

data ServerConfig = ServerConfig
  { scPort :: Int
  , scHost :: Text
  , scLogLevel :: Text
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

data AppConfig = AppConfig
  { acDatabase :: DatabaseConfig
  , acServer :: ServerConfig
  , acWeatherApiKey :: Text
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)
