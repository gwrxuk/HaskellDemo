module ClimateMonitor.CQRS.Events
  ( -- * Event Types
    ClimateEvent (..)
  , WeatherDataEvent (..)
  , AlertEvent (..)
  , StationEvent (..)
  
  -- * Event Serialization
  , encodeEvent
  , decodeEvent
  , eventTypeName
  ) where

import Data.Aeson (FromJSON, ToJSON, encode, decode)
import Data.ByteString.Lazy (ByteString)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)

import qualified ClimateMonitor.Types as T

-- | Domain events for the climate monitoring system
data ClimateEvent
  = WeatherDataReceived WeatherDataEvent
  | ExtremeWeatherDetected T.ClimateEvent
  | AlertIssued AlertEvent
  | AlertDeactivated UUID
  | StationRegistered StationEvent
  | StationStatusChanged Text Bool
  deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Weather data events
data WeatherDataEvent = WeatherDataEvent
  { wdeStationId :: Text
  , wdeTimestamp :: UTCTime
  , wdeTemperature :: Scientific
  , wdeHumidity :: Scientific
  , wdePressure :: Scientific
  , wdeWindSpeed :: Scientific
  , wdeWindDirection :: Scientific
  , wdeRainfall :: Scientific
  , wdeVisibility :: Scientific
  , wdeUvIndex :: Maybe Scientific
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Alert events
data AlertEvent = AlertEvent
  { aeLevel :: T.AlertLevel
  , aeType :: T.ExtremeWeatherType
  , aeLocation :: Text
  , aeMessage :: Text
  , aeValidUntil :: UTCTime
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Station events
data StationEvent = StationEvent
  { seId :: Text
  , seName :: Text
  , seLatitude :: Scientific
  , seLongitude :: Scientific
  , seElevation :: Scientific
  , seCountry :: Text
  , seRegion :: Text
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Encode event to JSON
encodeEvent :: ClimateEvent -> ByteString
encodeEvent = encode

-- | Decode event from JSON
decodeEvent :: ByteString -> Maybe ClimateEvent
decodeEvent = decode

-- | Get event type name for storage
eventTypeName :: ClimateEvent -> Text
eventTypeName = \case
  WeatherDataReceived _ -> "WeatherDataReceived"
  ExtremeWeatherDetected _ -> "ExtremeWeatherDetected"
  AlertIssued _ -> "AlertIssued"
  AlertDeactivated _ -> "AlertDeactivated"
  StationRegistered _ -> "StationRegistered"
  StationStatusChanged _ _ -> "StationStatusChanged"
