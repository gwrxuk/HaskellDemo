module ClimateMonitor.Services.WeatherAPI
  ( -- * Weather API Client
    WeatherAPIClient (..)
  , createWeatherAPIClient
  
  -- * API Operations
  , fetchCurrentWeather
  , fetchWeatherForecast
  , fetchHistoricalWeather
  
  -- * Data Processing
  , processWeatherData
  , detectExtremeWeather
  
  -- * External API Types
  , ExternalWeatherData (..)
  , WeatherForecast (..)
  , HistoricalWeatherData (..)
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (FromJSON, ToJSON, (.:), (.:?))
import qualified Data.Aeson as Aeson
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime, addUTCTime)
import Data.UUID.V4 (nextRandom)
import GHC.Generics (Generic)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)

import qualified ClimateMonitor.Types as T

-- | Weather API client configuration
data WeatherAPIClient = WeatherAPIClient
  { wacApiKey :: Text
  , wacBaseUrl :: Text
  , wacManager :: Manager
  } deriving (Generic)

-- | External weather data from third-party APIs
data ExternalWeatherData = ExternalWeatherData
  { ewdLocation :: Text
  , ewdLatitude :: Scientific
  , ewdLongitude :: Scientific
  , ewdTemperature :: Scientific
  , ewdFeelsLike :: Scientific
  , ewdHumidity :: Scientific
  , ewdPressure :: Scientific
  , ewdWindSpeed :: Scientific
  , ewdWindDirection :: Scientific
  , ewdVisibility :: Scientific
  , ewdUvIndex :: Maybe Scientific
  , ewdCloudCover :: Scientific
  , ewdPrecipitation :: Scientific
  , ewdWeatherDescription :: Text
  , ewdTimestamp :: UTCTime
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Weather forecast data
data WeatherForecast = WeatherForecast
  { wfLocation :: Text
  , wfForecastTime :: UTCTime
  , wfTemperatureMin :: Scientific
  , wfTemperatureMax :: Scientific
  , wfHumidity :: Scientific
  , wfPrecipitationChance :: Scientific
  , wfWindSpeed :: Scientific
  , wfDescription :: Text
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Historical weather data
data HistoricalWeatherData = HistoricalWeatherData
  { hwdLocation :: Text
  , hwdDate :: UTCTime
  , hwdTemperatureAvg :: Scientific
  , hwdTemperatureMin :: Scientific
  , hwdTemperatureMax :: Scientific
  , hwdHumidityAvg :: Scientific
  , hwdPrecipitationTotal :: Scientific
  , hwdWindSpeedAvg :: Scientific
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Create weather API client
createWeatherAPIClient :: Text -> IO WeatherAPIClient
createWeatherAPIClient apiKey = do
  manager <- newManager tlsManagerSettings
  pure $ WeatherAPIClient
    { wacApiKey = apiKey
    , wacBaseUrl = "https://api.openweathermap.org/data/2.5"  -- OpenWeatherMap as example
    , wacManager = manager
    }

-- | Fetch current weather data for a location
fetchCurrentWeather :: MonadIO m => WeatherAPIClient -> Text -> m (Either Text ExternalWeatherData)
fetchCurrentWeather client location = liftIO $ do
  let url = T.unpack $ T.concat
        [ wacBaseUrl client
        , "/weather?q="
        , location
        , "&appid="
        , wacApiKey client
        , "&units=metric"
        ]
  
  request <- parseRequest url
  response <- httpLbs request (wacManager client)
  
  if statusCode (responseStatus response) == 200
    then case Aeson.decode (responseBody response) of
      Just weatherData -> do
        processedData <- processOpenWeatherMapResponse weatherData location
        pure $ Right processedData
      Nothing -> pure $ Left "Failed to parse weather data"
    else pure $ Left $ "API request failed with status: " <> T.pack (show $ statusCode $ responseStatus response)

-- | Fetch weather forecast for a location
fetchWeatherForecast :: MonadIO m => WeatherAPIClient -> Text -> Int -> m (Either Text [WeatherForecast])
fetchWeatherForecast client location days = liftIO $ do
  let url = T.unpack $ T.concat
        [ wacBaseUrl client
        , "/forecast?q="
        , location
        , "&appid="
        , wacApiKey client
        , "&units=metric"
        , "&cnt="
        , T.pack (show $ days * 8)  -- 8 forecasts per day (3-hour intervals)
        ]
  
  request <- parseRequest url
  response <- httpLbs request (wacManager client)
  
  if statusCode (responseStatus response) == 200
    then case Aeson.decode (responseBody response) of
      Just forecastData -> do
        processedForecast <- processOpenWeatherMapForecast forecastData location
        pure $ Right processedForecast
      Nothing -> pure $ Left "Failed to parse forecast data"
    else pure $ Left $ "Forecast API request failed with status: " <> T.pack (show $ statusCode $ responseStatus response)

-- | Fetch historical weather data
fetchHistoricalWeather :: MonadIO m => WeatherAPIClient -> Text -> UTCTime -> UTCTime -> m (Either Text [HistoricalWeatherData])
fetchHistoricalWeather client location startTime endTime = liftIO $ do
  -- Note: This is a simplified implementation
  -- Real historical weather APIs often require different endpoints and parameters
  let url = T.unpack $ T.concat
        [ wacBaseUrl client
        , "/history?q="
        , location
        , "&appid="
        , wacApiKey client
        , "&start="
        , T.pack (show $ floor $ utcTimeToPOSIXSeconds startTime)
        , "&end="
        , T.pack (show $ floor $ utcTimeToPOSIXSeconds endTime)
        ]
  
  request <- parseRequest url
  response <- httpLbs request (wacManager client)
  
  if statusCode (responseStatus response) == 200
    then case Aeson.decode (responseBody response) of
      Just historicalData -> do
        processedData <- processOpenWeatherMapHistorical historicalData location
        pure $ Right processedData
      Nothing -> pure $ Left "Failed to parse historical data"
    else pure $ Left $ "Historical API request failed with status: " <> T.pack (show $ statusCode $ responseStatus response)

-- | Process weather data into internal format
processWeatherData :: ExternalWeatherData -> Text -> IO T.WeatherData
processWeatherData extData stationId = do
  weatherId <- nextRandom
  pure $ T.WeatherData
    { T.wdId = weatherId
    , T.wdStationId = stationId
    , T.wdTimestamp = ewdTimestamp extData
    , T.wdTemperature = ewdTemperature extData
    , T.wdHumidity = ewdHumidity extData
    , T.wdPressure = ewdPressure extData
    , T.wdWindSpeed = ewdWindSpeed extData
    , T.wdWindDirection = ewdWindDirection extData
    , T.wdRainfall = ewdPrecipitation extData
    , T.wdVisibility = ewdVisibility extData
    , T.wdUvIndex = ewdUvIndex extData
    }

-- | Detect extreme weather conditions from external data
detectExtremeWeather :: ExternalWeatherData -> IO [T.ClimateEvent]
detectExtremeWeather extData = do
  let temp = ewdTemperature extData
      windSpeed = ewdWindSpeed extData
      precipitation = ewdPrecipitation extData
      location = ewdLocation extData
      timestamp = ewdTimestamp extData
  
  events <- sequence $ concat
    [ if temp > 40 then [createExtremeEvent T.Heatwave location timestamp temp] else []
    , if temp < -20 then [createExtremeEvent T.Blizzard location timestamp (abs temp)] else []
    , if windSpeed > 32 then [createExtremeEvent T.Hurricane location timestamp windSpeed] else []
    , if precipitation > 50 then [createExtremeEvent T.Flood location timestamp precipitation] else []
    ]
  
  pure events

-- | Create extreme weather event
createExtremeEvent :: T.ExtremeWeatherType -> Text -> UTCTime -> Scientific -> IO T.ClimateEvent
createExtremeEvent eventType location timestamp intensity = do
  eventId <- nextRandom
  pure $ T.ClimateEvent
    { T.ceId = eventId
    , T.ceType = eventType
    , T.ceLocation = location
    , T.ceLatitude = 0  -- Would need geocoding
    , T.ceLongitude = 0
    , T.ceStartTime = timestamp
    , T.ceEndTime = Nothing
    , T.ceIntensity = min 10 (intensity / 5)
    , T.ceDescription = T.concat ["Extreme ", T.pack (show eventType), " detected"]
    , T.ceAffectedArea = 100
    , T.ceEstimatedDamage = Nothing
    }

-- | Process OpenWeatherMap API response
processOpenWeatherMapResponse :: Aeson.Value -> Text -> IO ExternalWeatherData
processOpenWeatherMapResponse value location = do
  now <- getCurrentTime
  case Aeson.fromJSON value of
    Aeson.Success owmData -> pure $ convertOWMData owmData location now
    Aeson.Error err -> error $ "Failed to parse OpenWeatherMap data: " <> err

-- | Convert OpenWeatherMap data to internal format
convertOWMData :: OWMCurrentWeather -> Text -> UTCTime -> ExternalWeatherData
convertOWMData owm location timestamp = ExternalWeatherData
  { ewdLocation = location
  , ewdLatitude = owmLat $ owmCoord owm
  , ewdLongitude = owmLon $ owmCoord owm
  , ewdTemperature = owmTemp $ owmMain owm
  , ewdFeelsLike = owmFeelsLike $ owmMain owm
  , ewdHumidity = owmHumidity $ owmMain owm
  , ewdPressure = owmPressure $ owmMain owm
  , ewdWindSpeed = maybe 0 owmWindSpeed (owmWind owm)
  , ewdWindDirection = maybe 0 owmWindDeg (owmWind owm)
  , ewdVisibility = maybe 10000 fromIntegral (owmVisibility owm)  -- Convert meters to km
  , ewdUvIndex = Nothing  -- Not available in current weather API
  , ewdCloudCover = owmAll $ owmClouds owm
  , ewdPrecipitation = maybe 0 owmRain1h (owmRain owm)
  , ewdWeatherDescription = T.pack $ owmDescription $ head $ owmWeather owm
  , ewdTimestamp = timestamp
  }

-- | Process OpenWeatherMap forecast response
processOpenWeatherMapForecast :: Aeson.Value -> Text -> IO [WeatherForecast]
processOpenWeatherMapForecast value location = do
  case Aeson.fromJSON value of
    Aeson.Success owmForecast -> pure $ map (convertOWMForecast location) (owmForecastList owmForecast)
    Aeson.Error err -> error $ "Failed to parse OpenWeatherMap forecast: " <> err

-- | Convert OpenWeatherMap forecast item
convertOWMForecast :: Text -> OWMForecastItem -> WeatherForecast
convertOWMForecast location item = WeatherForecast
  { wfLocation = location
  , wfForecastTime = owmForecastDt item
  , wfTemperatureMin = owmTempMin $ owmForecastMain item
  , wfTemperatureMax = owmTempMax $ owmForecastMain item
  , wfHumidity = owmHumidity $ owmForecastMain item
  , wfPrecipitationChance = maybe 0 owmPop (owmForecastPop item)
  , wfWindSpeed = maybe 0 owmWindSpeed (owmForecastWind item)
  , wfDescription = T.pack $ owmDescription $ head $ owmForecastWeather item
  }

-- | Process OpenWeatherMap historical response
processOpenWeatherMapHistorical :: Aeson.Value -> Text -> IO [HistoricalWeatherData]
processOpenWeatherMapHistorical value location = do
  -- Simplified implementation - would need actual historical API structure
  pure []

-- OpenWeatherMap API Response Types (simplified)
data OWMCurrentWeather = OWMCurrentWeather
  { owmCoord :: OWMCoord
  , owmMain :: OWMMain
  , owmWind :: Maybe OWMWind
  , owmClouds :: OWMClouds
  , owmRain :: Maybe OWMRain
  , owmVisibility :: Maybe Int
  , owmWeather :: [OWMWeatherDescription]
  } deriving (Generic)

instance FromJSON OWMCurrentWeather where
  parseJSON = Aeson.withObject "OWMCurrentWeather" $ \o -> OWMCurrentWeather
    <$> o .: "coord"
    <*> o .: "main"
    <*> o .:? "wind"
    <*> o .: "clouds"
    <*> o .:? "rain"
    <*> o .:? "visibility"
    <*> o .: "weather"

data OWMCoord = OWMCoord
  { owmLat :: Scientific
  , owmLon :: Scientific
  } deriving (Generic, FromJSON)

data OWMMain = OWMMain
  { owmTemp :: Scientific
  , owmFeelsLike :: Scientific
  , owmTempMin :: Scientific
  , owmTempMax :: Scientific
  , owmPressure :: Scientific
  , owmHumidity :: Scientific
  } deriving (Generic)

instance FromJSON OWMMain where
  parseJSON = Aeson.withObject "OWMMain" $ \o -> OWMMain
    <$> o .: "temp"
    <*> o .: "feels_like"
    <*> o .: "temp_min"
    <*> o .: "temp_max"
    <*> o .: "pressure"
    <*> o .: "humidity"

data OWMWind = OWMWind
  { owmWindSpeed :: Scientific
  , owmWindDeg :: Scientific
  } deriving (Generic)

instance FromJSON OWMWind where
  parseJSON = Aeson.withObject "OWMWind" $ \o -> OWMWind
    <$> o .: "speed"
    <*> o .: "deg"

data OWMClouds = OWMClouds
  { owmAll :: Scientific
  } deriving (Generic)

instance FromJSON OWMClouds where
  parseJSON = Aeson.withObject "OWMClouds" $ \o -> OWMClouds
    <$> o .: "all"

data OWMRain = OWMRain
  { owmRain1h :: Scientific
  } deriving (Generic)

instance FromJSON OWMRain where
  parseJSON = Aeson.withObject "OWMRain" $ \o -> OWMRain
    <$> o .: "1h"

data OWMWeatherDescription = OWMWeatherDescription
  { owmMain :: Text
  , owmDescription :: String
  } deriving (Generic)

instance FromJSON OWMWeatherDescription where
  parseJSON = Aeson.withObject "OWMWeatherDescription" $ \o -> OWMWeatherDescription
    <$> o .: "main"
    <*> o .: "description"

-- Forecast types
data OWMForecastResponse = OWMForecastResponse
  { owmForecastList :: [OWMForecastItem]
  } deriving (Generic)

instance FromJSON OWMForecastResponse where
  parseJSON = Aeson.withObject "OWMForecastResponse" $ \o -> OWMForecastResponse
    <$> o .: "list"

data OWMForecastItem = OWMForecastItem
  { owmForecastDt :: UTCTime
  , owmForecastMain :: OWMMain
  , owmForecastWeather :: [OWMWeatherDescription]
  , owmForecastWind :: Maybe OWMWind
  , owmForecastPop :: Maybe Scientific
  } deriving (Generic)

instance FromJSON OWMForecastItem where
  parseJSON = Aeson.withObject "OWMForecastItem" $ \o -> OWMForecastItem
    <$> (posixSecondsToUTCTime . fromIntegral <$> (o .: "dt" :: Aeson.Parser Int))
    <*> o .: "main"
    <*> o .: "weather"
    <*> o .:? "wind"
    <*> o .:? "pop"

-- Required imports
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds, posixSecondsToUTCTime)
