module Main where

import Criterion.Main
import Control.DeepSeq (NFData, deepseq)
import Data.Scientific (fromFloatDigits)
import Data.Time (getCurrentTime, addUTCTime)
import Data.UUID.V4 (nextRandom)

import qualified ClimateMonitor.Types as T
import qualified ClimateMonitor.CQRS.Events as Events
import qualified ClimateMonitor.Services.Analytics as Analytics

-- | Main benchmarking suite
main :: IO ()
main = defaultMain
  [ bgroup "Weather Data Processing"
    [ bench "create weather data" $ nfIO createWeatherData
    , bench "serialize weather data" $ nf Events.encodeEvent sampleWeatherEvent
    , bench "deserialize weather data" $ nf Events.decodeEvent sampleWeatherEventEncoded
    ]
  
  , bgroup "Event Processing"
    [ bench "create climate event" $ nfIO createClimateEvent
    , bench "serialize climate event" $ nf Events.encodeEvent sampleClimateEvent
    , bench "event type name lookup" $ nf Events.eventTypeName sampleClimateEvent
    ]
  
  , bgroup "Analytics Operations"
    [ bench "linear regression (100 points)" $ nf calculateLinearRegression sample100Points
    , bench "linear regression (1000 points)" $ nf calculateLinearRegression sample1000Points
    , bench "risk assessment" $ nf assessRisk sampleEvents
    , bench "damage calculation" $ nf Analytics.calculateDamageEstimates sampleEvents
    ]
  
  , bgroup "Data Validation"
    [ bench "validate weather data" $ nf validateWeatherData sampleWeatherData
    , bench "validate climate event" $ nf validateClimateEvent sampleClimateEventData
    , bench "validate station data" $ nf validateStation sampleStation
    ]
  ]

-- | Sample data for benchmarking

sampleWeatherData :: T.WeatherData
sampleWeatherData = T.WeatherData
  { T.wdId = read "123e4567-e89b-12d3-a456-426614174000"
  , T.wdStationId = "BENCH001"
  , T.wdTimestamp = read "2023-01-01 12:00:00 UTC"
  , T.wdTemperature = 22.5
  , T.wdHumidity = 65.0
  , T.wdPressure = 1013.25
  , T.wdWindSpeed = 3.2
  , T.wdWindDirection = 180.0
  , T.wdRainfall = 0.0
  , T.wdVisibility = 10.0
  , T.wdUvIndex = Just 5.0
  }

sampleWeatherEvent :: Events.ClimateEvent
sampleWeatherEvent = Events.WeatherDataReceived $ Events.WeatherDataEvent
  { Events.wdeStationId = "BENCH001"
  , Events.wdeTimestamp = read "2023-01-01 12:00:00 UTC"
  , Events.wdeTemperature = 22.5
  , Events.wdeHumidity = 65.0
  , Events.wdePressure = 1013.25
  , Events.wdeWindSpeed = 3.2
  , Events.wdeWindDirection = 180.0
  , Events.wdeRainfall = 0.0
  , Events.wdeVisibility = 10.0
  , Events.wdeUvIndex = Just 5.0
  }

sampleWeatherEventEncoded :: Data.ByteString.Lazy.ByteString
sampleWeatherEventEncoded = Events.encodeEvent sampleWeatherEvent

sampleClimateEvent :: Events.ClimateEvent
sampleClimateEvent = Events.ExtremeWeatherDetected sampleClimateEventData

sampleClimateEventData :: T.ClimateEvent
sampleClimateEventData = T.ClimateEvent
  { T.ceId = read "123e4567-e89b-12d3-a456-426614174001"
  , T.ceType = T.Hurricane
  , T.ceLocation = "Benchmark Location"
  , T.ceLatitude = 40.7128
  , T.ceLongitude = -74.0060
  , T.ceStartTime = read "2023-01-01 12:00:00 UTC"
  , T.ceEndTime = Nothing
  , T.ceIntensity = 7.5
  , T.ceDescription = "Benchmark hurricane event"
  , T.ceAffectedArea = 500.0
  , T.ceEstimatedDamage = Just 1000000.0
  }

sampleStation :: T.WeatherStation
sampleStation = T.WeatherStation
  { T.wsId = "BENCH001"
  , T.wsName = "Benchmark Weather Station"
  , T.wsLatitude = 40.7128
  , T.wsLongitude = -74.0060
  , T.wsElevation = 10.0
  , T.wsCountry = "USA"
  , T.wsRegion = "Northeast"
  , T.wsActive = True
  , T.wsInstallationDate = read "2023-01-01 00:00:00 UTC"
  }

sampleEvents :: [T.ClimateEvent]
sampleEvents = replicate 10 sampleClimateEventData

-- | Sample data points for regression testing
sample100Points :: [(Double, Double)]
sample100Points = [(fromIntegral i, fromIntegral i * 2.5 + 10.0) | i <- [1..100]]

sample1000Points :: [(Double, Double)]
sample1000Points = [(fromIntegral i, fromIntegral i * 2.5 + 10.0) | i <- [1..1000]]

-- | Benchmark functions

createWeatherData :: IO T.WeatherData
createWeatherData = do
  id <- nextRandom
  now <- getCurrentTime
  pure $ sampleWeatherData { T.wdId = id, T.wdTimestamp = now }

createClimateEvent :: IO T.ClimateEvent
createClimateEvent = do
  id <- nextRandom
  now <- getCurrentTime
  pure $ sampleClimateEventData { T.ceId = id, T.ceStartTime = now }

-- | Simple linear regression for benchmarking
calculateLinearRegression :: [(Double, Double)] -> (Double, Double)
calculateLinearRegression points =
  let n = fromIntegral $ length points
      sumX = sum $ map fst points
      sumY = sum $ map snd points
      sumXY = sum $ zipWith (*) (map fst points) (map snd points)
      sumXX = sum $ map ((**2) . fst) points
      
      slope = (n * sumXY - sumX * sumY) / (n * sumXX - sumX * sumX)
      intercept = (sumY - slope * sumX) / n
  in (slope, intercept)

-- | Risk assessment for benchmarking
assessRisk :: [T.ClimateEvent] -> Analytics.RiskLevel
assessRisk events
  | length events >= 5 = Analytics.CriticalRisk
  | length events >= 3 = Analytics.HighRisk
  | length events >= 1 = Analytics.ModerateRisk
  | otherwise = Analytics.LowRisk

-- | Validation functions for benchmarking

validateWeatherData :: T.WeatherData -> Bool
validateWeatherData wd =
  let temp = T.wdTemperature wd
      humidity = T.wdHumidity wd
      pressure = T.wdPressure wd
      windSpeed = T.wdWindSpeed wd
      windDirection = T.wdWindDirection wd
      rainfall = T.wdRainfall wd
      visibility = T.wdVisibility wd
  in temp >= -100 && temp <= 100 &&
     humidity >= 0 && humidity <= 100 &&
     pressure > 0 &&
     windSpeed >= 0 &&
     windDirection >= 0 && windDirection < 360 &&
     rainfall >= 0 &&
     visibility >= 0

validateClimateEvent :: T.ClimateEvent -> Bool
validateClimateEvent ce =
  let intensity = T.ceIntensity ce
      area = T.ceAffectedArea ce
      latitude = T.ceLatitude ce
      longitude = T.ceLongitude ce
  in intensity >= 1 && intensity <= 10 &&
     area > 0 &&
     latitude >= -90 && latitude <= 90 &&
     longitude >= -180 && longitude <= 180

validateStation :: T.WeatherStation -> Bool
validateStation ws =
  let latitude = T.wsLatitude ws
      longitude = T.wsLongitude ws
      elevation = T.wsElevation ws
  in latitude >= -90 && latitude <= 90 &&
     longitude >= -180 && longitude <= 180 &&
     elevation >= -500  -- Below sea level is possible

-- Required imports
import qualified Data.ByteString.Lazy
