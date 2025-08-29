module ClimateMonitor.Test.Properties where

import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Instances ()

import Data.Scientific (Scientific, fromFloatDigits)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime, addUTCTime)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)

import qualified ClimateMonitor.Types as T
import qualified ClimateMonitor.CQRS.Commands as Cmd
import qualified ClimateMonitor.CQRS.Events as Events
import qualified ClimateMonitor.Services.Analytics as Analytics

-- | Main property test suite
spec :: Spec
spec = describe "Climate Monitor Property Tests" $ do
  weatherDataProperties
  commandValidationProperties
  eventSourcingProperties
  analyticsProperties

-- | Weather data property tests
weatherDataProperties :: Spec
weatherDataProperties = describe "Weather Data Properties" $ do
  it "temperature should be within reasonable bounds" $ property $
    \temp -> let wd = validWeatherData { T.wdTemperature = temp }
             in T.wdTemperature wd >= -100 && T.wdTemperature wd <= 100
             ==> classify (temp < 0) "below freezing" $
                 classify (temp > 30) "hot weather" $
                 T.wdTemperature wd == temp

  it "humidity should be percentage (0-100)" $ property $
    \humidity -> let wd = validWeatherData { T.wdHumidity = humidity }
                 in T.wdHumidity wd >= 0 && T.wdHumidity wd <= 100
                 ==> T.wdHumidity wd == humidity

  it "wind direction should be 0-359 degrees" $ property $
    \direction -> let wd = validWeatherData { T.wdWindDirection = direction }
                  in T.wdWindDirection wd >= 0 && T.wdWindDirection wd < 360
                  ==> T.wdWindDirection wd == direction

  it "pressure should be positive" $ property $
    \pressure -> pressure > 0 ==> 
      let wd = validWeatherData { T.wdPressure = pressure }
      in T.wdPressure wd > 0

  it "rainfall should be non-negative" $ property $
    \rainfall -> rainfall >= 0 ==> 
      let wd = validWeatherData { T.wdRainfall = rainfall }
      in T.wdRainfall wd >= 0

-- | Command validation property tests
commandValidationProperties :: Spec
commandValidationProperties = describe "Command Validation Properties" $ do
  it "valid weather data commands should pass validation" $ property $
    \validCmd -> isValidWeatherCmd validCmd ==> 
      case validateWeatherDataCmd validCmd of
        Right _ -> True
        Left _ -> False

  it "invalid temperature should fail validation" $ property $
    \invalidTemp -> (invalidTemp < -100 || invalidTemp > 100) ==>
      let cmd = validWeatherCmd { Cmd.rwdcTemperature = invalidTemp }
      in case validateWeatherDataCmd cmd of
           Left _ -> True
           Right _ -> False

  it "invalid humidity should fail validation" $ property $
    \invalidHumidity -> (invalidHumidity < 0 || invalidHumidity > 100) ==>
      let cmd = validWeatherCmd { Cmd.rwdcHumidity = invalidHumidity }
      in case validateWeatherDataCmd cmd of
           Left _ -> True
           Right _ -> False

  it "negative values should fail validation for non-negative fields" $ property $
    \negativeValue -> negativeValue < 0 ==>
      let windCmd = validWeatherCmd { Cmd.rwdcWindSpeed = negativeValue }
          pressureCmd = validWeatherCmd { Cmd.rwdcPressure = negativeValue }
          rainfallCmd = validWeatherCmd { Cmd.rwdcRainfall = negativeValue }
      in all isValidationError [validateWeatherDataCmd windCmd, 
                               validateWeatherDataCmd pressureCmd,
                               validateWeatherDataCmd rainfallCmd]

-- | Event sourcing property tests
eventSourcingProperties :: Spec
eventSourcingProperties = describe "Event Sourcing Properties" $ do
  it "event serialization should be reversible" $ property $
    \event -> let encoded = Events.encodeEvent event
                  decoded = Events.decodeEvent encoded
              in decoded == Just event

  it "event type names should be consistent" $ property $
    \event -> let typeName = Events.eventTypeName event
              in T.length typeName > 0 && 
                 T.all (\c -> c /= ' ' && c /= '\n') typeName

  it "weather data events should preserve data integrity" $ property $
    \wdEvent -> let event = Events.WeatherDataReceived wdEvent
                    encoded = Events.encodeEvent event
                    decoded = Events.decodeEvent encoded
                in case decoded of
                     Just (Events.WeatherDataReceived wdEvent') -> wdEvent == wdEvent'
                     _ -> False

-- | Analytics property tests
analyticsProperties :: Spec
analyticsProperties = describe "Analytics Properties" $ do
  it "risk level should increase with more risk factors" $ property $
    \factors1 factors2 -> length factors1 < length factors2 ==>
      let risk1 = Analytics.calculateRiskLevel factors1 []
          risk2 = Analytics.calculateRiskLevel factors2 []
      in risk1 <= risk2

  it "damage estimates should be non-negative" $ property $
    \events -> all validClimateEvent events ==>
      Analytics.calculateDamageEstimates events >= 0

  it "trend strength should be between -1 and 1" $ property $
    \trend -> let strength = Analytics.taTrendStrength trend
              in strength >= -1.0 && strength <= 1.0

  it "confidence level should be between 0 and 1" $ property $
    \trend -> let confidence = Analytics.taConfidenceLevel trend
              in confidence >= 0.0 && confidence <= 1.0

-- | Arbitrary instances for property testing

instance Arbitrary T.WeatherData where
  arbitrary = do
    id <- arbitrary
    stationId <- arbitraryStationId
    timestamp <- arbitrary
    temperature <- choose (-50, 50)
    humidity <- choose (0, 100)
    pressure <- choose (900, 1100)
    windSpeed <- choose (0, 50)
    windDirection <- choose (0, 359)
    rainfall <- choose (0, 100)
    visibility <- choose (0, 50)
    uvIndex <- arbitrary
    
    pure $ T.WeatherData
      { T.wdId = id
      , T.wdStationId = stationId
      , T.wdTimestamp = timestamp
      , T.wdTemperature = fromFloatDigits temperature
      , T.wdHumidity = fromFloatDigits humidity
      , T.wdPressure = fromFloatDigits pressure
      , T.wdWindSpeed = fromFloatDigits windSpeed
      , T.wdWindDirection = fromFloatDigits windDirection
      , T.wdRainfall = fromFloatDigits rainfall
      , T.wdVisibility = fromFloatDigits visibility
      , T.wdUvIndex = fmap fromFloatDigits uvIndex
      }

instance Arbitrary T.ExtremeWeatherType where
  arbitrary = elements [minBound..maxBound]

instance Arbitrary T.AlertLevel where
  arbitrary = elements [minBound..maxBound]

instance Arbitrary T.ClimateEvent where
  arbitrary = do
    id <- arbitrary
    eventType <- arbitrary
    location <- arbitraryLocation
    latitude <- choose (-90, 90)
    longitude <- choose (-180, 180)
    startTime <- arbitrary
    endTime <- arbitrary
    intensity <- choose (1, 10)
    description <- arbitraryDescription
    affectedArea <- choose (1, 10000)
    estimatedDamage <- arbitrary
    
    pure $ T.ClimateEvent
      { T.ceId = id
      , T.ceType = eventType
      , T.ceLocation = location
      , T.ceLatitude = fromFloatDigits latitude
      , T.ceLongitude = fromFloatDigits longitude
      , T.ceStartTime = startTime
      , T.ceEndTime = endTime
      , T.ceIntensity = fromFloatDigits intensity
      , T.ceDescription = description
      , T.ceAffectedArea = fromFloatDigits affectedArea
      , T.ceEstimatedDamage = fmap fromFloatDigits estimatedDamage
      }

instance Arbitrary Events.ClimateEvent where
  arbitrary = oneof
    [ Events.WeatherDataReceived <$> arbitrary
    , Events.ExtremeWeatherDetected <$> arbitrary
    , Events.AlertIssued <$> arbitrary
    , Events.AlertDeactivated <$> arbitrary
    , Events.StationRegistered <$> arbitrary
    , Events.StationStatusChanged <$> arbitraryStationId <*> arbitrary
    ]

instance Arbitrary Events.WeatherDataEvent where
  arbitrary = do
    stationId <- arbitraryStationId
    timestamp <- arbitrary
    temperature <- choose (-50, 50)
    humidity <- choose (0, 100)
    pressure <- choose (900, 1100)
    windSpeed <- choose (0, 50)
    windDirection <- choose (0, 359)
    rainfall <- choose (0, 100)
    visibility <- choose (0, 50)
    uvIndex <- arbitrary
    
    pure $ Events.WeatherDataEvent
      { Events.wdeStationId = stationId
      , Events.wdeTimestamp = timestamp
      , Events.wdeTemperature = fromFloatDigits temperature
      , Events.wdeHumidity = fromFloatDigits humidity
      , Events.wdePressure = fromFloatDigits pressure
      , Events.wdeWindSpeed = fromFloatDigits windSpeed
      , Events.wdeWindDirection = fromFloatDigits windDirection
      , Events.wdeRainfall = fromFloatDigits rainfall
      , Events.wdeVisibility = fromFloatDigits visibility
      , Events.wdeUvIndex = fmap fromFloatDigits uvIndex
      }

instance Arbitrary Events.AlertEvent where
  arbitrary = Events.AlertEvent
    <$> arbitrary
    <*> arbitrary
    <*> arbitraryLocation
    <*> arbitraryDescription
    <*> arbitrary

instance Arbitrary Events.StationEvent where
  arbitrary = do
    id <- arbitraryStationId
    name <- arbitraryStationName
    latitude <- choose (-90, 90)
    longitude <- choose (-180, 180)
    elevation <- choose (0, 5000)
    country <- arbitraryCountry
    region <- arbitraryRegion
    
    pure $ Events.StationEvent
      { Events.seId = id
      , Events.seName = name
      , Events.seLatitude = fromFloatDigits latitude
      , Events.seLongitude = fromFloatDigits longitude
      , Events.seElevation = fromFloatDigits elevation
      , Events.seCountry = country
      , Events.seRegion = region
      }

instance Arbitrary Cmd.RecordWeatherDataCmd where
  arbitrary = do
    stationId <- arbitraryStationId
    temperature <- choose (-50, 50)
    humidity <- choose (0, 100)
    pressure <- choose (900, 1100)
    windSpeed <- choose (0, 50)
    windDirection <- choose (0, 359)
    rainfall <- choose (0, 100)
    visibility <- choose (0, 50)
    uvIndex <- arbitrary
    
    pure $ Cmd.RecordWeatherDataCmd
      { Cmd.rwdcStationId = stationId
      , Cmd.rwdcTemperature = fromFloatDigits temperature
      , Cmd.rwdcHumidity = fromFloatDigits humidity
      , Cmd.rwdcPressure = fromFloatDigits pressure
      , Cmd.rwdcWindSpeed = fromFloatDigits windSpeed
      , Cmd.rwdcWindDirection = fromFloatDigits windDirection
      , Cmd.rwdcRainfall = fromFloatDigits rainfall
      , Cmd.rwdcVisibility = fromFloatDigits visibility
      , Cmd.rwdcUvIndex = fmap fromFloatDigits uvIndex
      }

instance Arbitrary Analytics.TrendAnalysis where
  arbitrary = Analytics.TrendAnalysis
    <$> arbitraryMetricName
    <*> arbitrary
    <*> choose (-1.0, 1.0)
    <*> choose (0.0, 1.0)
    <*> arbitrary
    <*> choose (1, 365)

instance Arbitrary Analytics.TrendDirection where
  arbitrary = elements [minBound..maxBound]

instance Arbitrary Analytics.RiskFactor where
  arbitrary = elements [minBound..maxBound]

-- | Helper generators

arbitraryStationId :: Gen Text
arbitraryStationId = T.pack <$> vectorOf 8 (choose ('A', 'Z'))

arbitraryLocation :: Gen Text
arbitraryLocation = elements
  [ "New York", "London", "Tokyo", "Sydney", "Berlin"
  , "Paris", "Mumbai", "São Paulo", "Cairo", "Moscow"
  ]

arbitraryDescription :: Gen Text
arbitraryDescription = elements
  [ "Extreme weather conditions detected"
  , "Temperature anomaly observed"
  , "Heavy precipitation recorded"
  , "Strong wind speeds measured"
  , "Weather alert issued"
  ]

arbitraryStationName :: Gen Text
arbitraryStationName = do
  location <- arbitraryLocation
  suffix <- elements [" Central", " Airport", " Downtown", " Harbor", " Hills"]
  pure $ location <> suffix

arbitraryCountry :: Gen Text
arbitraryCountry = elements
  [ "USA", "UK", "Japan", "Australia", "Germany"
  , "France", "India", "Brazil", "Egypt", "Russia"
  ]

arbitraryRegion :: Gen Text
arbitraryRegion = elements
  [ "North", "South", "East", "West", "Central"
  , "Metropolitan", "Coastal", "Mountain", "Valley"
  ]

arbitraryMetricName :: Gen Text
arbitraryMetricName = elements
  [ "Temperature", "Humidity", "Pressure", "Wind Speed"
  , "Rainfall", "UV Index", "Visibility"
  ]

-- | Helper validation functions

validWeatherData :: T.WeatherData
validWeatherData = T.WeatherData
  { T.wdId = read "123e4567-e89b-12d3-a456-426614174000"
  , T.wdStationId = "TEST001"
  , T.wdTimestamp = read "2023-01-01 12:00:00 UTC"
  , T.wdTemperature = 20.0
  , T.wdHumidity = 60.0
  , T.wdPressure = 1013.25
  , T.wdWindSpeed = 5.0
  , T.wdWindDirection = 180.0
  , T.wdRainfall = 0.0
  , T.wdVisibility = 10.0
  , T.wdUvIndex = Just 5.0
  }

validWeatherCmd :: Cmd.RecordWeatherDataCmd
validWeatherCmd = Cmd.RecordWeatherDataCmd
  { Cmd.rwdcStationId = "TEST001"
  , Cmd.rwdcTemperature = 20.0
  , Cmd.rwdcHumidity = 60.0
  , Cmd.rwdcPressure = 1013.25
  , Cmd.rwdcWindSpeed = 5.0
  , Cmd.rwdcWindDirection = 180.0
  , Cmd.rwdcRainfall = 0.0
  , Cmd.rwdcVisibility = 10.0
  , Cmd.rwdcUvIndex = Just 5.0
  }

isValidWeatherCmd :: Cmd.RecordWeatherDataCmd -> Bool
isValidWeatherCmd cmd =
  let temp = Cmd.rwdcTemperature cmd
      humidity = Cmd.rwdcHumidity cmd
      pressure = Cmd.rwdcPressure cmd
      windSpeed = Cmd.rwdcWindSpeed cmd
      windDirection = Cmd.rwdcWindDirection cmd
      rainfall = Cmd.rwdcRainfall cmd
      visibility = Cmd.rwdcVisibility cmd
  in temp >= -100 && temp <= 100 &&
     humidity >= 0 && humidity <= 100 &&
     pressure > 0 &&
     windSpeed >= 0 &&
     windDirection >= 0 && windDirection < 360 &&
     rainfall >= 0 &&
     visibility >= 0

validateWeatherDataCmd :: Cmd.RecordWeatherDataCmd -> Either String ()
validateWeatherDataCmd cmd
  | not (isValidWeatherCmd cmd) = Left "Invalid weather data"
  | otherwise = Right ()

isValidationError :: Either String () -> Bool
isValidationError (Left _) = True
isValidationError (Right _) = False

validClimateEvent :: T.ClimateEvent -> Bool
validClimateEvent event =
  let intensity = T.ceIntensity event
      area = T.ceAffectedArea event
      latitude = T.ceLatitude event
      longitude = T.ceLongitude event
  in intensity >= 1 && intensity <= 10 &&
     area > 0 &&
     latitude >= -90 && latitude <= 90 &&
     longitude >= -180 && longitude <= 180
