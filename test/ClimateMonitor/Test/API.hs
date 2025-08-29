module ClimateMonitor.Test.API where

import Test.Hspec
import Test.Hspec.Wai
import Test.Hspec.Wai.JSON

import Data.Aeson (encode, decode)
import Network.HTTP.Types (status200, status201, status400, status404)
import Network.Wai.Test (SResponse)

import qualified ClimateMonitor.API as API
import qualified ClimateMonitor.Types as T

-- | API test suite
spec :: Spec
spec = describe "Climate Monitor API" $ do
  weatherDataAPITests
  climateEventsAPITests
  weatherStationsAPITests
  alertsAPITests
  healthAPITests

-- | Weather Data API tests
weatherDataAPITests :: Spec
weatherDataAPITests = describe "Weather Data API" $ do
  describe "GET /api/v1/weather" $ do
    it "should return weather data" $ do
      get "/api/v1/weather" `shouldRespondWith` 200

    it "should support pagination" $ do
      get "/api/v1/weather?limit=10&offset=0" `shouldRespondWith` 200

    it "should support station filtering" $ do
      get "/api/v1/weather?station=TEST001" `shouldRespondWith` 200

    it "should support time range filtering" $ do
      get "/api/v1/weather?start=2023-01-01T00:00:00Z&end=2023-12-31T23:59:59Z" 
        `shouldRespondWith` 200

  describe "POST /api/v1/weather" $ do
    it "should accept valid weather data" $ do
      let weatherData = validWeatherData
      post "/api/v1/weather" (encode weatherData) `shouldRespondWith` 204

    it "should reject invalid weather data" $ do
      let invalidData = validWeatherData { T.wdTemperature = 200.0 }  -- Invalid temperature
      post "/api/v1/weather" (encode invalidData) `shouldRespondWith` 500

  describe "GET /api/v1/weather/latest" $ do
    it "should return latest weather data for all stations" $ do
      get "/api/v1/weather/latest" `shouldRespondWith` 200

  describe "GET /api/v1/weather/:stationId" $ do
    it "should return weather data for specific station" $ do
      get "/api/v1/weather/TEST001" `shouldRespondWith` 200

    it "should support limit parameter" $ do
      get "/api/v1/weather/TEST001?limit=5" `shouldRespondWith` 200

-- | Climate Events API tests
climateEventsAPITests :: Spec
climateEventsAPITests = describe "Climate Events API" $ do
  describe "GET /api/v1/events" $ do
    it "should return climate events" $ do
      get "/api/v1/events" `shouldRespondWith` 200

    it "should support pagination" $ do
      get "/api/v1/events?limit=10&offset=0" `shouldRespondWith` 200

  describe "GET /api/v1/events/active" $ do
    it "should return active climate events" $ do
      get "/api/v1/events/active" `shouldRespondWith` 200

  describe "GET /api/v1/events/type/:eventType" $ do
    it "should return events of specific type" $ do
      get "/api/v1/events/type/Hurricane" `shouldRespondWith` 200
      get "/api/v1/events/type/Flood" `shouldRespondWith` 200

  describe "GET /api/v1/events/location/:location" $ do
    it "should return events for specific location" $ do
      get "/api/v1/events/location/NewYork" `shouldRespondWith` 200

  describe "POST /api/v1/events" $ do
    it "should accept valid climate event" $ do
      let climateEvent = validClimateEvent
      post "/api/v1/events" (encode climateEvent) `shouldRespondWith` 204

-- | Weather Stations API tests
weatherStationsAPITests :: Spec
weatherStationsAPITests = describe "Weather Stations API" $ do
  describe "GET /api/v1/stations" $ do
    it "should return all weather stations" $ do
      get "/api/v1/stations" `shouldRespondWith` 200

  describe "GET /api/v1/stations/active" $ do
    it "should return active weather stations" $ do
      get "/api/v1/stations/active" `shouldRespondWith` 200

  describe "GET /api/v1/stations/:stationId" $ do
    it "should return specific weather station" $ do
      get "/api/v1/stations/TEST001" `shouldRespondWith` 200

    it "should return 404 for non-existent station" $ do
      get "/api/v1/stations/NONEXISTENT" `shouldRespondWith` 404

  describe "POST /api/v1/stations" $ do
    it "should accept valid weather station" $ do
      let station = validWeatherStation
      post "/api/v1/stations" (encode station) `shouldRespondWith` 204

    it "should reject invalid weather station" $ do
      let invalidStation = validWeatherStation { T.wsLatitude = 200.0 }  -- Invalid latitude
      post "/api/v1/stations" (encode invalidStation) `shouldRespondWith` 500

  describe "PUT /api/v1/stations/:stationId/status" $ do
    it "should update station status" $ do
      put "/api/v1/stations/TEST001/status" (encode True) `shouldRespondWith` 204
      put "/api/v1/stations/TEST001/status" (encode False) `shouldRespondWith` 204

-- | Alerts API tests
alertsAPITests :: Spec
alertsAPITests = describe "Alerts API" $ do
  describe "GET /api/v1/alerts" $ do
    it "should return active alerts" $ do
      get "/api/v1/alerts" `shouldRespondWith` 200

  describe "GET /api/v1/alerts/level/:level" $ do
    it "should return alerts of specific level" $ do
      get "/api/v1/alerts/level/Critical" `shouldRespondWith` 200
      get "/api/v1/alerts/level/Warning" `shouldRespondWith` 200

  describe "POST /api/v1/alerts" $ do
    it "should accept valid climate alert" $ do
      let alert = validClimateAlert
      post "/api/v1/alerts" (encode alert) `shouldRespondWith` 204

  describe "DELETE /api/v1/alerts/:alertId" $ do
    it "should deactivate alert" $ do
      let alertId = "123e4567-e89b-12d3-a456-426614174000"
      delete ("/api/v1/alerts/" ++ alertId) `shouldRespondWith` 204

-- | Health API tests
healthAPITests :: Spec
healthAPITests = describe "Health API" $ do
  describe "GET /api/v1/health" $ do
    it "should return health status" $ do
      get "/api/v1/health" `shouldRespondWith` 200
      get "/api/v1/health" `shouldRespondWith` "Climate Monitor API is healthy"

-- | Test data helpers

validWeatherData :: T.WeatherData
validWeatherData = T.WeatherData
  { T.wdId = read "123e4567-e89b-12d3-a456-426614174000"
  , T.wdStationId = "TEST001"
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

validClimateEvent :: T.ClimateEvent
validClimateEvent = T.ClimateEvent
  { T.ceId = read "123e4567-e89b-12d3-a456-426614174001"
  , T.ceType = T.Hurricane
  , T.ceLocation = "Test Location"
  , T.ceLatitude = 40.7128
  , T.ceLongitude = -74.0060
  , T.ceStartTime = read "2023-01-01 12:00:00 UTC"
  , T.ceEndTime = Nothing
  , T.ceIntensity = 7.5
  , T.ceDescription = "Test hurricane event"
  , T.ceAffectedArea = 500.0
  , T.ceEstimatedDamage = Just 1000000.0
  }

validWeatherStation :: T.WeatherStation
validWeatherStation = T.WeatherStation
  { T.wsId = "TEST001"
  , T.wsName = "Test Weather Station"
  , T.wsLatitude = 40.7128
  , T.wsLongitude = -74.0060
  , T.wsElevation = 10.0
  , T.wsCountry = "USA"
  , T.wsRegion = "Northeast"
  , T.wsActive = True
  , T.wsInstallationDate = read "2023-01-01 00:00:00 UTC"
  }

validClimateAlert :: T.ClimateAlert
validClimateAlert = T.ClimateAlert
  { T.caId = read "123e4567-e89b-12d3-a456-426614174002"
  , T.caLevel = T.Warning
  , T.caType = T.Hurricane
  , T.caLocation = "Test Location"
  , T.caMessage = "Test weather alert"
  , T.caIssuedAt = read "2023-01-01 12:00:00 UTC"
  , T.caValidUntil = read "2023-01-01 18:00:00 UTC"
  , T.caActive = True
  }
