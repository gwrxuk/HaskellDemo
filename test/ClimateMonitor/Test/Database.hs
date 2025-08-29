module ClimateMonitor.Test.Database where

import Test.Hspec
import Test.QuickCheck
import Control.Monad.IO.Class (liftIO)
import Database.PostgreSQL.Simple (Connection, withTransaction)
import Data.Time (getCurrentTime)
import Data.UUID.V4 (nextRandom)

import qualified ClimateMonitor.Database.Schema as Schema
import qualified ClimateMonitor.Database.Queries as Q
import qualified ClimateMonitor.Types as T

-- | Database test suite
spec :: Spec
spec = describe "Database Operations" $ do
  weatherDataDatabaseTests
  climateEventsDatabaseTests
  weatherStationsDatabaseTests
  alertsDatabaseTests

-- | Weather data database tests
weatherDataDatabaseTests :: Spec
weatherDataDatabaseTests = describe "Weather Data Database" $ do
  it "should insert and retrieve weather data" $ \conn -> do
    weatherData <- generateTestWeatherData
    
    -- Insert weather data
    Q.insertWeatherData conn weatherData
    
    -- Retrieve weather data
    retrieved <- Q.getWeatherDataByStation conn (T.wdStationId weatherData) 1
    
    length retrieved `shouldBe` 1
    head retrieved `shouldSatisfy` \wd -> 
      Q._wdStationId wd == T.wdStationId weatherData

  it "should handle pagination correctly" $ \conn -> do
    -- Insert multiple weather data records
    weatherDataList <- replicateM 10 generateTestWeatherData
    mapM_ (Q.insertWeatherData conn) weatherDataList
    
    -- Test pagination
    page1 <- Q.getWeatherData conn 0 5
    page2 <- Q.getWeatherData conn 5 5
    
    length page1 `shouldBe` 5
    length page2 `shouldBe` 5
    
    -- Ensure no duplicates between pages
    let ids1 = map Q._wdId page1
        ids2 = map Q._wdId page2
    length (ids1 `intersect` ids2) `shouldBe` 0

  it "should filter by time range correctly" $ \conn -> do
    now <- getCurrentTime
    let startTime = addUTCTime (-3600) now  -- 1 hour ago
        endTime = addUTCTime 3600 now       -- 1 hour from now
        pastTime = addUTCTime (-7200) now   -- 2 hours ago
        futureTime = addUTCTime 7200 now    -- 2 hours from now
    
    -- Insert weather data at different times
    weatherInRange <- generateTestWeatherDataAt now
    weatherBefore <- generateTestWeatherDataAt pastTime
    weatherAfter <- generateTestWeatherDataAt futureTime
    
    mapM_ (Q.insertWeatherData conn) [weatherInRange, weatherBefore, weatherAfter]
    
    -- Query for data in range
    results <- Q.getWeatherDataInTimeRange conn startTime endTime
    
    length results `shouldBe` 1
    Q._wdId (head results) `shouldBe` T.wdId weatherInRange

-- | Climate events database tests
climateEventsDatabaseTests :: Spec
climateEventsDatabaseTests = describe "Climate Events Database" $ do
  it "should insert and retrieve climate events" $ \conn -> do
    climateEvent <- generateTestClimateEvent
    
    Q.insertClimateEvent conn climateEvent
    
    retrieved <- Q.getClimateEvents conn 0 10
    
    length retrieved `shouldSatisfy` (>= 1)
    retrieved `shouldSatisfy` any (\ce -> Q._ceId ce == T.ceId climateEvent)

  it "should filter events by type correctly" $ \conn -> do
    hurricaneEvent <- generateTestClimateEventOfType T.Hurricane
    floodEvent <- generateTestClimateEventOfType T.Flood
    
    Q.insertClimateEvent conn hurricaneEvent
    Q.insertClimateEvent conn floodEvent
    
    hurricaneResults <- Q.getClimateEventsByType conn T.Hurricane
    floodResults <- Q.getClimateEventsByType conn T.Flood
    
    hurricaneResults `shouldSatisfy` any (\ce -> Q._ceId ce == T.ceId hurricaneEvent)
    floodResults `shouldSatisfy` any (\ce -> Q._ceId ce == T.ceId floodEvent)

  it "should identify active events correctly" $ \conn -> do
    now <- getCurrentTime
    activeEvent <- generateTestClimateEvent { T.ceEndTime = Nothing }
    endedEvent <- generateTestClimateEvent { T.ceEndTime = Just (addUTCTime (-3600) now) }
    
    Q.insertClimateEvent conn activeEvent
    Q.insertClimateEvent conn endedEvent
    
    activeResults <- Q.getActiveClimateEvents conn
    
    activeResults `shouldSatisfy` any (\ce -> Q._ceId ce == T.ceId activeEvent)
    activeResults `shouldSatisfy` not . any (\ce -> Q._ceId ce == T.ceId endedEvent)

-- | Weather stations database tests
weatherStationsDatabaseTests :: Spec
weatherStationsDatabaseTests = describe "Weather Stations Database" $ do
  it "should insert and retrieve weather stations" $ \conn -> do
    station <- generateTestWeatherStation
    
    Q.insertWeatherStation conn station
    
    retrieved <- Q.getWeatherStationById conn (T.wsId station)
    
    retrieved `shouldSatisfy` isJust
    let Just retrievedStation = retrieved
    Q._wsId retrievedStation `shouldBe` T.wsId station
    Q._wsName retrievedStation `shouldBe` T.wsName station

  it "should update station status correctly" $ \conn -> do
    station <- generateTestWeatherStation { T.wsActive = True }
    
    Q.insertWeatherStation conn station
    Q.updateWeatherStationStatus conn (T.wsId station) False
    
    updated <- Q.getWeatherStationById conn (T.wsId station)
    
    updated `shouldSatisfy` isJust
    let Just updatedStation = updated
    Q._wsActive updatedStation `shouldBe` False

  it "should filter active stations correctly" $ \conn -> do
    activeStation <- generateTestWeatherStation { T.wsActive = True }
    inactiveStation <- generateTestWeatherStation { T.wsActive = False }
    
    Q.insertWeatherStation conn activeStation
    Q.insertWeatherStation conn inactiveStation
    
    activeStations <- Q.getActiveWeatherStations conn
    allStations <- Q.getWeatherStations conn
    
    length allStations `shouldSatisfy` (>= 2)
    activeStations `shouldSatisfy` all Q._wsActive
    activeStations `shouldSatisfy` any (\ws -> Q._wsId ws == T.wsId activeStation)
    activeStations `shouldSatisfy` not . any (\ws -> Q._wsId ws == T.wsId inactiveStation)

-- | Alerts database tests
alertsDatabaseTests :: Spec
alertsDatabaseTests = describe "Climate Alerts Database" $ do
  it "should insert and retrieve alerts" $ \conn -> do
    alert <- generateTestClimateAlert
    
    Q.insertClimateAlert conn alert
    
    activeAlerts <- Q.getActiveAlerts conn
    
    activeAlerts `shouldSatisfy` any (\ca -> Q._caId ca == T.caId alert)

  it "should deactivate alerts correctly" $ \conn -> do
    alert <- generateTestClimateAlert { T.caActive = True }
    
    Q.insertClimateAlert conn alert
    Q.deactivateAlert conn (T.caId alert)
    
    activeAlerts <- Q.getActiveAlerts conn
    
    activeAlerts `shouldSatisfy` not . any (\ca -> Q._caId ca == T.caId alert)

  it "should filter alerts by level correctly" $ \conn -> do
    criticalAlert <- generateTestClimateAlert { T.caLevel = T.Critical }
    warningAlert <- generateTestClimateAlert { T.caLevel = T.Warning }
    
    Q.insertClimateAlert conn criticalAlert
    Q.insertClimateAlert conn warningAlert
    
    criticalAlerts <- Q.getAlertsByLevel conn T.Critical
    warningAlerts <- Q.getAlertsByLevel conn T.Warning
    
    criticalAlerts `shouldSatisfy` any (\ca -> Q._caId ca == T.caId criticalAlert)
    warningAlerts `shouldSatisfy` any (\ca -> Q._caId ca == T.caId warningAlert)

  it "should cleanup expired alerts" $ \conn -> do
    now <- getCurrentTime
    let pastTime = addUTCTime (-3600) now  -- 1 hour ago
        futureTime = addUTCTime 3600 now   -- 1 hour from now
    
    expiredAlert <- generateTestClimateAlert 
      { T.caActive = True
      , T.caValidUntil = pastTime
      }
    validAlert <- generateTestClimateAlert 
      { T.caActive = True
      , T.caValidUntil = futureTime
      }
    
    Q.insertClimateAlert conn expiredAlert
    Q.insertClimateAlert conn validAlert
    
    cleanedCount <- Q.cleanupExpiredAlerts conn
    activeAlerts <- Q.getActiveAlerts conn
    
    cleanedCount `shouldSatisfy` (>= 1)
    activeAlerts `shouldSatisfy` any (\ca -> Q._caId ca == T.caId validAlert)
    activeAlerts `shouldSatisfy` not . any (\ca -> Q._caId ca == T.caId expiredAlert)

-- | Helper functions for generating test data

generateTestWeatherData :: IO T.WeatherData
generateTestWeatherData = do
  id <- nextRandom
  now <- getCurrentTime
  pure $ T.WeatherData
    { T.wdId = id
    , T.wdStationId = "TEST001"
    , T.wdTimestamp = now
    , T.wdTemperature = 22.5
    , T.wdHumidity = 65.0
    , T.wdPressure = 1013.25
    , T.wdWindSpeed = 3.2
    , T.wdWindDirection = 180.0
    , T.wdRainfall = 0.0
    , T.wdVisibility = 10.0
    , T.wdUvIndex = Just 5.0
    }

generateTestWeatherDataAt :: UTCTime -> IO T.WeatherData
generateTestWeatherDataAt timestamp = do
  baseData <- generateTestWeatherData
  pure $ baseData { T.wdTimestamp = timestamp }

generateTestClimateEvent :: IO T.ClimateEvent
generateTestClimateEvent = do
  id <- nextRandom
  now <- getCurrentTime
  pure $ T.ClimateEvent
    { T.ceId = id
    , T.ceType = T.Hurricane
    , T.ceLocation = "Test Location"
    , T.ceLatitude = 40.7128
    , T.ceLongitude = -74.0060
    , T.ceStartTime = now
    , T.ceEndTime = Nothing
    , T.ceIntensity = 7.5
    , T.ceDescription = "Test hurricane event"
    , T.ceAffectedArea = 500.0
    , T.ceEstimatedDamage = Just 1000000.0
    }

generateTestClimateEventOfType :: T.ExtremeWeatherType -> IO T.ClimateEvent
generateTestClimateEventOfType eventType = do
  baseEvent <- generateTestClimateEvent
  pure $ baseEvent { T.ceType = eventType }

generateTestWeatherStation :: IO T.WeatherStation
generateTestWeatherStation = do
  now <- getCurrentTime
  stationId <- T.pack . take 8 . show <$> nextRandom
  pure $ T.WeatherStation
    { T.wsId = stationId
    , T.wsName = "Test Weather Station"
    , T.wsLatitude = 40.7128
    , T.wsLongitude = -74.0060
    , T.wsElevation = 10.0
    , T.wsCountry = "USA"
    , T.wsRegion = "Northeast"
    , T.wsActive = True
    , T.wsInstallationDate = now
    }

generateTestClimateAlert :: IO T.ClimateAlert
generateTestClimateAlert = do
  id <- nextRandom
  now <- getCurrentTime
  let validUntil = addUTCTime 3600 now  -- Valid for 1 hour
  pure $ T.ClimateAlert
    { T.caId = id
    , T.caLevel = T.Warning
    , T.caType = T.Hurricane
    , T.caLocation = "Test Location"
    , T.caMessage = "Test weather alert"
    , T.caIssuedAt = now
    , T.caValidUntil = validUntil
    , T.caActive = True
    }

-- Required imports
import Data.List (intersect)
import Data.Maybe (isJust)
import Data.Time (addUTCTime)
import Control.Monad (replicateM)
import qualified Data.Text as T
