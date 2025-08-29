module ClimateMonitor.Services.Analytics
  ( -- * Analytics Operations
    AnalyticsService (..)
  , createAnalyticsService
  
  -- * Climate Analysis
  , calculateTemperatureTrends
  , analyzeExtremeWeatherPatterns
  , generateClimateReport
  
  -- * Statistical Analysis
  , computeWeatherStatistics
  , detectAnomalies
  , predictWeatherTrends
  
  -- * Risk Assessment
  , assessClimateRisk
  , calculateDamageEstimates
  , generateEarlyWarnings
  
  -- * Report Types
  , ClimateReport (..)
  , WeatherStatistics (..)
  , ClimateRisk (..)
  , TrendAnalysis (..)
  ) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.List (sortBy, groupBy)
import Data.Ord (comparing)
import Data.Scientific (Scientific, toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, diffUTCTime, addUTCTime)
import Data.UUID (UUID)
import Database.PostgreSQL.Simple (Connection)
import GHC.Generics (Generic)
import Data.Aeson (FromJSON, ToJSON)

import qualified ClimateMonitor.Types as T
import qualified ClimateMonitor.Database.Queries as Q

-- | Analytics service for climate data analysis
data AnalyticsService = AnalyticsService
  { asConnection :: Connection
  , asConfig :: AnalyticsConfig
  } deriving (Generic)

-- | Analytics configuration
data AnalyticsConfig = AnalyticsConfig
  { acTemperatureThreshold :: Scientific  -- Extreme temperature threshold
  , acWindSpeedThreshold :: Scientific    -- Extreme wind speed threshold
  , acRainfallThreshold :: Scientific     -- Heavy rainfall threshold
  , acAnomalyDetectionWindow :: Int       -- Days for anomaly detection
  , acTrendAnalysisWindow :: Int          -- Days for trend analysis
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Climate analysis report
data ClimateReport = ClimateReport
  { crReportId :: UUID
  , crGeneratedAt :: UTCTime
  , crPeriodStart :: UTCTime
  , crPeriodEnd :: UTCTime
  , crSummary :: Text
  , crTemperatureTrends :: TrendAnalysis
  , crExtremeEvents :: [T.ClimateEvent]
  , crRiskAssessment :: ClimateRisk
  , crRecommendations :: [Text]
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Weather statistics for a given period
data WeatherStatistics = WeatherStatistics
  { wsStationId :: Text
  , wsPeriodStart :: UTCTime
  , wsPeriodEnd :: UTCTime
  , wsTemperatureAvg :: Scientific
  , wsTemperatureMin :: Scientific
  , wsTemperatureMax :: Scientific
  , wsHumidityAvg :: Scientific
  , wsPressureAvg :: Scientific
  , wsWindSpeedAvg :: Scientific
  , wsWindSpeedMax :: Scientific
  , wsRainfallTotal :: Scientific
  , wsDataPoints :: Int
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Climate risk assessment
data ClimateRisk = ClimateRisk
  { crRiskLevel :: RiskLevel
  , crRiskFactors :: [RiskFactor]
  , crProbability :: Scientific  -- 0.0 to 1.0
  , crImpactScore :: Scientific  -- 1.0 to 10.0
  , crEstimatedDamage :: Maybe Scientific  -- USD
  , crMitigationStrategies :: [Text]
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Risk levels
data RiskLevel
  = LowRisk
  | ModerateRisk
  | HighRisk
  | CriticalRisk
  deriving (Eq, Show, Generic, FromJSON, ToJSON, Enum, Bounded, Ord)

-- | Risk factors
data RiskFactor
  = ExtremeTemperature
  | HighWinds
  | HeavyRainfall
  | Drought
  | FloodRisk
  | InfrastructureVulnerability
  | PopulationDensity
  deriving (Eq, Show, Generic, FromJSON, ToJSON, Enum, Bounded)

-- | Trend analysis results
data TrendAnalysis = TrendAnalysis
  { taMetric :: Text
  , taTrendDirection :: TrendDirection
  , taTrendStrength :: Scientific  -- -1.0 to 1.0
  , taConfidenceLevel :: Scientific  -- 0.0 to 1.0
  , taProjectedChange :: Scientific
  , taTimeframe :: Int  -- Days
  } deriving (Eq, Show, Generic, FromJSON, ToJSON)

-- | Trend directions
data TrendDirection
  = Increasing
  | Decreasing
  | Stable
  | Volatile
  deriving (Eq, Show, Generic, FromJSON, ToJSON, Enum, Bounded)

-- | Create analytics service
createAnalyticsService :: Connection -> AnalyticsService
createAnalyticsService conn = AnalyticsService
  { asConnection = conn
  , asConfig = defaultAnalyticsConfig
  }

-- | Default analytics configuration
defaultAnalyticsConfig :: AnalyticsConfig
defaultAnalyticsConfig = AnalyticsConfig
  { acTemperatureThreshold = 35.0  -- Celsius
  , acWindSpeedThreshold = 25.0    -- m/s
  , acRainfallThreshold = 25.0     -- mm/hour
  , acAnomalyDetectionWindow = 30  -- days
  , acTrendAnalysisWindow = 90     -- days
  }

-- | Calculate temperature trends for a location
calculateTemperatureTrends :: MonadIO m => AnalyticsService -> Text -> UTCTime -> UTCTime -> m TrendAnalysis
calculateTemperatureTrends service stationId startTime endTime = liftIO $ do
  -- Get temperature data for the period
  temperatureData <- Q.getTemperatureTrends (asConnection service) startTime endTime
  
  let temperatures = map snd temperatureData
      timePoints = map fst temperatureData
  
  if length temperatures < 2
    then pure $ TrendAnalysis
      { taMetric = "Temperature"
      , taTrendDirection = Stable
      , taTrendStrength = 0.0
      , taConfidenceLevel = 0.0
      , taProjectedChange = 0.0
      , taTimeframe = floor $ diffUTCTime endTime startTime / (24 * 3600)
      }
    else do
      -- Calculate linear regression
      let (slope, confidence) = calculateLinearRegression (zip (map fromEnum timePoints) (map toRealFloat temperatures))
          direction = if slope > 0.1 then Increasing
                     else if slope < -0.1 then Decreasing
                     else Stable
          strength = min 1.0 $ abs slope / 10.0  -- Normalize slope
          projectedChange = slope * 30  -- 30-day projection
      
      pure $ TrendAnalysis
        { taMetric = "Temperature (°C)"
        , taTrendDirection = direction
        , taTrendStrength = realToFrac strength
        , taConfidenceLevel = realToFrac confidence
        , taProjectedChange = realToFrac projectedChange
        , taTimeframe = floor $ diffUTCTime endTime startTime / (24 * 3600)
        }

-- | Analyze extreme weather patterns
analyzeExtremeWeatherPatterns :: MonadIO m => AnalyticsService -> UTCTime -> UTCTime -> m [(T.ExtremeWeatherType, Int, Scientific)]
analyzeExtremeWeatherPatterns service startTime endTime = liftIO $ do
  events <- Q.getExtremeWeatherStats (asConnection service) startTime endTime
  
  -- Group by event type and calculate statistics
  let groupedEvents = groupBy (\(t1, _) (t2, _) -> t1 == t2) $ sortBy (comparing fst) events
      eventStats = map analyzeEventGroup groupedEvents
  
  pure eventStats
  where
    analyzeEventGroup :: [(Text, Int)] -> (T.ExtremeWeatherType, Int, Scientific)
    analyzeEventGroup group@((eventTypeStr, _):_) =
      let eventType = read $ T.unpack eventTypeStr
          totalCount = sum $ map snd group
          avgIntensity = fromIntegral totalCount / fromIntegral (length group)
      in (eventType, totalCount, realToFrac avgIntensity)
    analyzeEventGroup [] = (T.Hurricane, 0, 0.0)

-- | Generate comprehensive climate report
generateClimateReport :: MonadIO m => AnalyticsService -> UTCTime -> UTCTime -> m ClimateReport
generateClimateReport service startTime endTime = liftIO $ do
  reportId <- Data.UUID.V4.nextRandom
  now <- Data.Time.getCurrentTime
  
  -- Get temperature trends
  -- For simplicity, using a dummy station ID - in real implementation, would analyze all stations
  tempTrends <- calculateTemperatureTrends service "DEFAULT" startTime endTime
  
  -- Get extreme events
  extremeEvents <- Q.getClimateEvents (asConnection service) 0 100
  let relevantEvents = filter (\e -> Q._ceStartTime e >= startTime && Q._ceStartTime e <= endTime) extremeEvents
      apiEvents = map convertClimateEvent relevantEvents
  
  -- Assess climate risk
  riskAssessment <- assessClimateRisk service apiEvents
  
  -- Generate summary and recommendations
  let summary = generateSummary tempTrends apiEvents
      recommendations = generateRecommendations riskAssessment
  
  pure $ ClimateReport
    { crReportId = reportId
    , crGeneratedAt = now
    , crPeriodStart = startTime
    , crPeriodEnd = endTime
    , crSummary = summary
    , crTemperatureTrends = tempTrends
    , crExtremeEvents = apiEvents
    , crRiskAssessment = riskAssessment
    , crRecommendations = recommendations
    }

-- | Compute weather statistics for a station
computeWeatherStatistics :: MonadIO m => AnalyticsService -> Text -> UTCTime -> UTCTime -> m (Maybe WeatherStatistics)
computeWeatherStatistics service stationId startTime endTime = liftIO $ do
  maybeStats <- Q.getStationStatistics (asConnection service) stationId startTime endTime
  
  case maybeStats of
    Nothing -> pure Nothing
    Just (avgTemp, avgHumidity, avgPressure) -> do
      -- Get additional data for more comprehensive statistics
      weatherData <- Q.getWeatherDataByStation (asConnection service) stationId 1000
      let relevantData = filter (\wd -> Q._wdTimestamp wd >= startTime && Q._wdTimestamp wd <= endTime) weatherData
      
      if null relevantData
        then pure Nothing
        else do
          let temperatures = map Q._wdTemperature relevantData
              windSpeeds = map Q._wdWindSpeed relevantData
              rainfall = map Q._wdRainfall relevantData
              
              tempMin = minimum temperatures
              tempMax = maximum temperatures
              windSpeedMax = maximum windSpeeds
              rainfallTotal = sum rainfall
              dataPoints = length relevantData
          
          pure $ Just $ WeatherStatistics
            { wsStationId = stationId
            , wsPeriodStart = startTime
            , wsPeriodEnd = endTime
            , wsTemperatureAvg = avgTemp
            , wsTemperatureMin = tempMin
            , wsTemperatureMax = tempMax
            , wsHumidityAvg = avgHumidity
            , wsPressureAvg = avgPressure
            , wsWindSpeedAvg = sum windSpeeds / fromIntegral (length windSpeeds)
            , wsWindSpeedMax = windSpeedMax
            , wsRainfallTotal = rainfallTotal
            , wsDataPoints = dataPoints
            }

-- | Detect weather anomalies
detectAnomalies :: MonadIO m => AnalyticsService -> Text -> UTCTime -> UTCTime -> m [T.WeatherData]
detectAnomalies service stationId startTime endTime = liftIO $ do
  weatherData <- Q.getWeatherDataByStation (asConnection service) stationId 1000
  let relevantData = filter (\wd -> Q._wdTimestamp wd >= startTime && Q._wdTimestamp wd <= endTime) weatherData
  
  if length relevantData < 10
    then pure []
    else do
      let temperatures = map Q._wdTemperature relevantData
          windSpeeds = map Q._wdWindSpeed relevantData
          
          tempMean = sum temperatures / fromIntegral (length temperatures)
          tempStdDev = sqrt $ sum (map (\t -> (t - tempMean) ** 2) temperatures) / fromIntegral (length temperatures)
          
          windMean = sum windSpeeds / fromIntegral (length windSpeeds)
          windStdDev = sqrt $ sum (map (\w -> (w - windMean) ** 2) windSpeeds) / fromIntegral (length windSpeeds)
          
          -- Detect outliers (values beyond 2 standard deviations)
          anomalies = filter (isAnomaly tempMean tempStdDev windMean windStdDev) relevantData
      
      pure $ map convertWeatherData anomalies
  where
    isAnomaly tempMean tempStdDev windMean windStdDev wd =
      let temp = Q._wdTemperature wd
          wind = Q._wdWindSpeed wd
          tempZScore = abs (temp - tempMean) / tempStdDev
          windZScore = abs (wind - windMean) / windStdDev
      in tempZScore > 2.0 || windZScore > 2.0

-- | Predict weather trends using simple linear regression
predictWeatherTrends :: MonadIO m => AnalyticsService -> Text -> Int -> m [TrendAnalysis]
predictWeatherTrends service stationId days = liftIO $ do
  endTime <- Data.Time.getCurrentTime
  let startTime = addUTCTime (fromIntegral $ -days * 24 * 3600) endTime
  
  -- Analyze temperature trends
  tempTrends <- calculateTemperatureTrends service stationId startTime endTime
  
  -- For a complete implementation, would analyze other metrics too
  pure [tempTrends]

-- | Assess climate risk based on events and conditions
assessClimateRisk :: MonadIO m => AnalyticsService -> [T.ClimateEvent] -> m ClimateRisk
assessClimateRisk _service events = liftIO $ do
  let riskFactors = identifyRiskFactors events
      riskLevel = calculateRiskLevel riskFactors events
      probability = calculateProbability events
      impactScore = calculateImpactScore events
      estimatedDamage = calculateEstimatedDamage events
      mitigationStrategies = generateMitigationStrategies riskFactors
  
  pure $ ClimateRisk
    { crRiskLevel = riskLevel
    , crRiskFactors = riskFactors
    , crProbability = probability
    , crImpactScore = impactScore
    , crEstimatedDamage = estimatedDamage
    , crMitigationStrategies = mitigationStrategies
    }

-- | Calculate damage estimates based on historical data and event intensity
calculateDamageEstimates :: [T.ClimateEvent] -> Scientific
calculateDamageEstimates events = 
  sum $ map estimateEventDamage events
  where
    estimateEventDamage event =
      let baseMultiplier = case T.ceType event of
            T.Hurricane -> 1000000  -- $1M base
            T.Flood -> 500000      -- $500K base
            T.Wildfire -> 2000000  -- $2M base
            T.Tornado -> 750000    -- $750K base
            T.Heatwave -> 100000   -- $100K base
            T.Drought -> 300000    -- $300K base
            T.Blizzard -> 200000   -- $200K base
            T.Earthquake -> 5000000 -- $5M base
          intensityMultiplier = T.ceIntensity event / 5.0
          areaMultiplier = T.ceAffectedArea event / 100.0
      in baseMultiplier * intensityMultiplier * areaMultiplier

-- | Generate early warnings based on current conditions
generateEarlyWarnings :: MonadIO m => AnalyticsService -> [T.WeatherData] -> m [T.ClimateAlert]
generateEarlyWarnings service weatherData = liftIO $ do
  let config = asConfig service
  alerts <- mapM (checkForWarnings config) weatherData
  pure $ concat alerts
  where
    checkForWarnings config wd = do
      let temp = T.wdTemperature wd
          windSpeed = T.wdWindSpeed wd
          rainfall = T.wdRainfall wd
          
      alerts <- sequence $ concat
        [ if temp > acTemperatureThreshold config
          then [createAlert T.Severe T.Heatwave "High temperature warning" (T.wdStationId wd)]
          else []
        , if windSpeed > acWindSpeedThreshold config
          then [createAlert T.Warning T.Hurricane "High wind warning" (T.wdStationId wd)]
          else []
        , if rainfall > acRainfallThreshold config
          then [createAlert T.Warning T.Flood "Heavy rainfall warning" (T.wdStationId wd)]
          else []
        ]
      
      pure alerts

-- Helper functions

-- | Simple linear regression calculation
calculateLinearRegression :: [(Double, Double)] -> (Double, Double)
calculateLinearRegression points =
  let n = fromIntegral $ length points
      sumX = sum $ map fst points
      sumY = sum $ map snd points
      sumXY = sum $ zipWith (*) (map fst points) (map snd points)
      sumXX = sum $ map ((**2) . fst) points
      
      slope = (n * sumXY - sumX * sumY) / (n * sumXX - sumX * sumX)
      
      -- Simple confidence measure based on R-squared
      meanY = sumY / n
      ssRes = sum $ map (\(x, y) -> (y - (slope * x)) ** 2) points
      ssTot = sum $ map (\(_, y) -> (y - meanY) ** 2) points
      rSquared = 1 - (ssRes / ssTot)
      
  in (slope, rSquared)

-- | Identify risk factors from events
identifyRiskFactors :: [T.ClimateEvent] -> [RiskFactor]
identifyRiskFactors events =
  let eventTypes = map T.ceType events
      factors = concat
        [ if any (`elem` [T.Heatwave, T.Blizzard]) eventTypes then [ExtremeTemperature] else []
        , if any (`elem` [T.Hurricane, T.Tornado]) eventTypes then [HighWinds] else []
        , if any (`elem` [T.Flood]) eventTypes then [HeavyRainfall, FloodRisk] else []
        , if any (`elem` [T.Drought]) eventTypes then [Drought] else []
        ]
  in Data.List.nub factors

-- | Calculate overall risk level
calculateRiskLevel :: [RiskFactor] -> [T.ClimateEvent] -> RiskLevel
calculateRiskLevel factors events
  | length factors >= 3 || any isHighImpactEvent events = CriticalRisk
  | length factors >= 2 || any isMediumImpactEvent events = HighRisk
  | length factors >= 1 || not (null events) = ModerateRisk
  | otherwise = LowRisk
  where
    isHighImpactEvent event = T.ceIntensity event >= 8.0
    isMediumImpactEvent event = T.ceIntensity event >= 5.0

-- | Calculate probability of future events
calculateProbability :: [T.ClimateEvent] -> Scientific
calculateProbability events =
  let recentEvents = length events
      -- Simple probability based on recent event frequency
      baseProbability = min 0.9 $ fromIntegral recentEvents * 0.1
  in realToFrac baseProbability

-- | Calculate impact score
calculateImpactScore :: [T.ClimateEvent] -> Scientific
calculateImpactScore events =
  let avgIntensity = if null events 
                    then 0.0 
                    else sum (map T.ceIntensity events) / fromIntegral (length events)
      totalArea = sum (map T.ceAffectedArea events)
      areaFactor = min 5.0 $ totalArea / 1000.0  -- Normalize by 1000 km²
  in min 10.0 $ avgIntensity + areaFactor

-- | Calculate estimated damage
calculateEstimatedDamage :: [T.ClimateEvent] -> Maybe Scientific
calculateEstimatedDamage events =
  if null events
    then Nothing
    else Just $ calculateDamageEstimates events

-- | Generate mitigation strategies
generateMitigationStrategies :: [RiskFactor] -> [Text]
generateMitigationStrategies factors = concat
  [ if ExtremeTemperature `elem` factors 
    then ["Implement cooling centers", "Improve building insulation", "Plant urban trees"] 
    else []
  , if HighWinds `elem` factors 
    then ["Secure outdoor objects", "Reinforce building structures", "Trim trees near power lines"] 
    else []
  , if FloodRisk `elem` factors 
    then ["Improve drainage systems", "Create flood barriers", "Develop evacuation plans"] 
    else []
  , if Drought `elem` factors 
    then ["Implement water conservation", "Develop drought-resistant crops", "Create water reserves"] 
    else []
  ]

-- | Generate report summary
generateSummary :: TrendAnalysis -> [T.ClimateEvent] -> Text
generateSummary trends events =
  let trendDesc = case taTrendDirection trends of
        Increasing -> "increasing"
        Decreasing -> "decreasing"
        Stable -> "stable"
        Volatile -> "volatile"
      eventCount = length events
      eventDesc = if eventCount == 0 
                 then "No extreme weather events recorded"
                 else T.pack (show eventCount) <> " extreme weather events recorded"
  in T.concat
    [ "Climate analysis shows ", trendDesc, " temperature trends. "
    , eventDesc, " during the analysis period. "
    , "Confidence level: ", T.pack (show $ floor $ taConfidenceLevel trends * 100), "%"
    ]

-- | Generate recommendations based on risk assessment
generateRecommendations :: ClimateRisk -> [Text]
generateRecommendations risk =
  let baseRecommendations = case crRiskLevel risk of
        LowRisk -> ["Continue monitoring conditions", "Maintain preparedness plans"]
        ModerateRisk -> ["Review emergency procedures", "Check infrastructure resilience"]
        HighRisk -> ["Activate monitoring protocols", "Prepare emergency resources"]
        CriticalRisk -> ["Consider evacuation planning", "Deploy emergency response teams"]
  in baseRecommendations ++ crMitigationStrategies risk

-- | Create climate alert
createAlert :: T.AlertLevel -> T.ExtremeWeatherType -> Text -> Text -> IO T.ClimateAlert
createAlert level alertType message location = do
  alertId <- Data.UUID.V4.nextRandom
  now <- Data.Time.getCurrentTime
  let validUntil = addUTCTime (24 * 3600) now  -- Valid for 24 hours
  
  pure $ T.ClimateAlert
    { T.caId = alertId
    , T.caLevel = level
    , T.caType = alertType
    , T.caLocation = location
    , T.caMessage = message
    , T.caIssuedAt = now
    , T.caValidUntil = validUntil
    , T.caActive = True
    }

-- | Convert database types to API types
convertClimateEvent :: Q.ClimateEvent -> T.ClimateEvent
convertClimateEvent ce = T.ClimateEvent
  { T.ceId = Q._ceId ce
  , T.ceType = read (Q._ceType ce)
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

-- Required imports
import qualified Data.UUID.V4
import qualified Data.Time
import qualified Data.List
