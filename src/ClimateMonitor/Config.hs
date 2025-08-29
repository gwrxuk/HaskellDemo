module ClimateMonitor.Config
  ( -- * Configuration Loading
    loadConfig
  , loadConfigFromFile
  , loadConfigFromEnv
  
  -- * Database Connection
  , createDatabaseConnection
  , createConnectionPool
  
  -- * Configuration Validation
  , validateConfig
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON, eitherDecodeFileStrict)
import Data.Pool (Pool, createPool)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Database.PostgreSQL.Simple (Connection, connectPostgreSQL)
import qualified Database.PostgreSQL.Simple as PG
import System.Environment (lookupEnv)
import System.Exit (exitFailure)

import qualified ClimateMonitor.Types as T

-- | Load configuration from file or environment
loadConfig :: FilePath -> IO T.AppConfig
loadConfig configFile = do
  putStrLn $ "Loading configuration from: " <> configFile
  
  -- Try loading from file first, fall back to environment
  fileResult <- loadConfigFromFile configFile
  case fileResult of
    Right config -> do
      putStrLn "Configuration loaded from file"
      validateConfig config
      pure config
    Left fileErr -> do
      putStrLn $ "Failed to load config from file: " <> fileErr
      putStrLn "Trying to load from environment variables..."
      envResult <- loadConfigFromEnv
      case envResult of
        Right config -> do
          putStrLn "Configuration loaded from environment"
          validateConfig config
          pure config
        Left envErr -> do
          putStrLn $ "Failed to load config from environment: " <> envErr
          putStrLn "Configuration loading failed"
          exitFailure

-- | Load configuration from YAML file
loadConfigFromFile :: FilePath -> IO (Either String T.AppConfig)
loadConfigFromFile configFile = eitherDecodeFileStrict configFile

-- | Load configuration from environment variables
loadConfigFromEnv :: IO (Either String T.AppConfig)
loadConfigFromEnv = do
  -- Database configuration
  dbHost <- lookupEnvText "DB_HOST" "localhost"
  dbPort <- lookupEnvInt "DB_PORT" 5432
  dbName <- lookupEnvText "DB_NAME" "climate_monitor"
  dbUser <- lookupEnvText "DB_USER" "climate_user"
  dbPassword <- lookupEnvText "DB_PASSWORD" "climate_pass"
  dbPoolSize <- lookupEnvInt "DB_POOL_SIZE" 10
  
  -- Server configuration
  serverPort <- lookupEnvInt "PORT" 8080
  serverHost <- lookupEnvText "HOST" "0.0.0.0"
  logLevel <- lookupEnvText "LOG_LEVEL" "INFO"
  
  -- Weather API key
  weatherApiKey <- lookupEnvText "WEATHER_API_KEY" ""
  
  when (T.null weatherApiKey) $ do
    putStrLn "Warning: WEATHER_API_KEY not set"
  
  let dbConfig = T.DatabaseConfig
        { T.dbHost = dbHost
        , T.dbPort = dbPort
        , T.dbName = dbName
        , T.dbUser = dbUser
        , T.dbPassword = dbPassword
        , T.dbPoolSize = dbPoolSize
        }
      
      serverConfig = T.ServerConfig
        { T.scPort = serverPort
        , T.scHost = serverHost
        , T.scLogLevel = logLevel
        }
      
      appConfig = T.AppConfig
        { T.acDatabase = dbConfig
        , T.acServer = serverConfig
        , T.acWeatherApiKey = weatherApiKey
        }
  
  pure $ Right appConfig

-- | Helper to lookup environment variable with default
lookupEnvText :: String -> Text -> IO Text
lookupEnvText envVar defaultValue = do
  maybeValue <- lookupEnv envVar
  pure $ maybe defaultValue T.pack maybeValue

-- | Helper to lookup environment variable as Int with default
lookupEnvInt :: String -> Int -> IO Int
lookupEnvInt envVar defaultValue = do
  maybeValue <- lookupEnv envVar
  case maybeValue of
    Nothing -> pure defaultValue
    Just str -> case reads str of
      [(val, "")] -> pure val
      _ -> do
        putStrLn $ "Warning: Invalid integer value for " <> envVar <> ": " <> str
        pure defaultValue

-- | Create a single database connection
createDatabaseConnection :: T.DatabaseConfig -> IO Connection
createDatabaseConnection dbConfig = do
  let connString = T.encodeUtf8 $ T.concat
        [ "host=", T.dbHost dbConfig
        , " port=", T.pack . show $ T.dbPort dbConfig
        , " dbname=", T.dbName dbConfig
        , " user=", T.dbUser dbConfig
        , " password=", T.dbPassword dbConfig
        ]
  
  putStrLn $ "Connecting to database: " <> T.unpack (T.dbHost dbConfig) <> ":" <> show (T.dbPort dbConfig)
  conn <- connectPostgreSQL connString
  
  -- Test the connection
  [PG.Only result] <- PG.query_ conn "SELECT 1"
  if result == (1 :: Int)
    then do
      putStrLn "Database connection successful"
      pure conn
    else do
      putStrLn "Database connection test failed"
      exitFailure

-- | Create a connection pool
createConnectionPool :: T.DatabaseConfig -> IO (Pool Connection)
createConnectionPool dbConfig = do
  putStrLn $ "Creating connection pool with " <> show (T.dbPoolSize dbConfig) <> " connections"
  
  let connString = T.encodeUtf8 $ T.concat
        [ "host=", T.dbHost dbConfig
        , " port=", T.pack . show $ T.dbPort dbConfig
        , " dbname=", T.dbName dbConfig
        , " user=", T.dbUser dbConfig
        , " password=", T.dbPassword dbConfig
        ]
  
  createPool
    (connectPostgreSQL connString)  -- Create connection
    PG.close                        -- Destroy connection
    1                               -- Number of stripes
    60                              -- Keep alive (seconds)
    (T.dbPoolSize dbConfig)         -- Max connections per stripe

-- | Validate configuration
validateConfig :: T.AppConfig -> IO ()
validateConfig config = do
  let dbConfig = T.acDatabase config
      serverConfig = T.acServer config
  
  -- Validate database configuration
  when (T.null $ T.dbHost dbConfig) $
    configError "Database host cannot be empty"
  
  when (T.dbPort dbConfig <= 0 || T.dbPort dbConfig > 65535) $
    configError "Database port must be between 1 and 65535"
  
  when (T.null $ T.dbName dbConfig) $
    configError "Database name cannot be empty"
  
  when (T.null $ T.dbUser dbConfig) $
    configError "Database user cannot be empty"
  
  when (T.dbPoolSize dbConfig <= 0) $
    configError "Database pool size must be positive"
  
  -- Validate server configuration
  when (T.scPort serverConfig <= 0 || T.scPort serverConfig > 65535) $
    configError "Server port must be between 1 and 65535"
  
  when (T.null $ T.scHost serverConfig) $
    configError "Server host cannot be empty"
  
  when (T.null $ T.scLogLevel serverConfig) $
    configError "Log level cannot be empty"
  
  -- Validate log level
  let validLogLevels = ["DEBUG", "INFO", "WARN", "ERROR"]
  when (T.scLogLevel serverConfig `notElem` validLogLevels) $
    configError $ "Log level must be one of: " <> T.intercalate ", " validLogLevels
  
  putStrLn "Configuration validation passed"

-- | Configuration error helper
configError :: String -> IO ()
configError msg = do
  putStrLn $ "Configuration error: " <> msg
  exitFailure
