module ClimateMonitor.Server
  ( -- * Server Application
    app
  , runServer
  , createApp
  
  -- * Middleware
  , loggingMiddleware
  , corsMiddleware
  , errorMiddleware
  ) where

import Control.Exception (bracket)
import Control.Monad.IO.Class (liftIO)
import Database.PostgreSQL.Simple (Connection)
import Network.HTTP.Types.Status (status500)
import Network.Wai
import Network.Wai.Handler.Warp (run, defaultSettings, setPort, setHost)
import Network.Wai.Middleware.Cors
import Network.Wai.Middleware.RequestLogger
import Servant
import System.IO (hPutStrLn, stderr)

import qualified ClimateMonitor.API as API
import qualified ClimateMonitor.Config as Config
import qualified ClimateMonitor.CQRS.EventStore as ES
import qualified ClimateMonitor.Database.Schema as Schema
import qualified ClimateMonitor.Types as T

-- | Create the WAI application
app :: Connection -> ES.EventStore -> Application
app conn eventStore = 
  errorMiddleware $
  corsMiddleware $
  loggingMiddleware $
  serve API.climateAPI (API.server conn eventStore)

-- | Create application with proper error handling
createApp :: T.AppConfig -> IO Application
createApp config = do
  -- Create database connection
  conn <- Config.createDatabaseConnection (T.acDatabase config)
  
  -- Initialize database schema
  putStrLn "Initializing database schema..."
  Schema.createTables conn
  putStrLn "Database schema initialized"
  
  -- Create event store
  eventStore <- ES.createEventStore conn
  putStrLn "Event store initialized"
  
  -- Return the application
  pure $ app conn eventStore

-- | Run the server with configuration
runServer :: T.AppConfig -> IO ()
runServer config = do
  let serverConfig = T.acServer config
      port = T.scPort serverConfig
      host = T.scHost serverConfig
  
  putStrLn $ "Starting Climate Monitor Server..."
  putStrLn $ "Host: " <> show host
  putStrLn $ "Port: " <> show port
  putStrLn $ "Log Level: " <> show (T.scLogLevel serverConfig)
  
  bracket
    (createApp config)
    (\_ -> putStrLn "Shutting down server...")
    $ \application -> do
      putStrLn $ "Server started at http://" <> show host <> ":" <> show port
      putStrLn "Press Ctrl+C to stop"
      
      let settings = setPort port $ setHost (fromString $ show host) defaultSettings
      run port application
  where
    fromString = read

-- | CORS middleware for cross-origin requests
corsMiddleware :: Middleware
corsMiddleware = cors $ \_ -> Just $ simpleCorsResourcePolicy
  { corsOrigins = Nothing  -- Allow all origins
  , corsMethods = ["GET", "POST", "PUT", "DELETE", "OPTIONS"]
  , corsRequestHeaders = ["Content-Type", "Authorization"]
  , corsMaxAge = Just 86400  -- 24 hours
  }

-- | Request logging middleware
loggingMiddleware :: Middleware
loggingMiddleware = logStdout

-- | Error handling middleware
errorMiddleware :: Middleware
errorMiddleware app req respond = do
  app req respond `catch` \e -> do
    liftIO $ hPutStrLn stderr $ "Server error: " <> show (e :: ServantErr)
    respond $ responseLBS status500 [] "Internal Server Error"
  where
    catch = Control.Exception.catch
