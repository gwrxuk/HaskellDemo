module Main where

import Control.Exception (bracket, catch, SomeException)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified ClimateMonitor.Config as Config
import qualified ClimateMonitor.Server as Server

-- | Main entry point
main :: IO ()
main = do
  putStrLn "Climate Monitor - Starting Application"
  putStrLn "======================================"
  
  -- Parse command line arguments
  args <- getArgs
  configFile <- case args of
    [] -> do
      -- Try to get config file from environment
      maybeConfigFile <- lookupEnv "CONFIG_FILE"
      pure $ maybe "config/app.yaml" id maybeConfigFile
    [file] -> pure file
    _ -> do
      putStrLn "Usage: climate-monitor-server [config-file]"
      putStrLn "  config-file: Path to configuration file (default: config/app.yaml)"
      putStrLn "  Or set CONFIG_FILE environment variable"
      exitFailure
  
  putStrLn $ "Using configuration file: " <> configFile
  
  -- Load configuration and run server
  result <- runApp configFile
  case result of
    Left err -> do
      hPutStrLn stderr $ "Application failed: " <> err
      exitFailure
    Right _ -> do
      putStrLn "Application shutdown complete"
      exitSuccess

-- | Run the application with error handling
runApp :: FilePath -> IO (Either String ())
runApp configFile = do
  result <- (Right <$> runAppUnsafe configFile) `catch` handleException
  pure result
  where
    handleException :: SomeException -> IO (Either String ())
    handleException ex = pure $ Left $ show ex

-- | Run the application without exception handling
runAppUnsafe :: FilePath -> IO ()
runAppUnsafe configFile = do
  -- Load configuration
  config <- Config.loadConfig configFile
  
  -- Run server with graceful shutdown
  bracket
    (pure config)
    (\_ -> putStrLn "Cleaning up resources...")
    Server.runServer
