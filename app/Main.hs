-- | Starts the Reversi HTTP server from environment configuration.
module Main (main) where

import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Exception (IOException, try)
import qualified Data.ByteString.Char8 as B8
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (BufferMode(LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Random (newStdGen, uniformR)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application)
import Reversi.Web.Server (runServer)

-- | Parses configuration, loads assets, and starts the server.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  portText <- lookupEnv "PORT"
  case portNumber portText of
    Nothing -> failWith ("invalid PORT " ++ show (maybe "" id portText))
    Just port -> do
      revision <- fmap B8.pack <$> lookupEnv "RENDER_GIT_COMMIT"
      started <- try (do
        picker <- randomPicker
        web <- application "public" revision picker
        runServer port web) :: IO (Either IOException ())
      case started of
        Left exception -> failWith (show exception)
        Right () -> pure ()

portNumber :: Maybe String -> Maybe Int
portNumber Nothing = Just 80
portNumber (Just "") = Just 80
portNumber (Just digits)
  | not (all (\digit -> digit >= '0' && digit <= '9') digits) = Nothing
  | otherwise = foldDigits 0 digits
  where
    foldDigits value [] = Just value
    foldDigits value (digit:rest)
      | value > 6553 || (value == 6553 && digit > '5') = Nothing
      | otherwise = foldDigits (value * 10 + fromEnum digit - fromEnum '0') rest

randomPicker :: IO (Picker IO)
randomPicker = do
  generator <- newMVar =<< newStdGen
  pure (Picker (choose generator))
  where
    choose generator bound
      | bound <= 0 = pure 0
      | otherwise = modifyMVar generator $ \state -> do
          let (value, next) = uniformR (0, bound - 1) state
          value `seq` next `seq` pure (next, value)

failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr ("server: " ++ message)
  exitFailure
