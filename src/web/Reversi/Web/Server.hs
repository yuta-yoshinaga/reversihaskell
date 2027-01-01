-- | Runs the HTTP application with graceful process shutdown.
module Reversi.Web.Server (runServer, serverSettings) where

import Control.Exception (SomeException)
import Network.Wai (Application, Response, mapResponseHeaders)
import Network.Wai.Handler.Warp
  (defaultOnExceptionResponse, defaultSettings, runSettings, Settings,
   setGracefulShutdownTimeout, setHost,
   setInstallShutdownHandler, setOnExceptionResponse, setPort, setServerName, setTimeout)
import System.Posix.Signals (Handler(Catch), installHandler, sigINT, sigTERM)

-- | Serves on all interfaces and drains open requests for up to five seconds.
runServer :: Int -> Application -> IO ()
runServer port application = runSettings (serverSettings port) application

-- | Creates server settings with bounded request time and safe error headers.
serverSettings :: Int -> Settings
serverSettings port = setGracefulShutdownTimeout (Just 5)
  $ setInstallShutdownHandler installSignals
  $ setOnExceptionResponse exceptionResponse
  $ setServerName ""
  $ setTimeout 180
  $ setHost "0.0.0.0"
  $ setPort port defaultSettings
  where
    installSignals closeSocket = do
      _ <- installHandler sigTERM (Catch closeSocket) Nothing
      _ <- installHandler sigINT (Catch closeSocket) Nothing
      pure ()
    exceptionResponse :: SomeException -> Response
    exceptionResponse = mapResponseHeaders (\headers -> headers ++
      [("X-Content-Type-Options", "nosniff"), ("Referrer-Policy", "same-origin")])
      . defaultOnExceptionResponse
