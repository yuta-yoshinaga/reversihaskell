-- | Runs the HTTP application with graceful process shutdown.
module Reversi.Web.Server (runServer) where

import Control.Exception (SomeException)
import qualified Data.ByteString.Lazy as LBS
import Network.HTTP.Types (status500)
import Network.Wai (Application, Response, mapResponseHeaders, responseLBS)
import Network.Wai.Handler.Warp
  (defaultSettings, runSettings, setGracefulShutdownTimeout, setHost,
   setInstallShutdownHandler, setOnExceptionResponse, setPort, setServerName, setTimeout)
import System.Posix.Signals (Handler(Catch), installHandler, sigINT, sigTERM)

-- | Serves on all interfaces and drains open requests for up to five seconds.
runServer :: Int -> Application -> IO ()
runServer port application = runSettings settings application
  where
    settings = setGracefulShutdownTimeout (Just 5)
      $ setInstallShutdownHandler installSignals
      $ setOnExceptionResponse exceptionResponse
      $ setServerName ""
      $ setTimeout 60
      $ setHost "0.0.0.0"
      $ setPort port defaultSettings
    installSignals closeSocket = do
      _ <- installHandler sigTERM (Catch closeSocket) Nothing
      _ <- installHandler sigINT (Catch closeSocket) Nothing
      pure ()
    exceptionResponse :: SomeException -> Response
    exceptionResponse _ = mapResponseHeaders (const
      [("X-Content-Type-Options", "nosniff"), ("Referrer-Policy", "same-origin")])
      (responseLBS status500 [] LBS.empty)
