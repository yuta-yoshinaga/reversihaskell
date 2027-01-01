-- | Builds the HTTP application and serializes requests for each game.
module Reversi.Web.Application (application, applicationWith) where

import Control.Concurrent (MVar, QSem, getNumCapabilities, newMVar, newQSem, signalQSem,
  waitQSem)
import Control.Concurrent.MVar (modifyMVar)
import Control.Exception (SomeAsyncException, SomeException, bracket_, displayException,
  evaluate, fromException, throwIO, try)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Network.HTTP.Types
  (status200, status403, status409, status500, methodGet, methodHead,
   methodPost, status400)
import Network.Wai
  (Application, Request, Response, rawPathInfo, requestHeaders,
   getRequestBodyChunk, requestMethod, responseLBS, mapResponseHeaders)
import Reversi.Adapter.Controller (Reply(..), Status(..), execute)
import Reversi.Domain.Game (Game, ended, newGame)
import Reversi.Domain.Picker (Picker)
import Reversi.Web.Assets (Assets, loadAssets, serveAsset)
import Reversi.Web.Cookies (parseCookies, setCookies)
import Reversi.Web.Form (parseForm)
import Reversi.Web.GameCookie (decodeGame, encodeGame)
import Reversi.Web.Sessions (Sessions, Time, find, insert, newSessions, now, store)
import Reversi.Web.Version (serveVersion)
import System.IO (hPutStrLn, stderr)

maxBody :: Int
maxBody = 1048576

-- | Loads public files and creates a fresh bounded session store.
application :: FilePath -> Maybe ByteString -> Picker IO -> IO Application
application root revision picker = do
  sessions <- newSessions
  applicationWith sessions root revision picker

-- | Builds an application around a supplied session store.
applicationWith :: Sessions (MVar Game) -> FilePath -> Maybe ByteString -> Picker IO
  -> IO Application
applicationWith sessions root revision picker = do
  assets <- loadAssets root
  capabilities <- getNumCapabilities
  thinking <- newQSem (max 1 capabilities)
  pure (route assets sessions revision picker thinking)

route :: Assets -> Sessions (MVar Game) -> Maybe ByteString -> Picker IO -> QSem
  -> Application
route assets sessions revision picker thinking request respond = do
  result <- try (dispatch assets sessions revision picker thinking request)
  response <- case result of
        Left exception -> case fromException exception of
          Just asyncException -> throwIO (asyncException :: SomeAsyncException)
          Nothing -> do
            logException exception
            pure (unsafeResponse exception)
        Right value -> pure value
  respond (secure response)

dispatch :: Assets -> Sessions (MVar Game) -> Maybe ByteString -> Picker IO -> QSem
  -> Request -> IO Response
dispatch assets sessions revision picker thinking request
  | requestMethod request == methodPost && rawPathInfo request == "/FrontController" =
      frontController sessions picker thinking request
  | (requestMethod request == methodGet || requestMethod request == methodHead)
      && rawPathInfo request == "/version" = pure $ if requestMethod request == methodHead
        then responseLBS status200 [("Content-Type", "text/plain; charset=utf-8"),
          ("Cache-Control", "no-store")] LBS.empty
        else serveVersion revision request
  | otherwise = pure (serveAsset assets request)

frontController :: Sessions (MVar Game) -> Picker IO -> QSem -> Request -> IO Response
frontController sessions picker thinking request
  | not (sameSite request) = pure (responseLBS status403 [] LBS.empty)
  | otherwise = do
      let cookies = parseCookies (map snd (filter ((== "Cookie") . fst)
            (requestHeaders request)))
          sid = M.lookup "cookie-name" cookies
          saved = M.lookup "reversi-game" cookies
          isSecure = lookup "X-Forwarded-Proto" (requestHeaders request) == Just "https"
      body <- limitedBody request
      let form = parseForm body
      currentTime <- now
      stored <- maybe (pure Nothing) (\key -> find sessions key currentTime) sid
      outcome <- try (runCommand sessions picker thinking sid saved stored form currentTime)
      case outcome of
        Left (exception :: SomeException) -> case fromException exception of
          Just asyncException -> throwIO (asyncException :: SomeAsyncException)
          Nothing -> do
            logException exception
            pure (responseLBS status500 [] LBS.empty)
        Right (reply, sessionKey, gameCookie) -> do
          let code = case replyStatus reply of
                Ok -> status200
                BadRequest -> status400
                Conflict -> status409
              base = responseLBS code [("Content-Type", "application/json")]
                (LBS.fromStrict (LBS.toStrict (replyBody reply)))
          pure $ case sessionKey of
            Nothing -> base
            Just key -> addCookies base (setCookies isSecure key gameCookie)

runCommand :: Sessions (MVar Game) -> Picker IO -> QSem -> Maybe ByteString -> Maybe ByteString
  -> Maybe (MVar Game) -> M.Map T.Text T.Text -> Time
  -> IO (Reply, Maybe ByteString, Maybe ByteString)
runCommand sessions picker thinking sid saved stored form currentTime = case stored of
  Just gameVar -> do
    (reply, gameCookie) <- modifyAndPlay gameVar False
    case replyStatus reply of
      Conflict -> pure (reply, Nothing, Nothing)
      _ -> do
        case sid of
          Just existing -> store sessions existing gameVar currentTime
          Nothing -> pure ()
        pure (reply, sid, gameCookie)
  Nothing -> do
    let restored = saved >>= eitherToMaybe . decodeGame
    game <- maybe (newGame picker) pure restored
    gameVar <- newMVar game
    (reply, gameCookie) <- modifyAndPlay gameVar (isJust sid && not (isJust restored))
    case replyStatus reply of
      Conflict -> pure (reply, Nothing, Nothing)
      _ -> do
        key <- insert sessions gameVar currentTime
        pure (reply, Just key, gameCookie)
  where
    modifyAndPlay gameVar lost = modifyMVar gameVar $ \game ->
      bracket_ (waitQSem thinking) (signalQSem thinking) $ do
        (reply, updated) <- execute picker form lost game
        _ <- evaluate (LBS.length (replyBody reply))
        _ <- evaluate updated
        cookie <- if ended updated then pure Nothing else do
          encoded <- evaluate (encodeGame updated)
          pure (Just encoded)
        pure (updated, (reply, cookie))

limitedBody :: Request -> IO ByteString
limitedBody request = go B.empty
  where
    go accumulated
      | B.length accumulated > maxBody = pure B.empty
      | otherwise = do
          chunk <- getRequestBodyChunk request
          if B.null chunk then pure accumulated
          else if B.length accumulated + B.length chunk > maxBody then pure B.empty
          else go (accumulated <> chunk)

sameSite :: Request -> Bool
sameSite request = case lookup "Sec-Fetch-Site" (requestHeaders request) of
  Just site -> site == "same-origin" || site == "none"
  Nothing -> case (lookup "Origin" (requestHeaders request),
      lookup "Host" (requestHeaders request)) of
    (Nothing, _) -> True
    (Just origin, Just host) -> maybe False ((== lower host) . lower) (authority origin)
    _ -> False
  where
    authority value = case B.breakSubstring "://" value of
      (_, rest) | B.null rest -> Nothing
      (_, rest) -> Just (B.takeWhile (/= 47) (B.drop 3 rest))
    lower = B.map lowerAscii
    lowerAscii byte | byte >= 65 && byte <= 90 = byte + 32
                    | otherwise = byte

secure :: Response -> Response
secure = mapResponseHeaders (\headers -> headers ++
  [("X-Content-Type-Options", "nosniff"), ("Referrer-Policy", "same-origin")])

unsafeResponse :: SomeException -> Response
unsafeResponse exception = exception `seq` responseLBS status500 [] LBS.empty

logException :: SomeException -> IO ()
logException exception = hPutStrLn stderr ("server: " ++ displayException exception)

addCookies :: Response -> [ByteString] -> Response
addCookies response cookies = mapResponseHeaders (\headers ->
  headers ++ map ((,) "Set-Cookie") cookies) response

isJust :: Maybe a -> Bool
isJust Nothing = False
isJust (Just _) = True

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Left _) = Nothing
eitherToMaybe (Right value) = Just value
