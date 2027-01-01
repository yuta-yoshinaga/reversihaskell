-- | Builds the HTTP application and serializes requests for each game.
module Reversi.Web.Application (application, applicationWith) where

import Control.Concurrent (MVar, QSem, getNumCapabilities, newMVar, newQSem, signalQSem,
  waitQSem)
import Control.Concurrent.MVar (modifyMVar)
import Control.Exception (SomeException, bracket_, evaluate, try)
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
  let response = case result of
        Left exception -> unsafeResponse exception
        Right value -> value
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
      let cookies = parseCookies (maybe [] pure (lookup "Cookie" (requestHeaders request)))
          sid = M.lookup "cookie-name" cookies
          saved = M.lookup "reversi-game" cookies
          isSecure = lookup "X-Forwarded-Proto" (requestHeaders request) == Just "https"
      body <- limitedBody request
      let form = parseForm body
      currentTime <- now
      stored <- maybe (pure Nothing) (\key -> find sessions key currentTime) sid
      outcome <- try (runCommand sessions picker thinking sid saved stored form currentTime)
      case outcome of
        Left (_ :: SomeException) -> do
          hPutStrLn stderr "server: request failed while executing game command"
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
    (reply, gameCookie) <- withGame gameVar False
    case replyStatus reply of
      Conflict -> pure (reply, Nothing, Nothing)
      _ -> pure (reply, sid, gameCookie)
  Nothing -> do
    let restored = saved >>= eitherToMaybe . decodeGame
    game <- maybe (newGame picker) pure restored
    gameVar <- newMVar game
    (reply, gameCookie) <- withGame gameVar (isJust sid && not (isJust restored))
    case replyStatus reply of
      Conflict -> pure (reply, Nothing, Nothing)
      _ -> do
        key <- maybe (insert sessions gameVar currentTime) (\existing -> do
          store sessions existing gameVar currentTime
          pure existing) sid
        pure (reply, Just key, gameCookie)
  where
    withGame gameVar lost = do
      (reply, next, cookie) <- modifyAndPlay gameVar lost
      _ <- evaluate (B.length (encodeGame next))
      pure (reply, cookie)
    modifyAndPlay gameVar lost = do
      (reply, next) <- modifyMVar gameVar $ \game -> bracket_ (waitQSem thinking)
        (signalQSem thinking) $ do
          (answer, updated) <- execute picker form lost game
          _ <- evaluate (LBS.length (replyBody answer))
          _ <- evaluate (B.length (encodeGame updated))
          pure (updated, (answer, updated))
      pure (reply, next, if ended next then Nothing else Just (encodeGame next))

limitedBody :: Request -> IO ByteString
limitedBody request = go B.empty
  where
    go accumulated
      | B.length accumulated > 1048576 = pure B.empty
      | otherwise = do
          chunk <- getRequestBodyChunk request
          if B.null chunk then pure accumulated
          else if B.length accumulated + B.length chunk > 1048576 then pure B.empty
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

addCookies :: Response -> [ByteString] -> Response
addCookies response cookies = mapResponseHeaders (\headers ->
  headers ++ map ((,) "Set-Cookie") cookies) response

isJust :: Maybe a -> Bool
isJust Nothing = False
isJust (Just _) = True

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Left _) = Nothing
eitherToMaybe (Right value) = Just value
