-- | Exercises browser-visible behavior through the in-process WAI application.
module BrowserTest (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.Char (toUpper)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as M
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
  (methodGet, methodHead, methodPost, statusCode)
import Network.Wai
  (Application, defaultRequest, requestHeaders, requestMethod, rawPathInfo)
import Network.Wai.Test (SRequest(..), SResponse(..), runSession, srequest)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- | Runs the browser-facing router checks.
tests :: TestTree
tests = testGroup "browser"
  [ testCase "cross site requests are refused" crossSite
  , testCase "every reply has the security headers" securityHeaders
  , testCase "the page and the version are served" pageAndVersion
  , testCase "static files are revalidated" staticFiles
  , testCase "a game continues without its session" continuesWithoutSession
  , testCase "a lost game is reported" lostGame
  , testCase "a damaged game cookie is a lost game" damagedCookie
  , testCase "invalid settings change nothing" invalidSettings
  , testCase "the game cookie ends with the game" gameEnds
  , testCase "cookies are secure over https" secureCookies
  , testCase "requests of one session run one after another" serializedRequests
  , testCase "japanese cookie values preserve the session" japaneseCookie
  , testCase "first duplicate cookie name is used" duplicateCookie
  , testCase "cross origin decision matches browser header table" crossOriginTable
  ]

data Client = Client !Application !(IORef (M.Map B.ByteString B.ByteString))

-- | Creates a client with an isolated application and cookie jar.
newClient :: IO Client
newClient = do
  app <- application "public" Nothing (Picker (pure . const 0))
  Client app <$> newIORef M.empty

-- | Sends a request and applies all response cookie updates to the jar.
request :: Client -> B.ByteString -> B.ByteString -> [(B.ByteString, B.ByteString)]
  -> Maybe LBS.ByteString -> IO SResponse
request (Client app jar) method path extra body = do
  cookies <- readIORef jar
  let cookie = B8.intercalate "; " [key <> "=" <> value | (key, value) <- M.toList cookies]
      headers = extra ++ if body == Nothing || M.null cookies then [] else [("Cookie", cookie)]
      req = defaultRequest { requestMethod = method, rawPathInfo = path,
        requestHeaders = map toHeader headers }
  reply <- runSession (srequest (SRequest req (maybe LBS.empty id body))) app
  mapM_ (updateCookie jar) [value | (name, value) <- simpleHeaders reply, name == "Set-Cookie"]
  pure reply
  where
    toHeader (name, value) = (fromString (B8.unpack name), value)

-- | Sends a form to the controller using the client's current cookie jar.
post :: Client -> B.ByteString -> IO SResponse
post client form = request client methodPost "/FrontController"
  [("Content-Type", "application/x-www-form-urlencoded")] (Just (LBS.fromStrict form))

-- | Replaces the session cookie with a session identifier that cannot exist.
replaceSession :: Client -> IO ()
replaceSession (Client _ jar) = modifyIORef' jar (M.insert "cookie-name" "unknown-session")

-- | Applies a Set-Cookie header, including explicit cookie deletion.
updateCookie :: IORef (M.Map B.ByteString B.ByteString) -> B.ByteString -> IO ()
updateCookie jar line = case B.break (== 61) line of
  (name, rest) | not (B.null rest) ->
    let value = B.takeWhile (/= 59) (B.drop 1 rest)
    in modifyIORef' jar $ if "; Max-Age=0" `B.isInfixOf` line
      then M.delete name else M.insert name value
  _ -> pure ()

-- | Encodes a literal: a ByteString literal would keep only 8 bits of each character.
utf8 :: Text -> B.ByteString
utf8 = TE.encodeUtf8

-- | Reads the serialized move list from a controller response.
moves :: LBS.ByteString -> B.ByteString
moves body = case B.breakSubstring marker (LBS.toStrict body) of
  (_, rest) | not (B.null rest) -> B.takeWhile (/= 34) (B.drop (B.length marker) rest)
  _ -> B.empty
  where
    marker = "\"Function\":\"Moves\",\"Param1\":\""

-- | Starts a computer game of the requested board size.
startGame :: Client -> Int -> IO ()
startGame client size = do
  reply <- post client ("func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A"
    <> B8.pack (show size) <> "%7D")
  statusCode (simpleStatus reply) @?= 200

-- | Plays a game until its ending response removes the game cookie.
playUntilEnd :: Client -> Int -> IO B.ByteString
playUntilEnd client size = loop (0 :: Int)
  where
    loop count
      | count >= 100 = assertBool ("the " ++ show size ++ "-square game did not end") False
          >> pure B.empty
      | otherwise = scan count 0 False
    scan count square progressed
      | square >= size * size = if progressed then loop (count + 1) else loop 100
      | otherwise = do
          let y = square `div` size
              x = square `mod` size
          reply <- post client ("func=reversiPlay&y=" <> B8.pack (show y) <> "&x="
            <> B8.pack (show x))
          if (utf8 "そのマスには置けません。") `B.isInfixOf` LBS.toStrict (simpleBody reply)
            then scan count (square + 1) progressed
            else if (utf8 "ゲーム終了") `B.isInfixOf` LBS.toStrict (simpleBody reply)
              then do
                assertBool "ending clears game cookie" (any isDeletedGameCookie
                  [value | (name, value) <- simpleHeaders reply, name == "Set-Cookie"])
                pure (moves (simpleBody reply))
              else scan count (square + 1) True
    isDeletedGameCookie value = "reversi-game=" `B.isPrefixOf` value
      && "; Max-Age=0" `B.isInfixOf` value

crossSite :: IO ()
crossSite = do
  client <- newClient
  denied <- request client methodPost "/FrontController" [("Sec-Fetch-Site", "cross-site")]
    (Just "func=reset")
  statusCode (simpleStatus denied) @?= 403
  assertBool "denied request sets no cookies" (not (hasSetCookie denied))
  link <- request client methodGet "/FrontController?func=reset"
    [("Sec-Fetch-Site", "cross-site")] Nothing
  statusCode (simpleStatus link) @?= 404

crossOriginTable :: IO ()
crossOriginTable = do
  client <- newClient
  let table =
        [ ("same-origin", [("Sec-Fetch-Site", "same-origin")], 200, True)
        , ("same-origin origin", [("Origin", "http://local.test"), ("Host", "local.test")], 200, True)
        , ("no browser headers", [], 200, True)
        , ("cross-site", [("Sec-Fetch-Site", "cross-site")], 403, False)
        , ("foreign origin", [("Origin", "https://other.example"), ("Host", "local.test")], 403, False)
        , ("typed address", [("Sec-Fetch-Site", "none")], 200, True)
        , ("same-site", [("Sec-Fetch-Site", "same-site")], 403, False)
        , ("same port", [("Origin", "https://local.test:8443/path"), ("Host", "LOCAL.test:8443")], 200, True)
        , ("other port", [("Origin", "https://local.test"), ("Host", "local.test:8443")], 403, False)
        , ("no host", [("Origin", "https://local.test")], 403, False)
        , ("opaque origin", [("Origin", "null"), ("Host", "local.test")], 403, False)
        ]
  mapM_ (\(name, headers, expected, hasCookies) -> do
    reply <- request client methodPost "/FrontController" headers (Just "func=reset")
    statusCode (simpleStatus reply) @?= expected
    assertBool name ((any ((== "Set-Cookie") . fst) (simpleHeaders reply)) == hasCookies)) table

securityHeaders :: IO ()
securityHeaders = do
  client <- newClient
  mapM_ (\path -> do
    reply <- request client methodGet path [] Nothing
    assertSecure reply) ["/", "/js/func.js", "/version", "/missing"]
  denied <- request client methodPost "/FrontController" [("Sec-Fetch-Site", "cross-site")]
    (Just "func=reset")
  assertSecure denied

pageAndVersion :: IO ()
pageAndVersion = do
  client <- newClient
  home <- request client methodGet "/" [] Nothing
  statusCode (simpleStatus home) @?= 200
  assertBool "page references JavaScript" ("func.js" `B.isInfixOf` LBS.toStrict (simpleBody home))
  assertBool "page does not set cookies" (not (hasSetCookie home))
  version <- request client methodGet "/version" [] Nothing
  statusCode (simpleStatus version) @?= 200
  lookup "Cache-Control" (simpleHeaders version) @?= Just "no-store"
  assertBool "version ends in newline" ("\n" `LBS.isSuffixOf` simpleBody version)
  mapM_ (\(path, expected) -> do
    reply <- request client methodGet path [] Nothing
    assertBool (B8.unpack path) (maybe False (B.isInfixOf expected)
      (lookup "Content-Type" (simpleHeaders reply))))
    [("/js/func.js", "javascript"), ("/css/style.css", "text/css"), ("/", "text/html")]
  mapM_ (\path -> do
    code <- statusOf client path
    code @?= 404) ["/../Cargo.toml", "/%2e%2e/Cargo.toml"]

staticFiles :: IO ()
staticFiles = do
  mapM_ check ["/", "/js/func.js", "/css/style.css"]
  where
    check path = do
      client <- newClient
      first <- request client methodGet path [] Nothing
      statusCode (simpleStatus first) @?= 200
      lookup "Cache-Control" (simpleHeaders first) @?= Just "no-cache"
      let tag = maybe B.empty id (lookup "ETag" (simpleHeaders first))
      assertBool "etag exists" (not (B.null tag))
      mapM_ (\value -> do
        cached <- request client methodGet path [("If-None-Match", value)] Nothing
        statusCode (simpleStatus cached) @?= 304
        simpleBody cached @?= LBS.empty) [tag, "W/" <> tag, "\"other\", " <> tag]
      changed <- request client methodGet path [("If-None-Match", "\"different\"")] Nothing
      statusCode (simpleStatus changed) @?= 200
      headReply <- request client methodHead path [] Nothing
      statusCode (simpleStatus headReply) @?= 200
      simpleBody headReply @?= LBS.empty
      lookup "Content-Length" (simpleHeaders headReply) @?= Just (B8.pack (show (LBS.length (simpleBody first))))

continuesWithoutSession :: IO ()
continuesWithoutSession = do
  client <- newClient
  startGame client 8
  _ <- post client "func=reversiPlay&y=2&x=4"
  before <- moves . simpleBody <$> post client "func=redraw"
  replaceSession client
  resumed <- post client "func=redraw"
  statusCode (simpleStatus resumed) @?= 200
  moves (simpleBody resumed) @?= before
  jar <- case client of Client _ ref -> readIORef ref
  assertBool "replacement session is fresh" (M.lookup "cookie-name" jar /= Just "unknown-session")

lostGame :: IO ()
lostGame = do
  client <- newClient
  replaceSession client
  mapM_ (\command -> do
    reply <- post client ("func=" <> command)
    statusCode (simpleStatus reply) @?= 409
    simpleBody reply @?= "{\"Auth\":\"\",\"Callbacks\":{\"Funcs\":[]}}"
    assertBool "lost command does not set cookie" (not (hasSetCookie reply)))
    ["reset", "redraw", "undo", "reversiPlay"]
  mapM_ (\command -> do
    code <- statusOfPost client ("func=" <> command <> "&para=null")
    code @?= 200)
    ["setSetting", "resume"]

damagedCookie :: IO ()
damagedCookie = do
  mapM_ (\malformed -> do
    client <- newClient
    setJar client "cookie-name" "unknown-session"
    setJar client "reversi-game" malformed
    reply <- post client "func=redraw"
    statusCode (simpleStatus reply) @?= 409) malformedValues
  game <- newClient
  startGame game 16
  cookie <- findAlphabeticCookie game 0
  beforeReply <- post game "func=redraw"
  let baseline = moves (simpleBody beforeReply)
      (_, state) = B8.breakEnd (== '.') cookie
  assertBool "cookie coordinate uses base 36" (B8.any isAsciiLetter state)
  assertBool "move list retains base 36 coordinate" (B8.any isAsciiLetter baseline)
  setJar game "cookie-name" "unknown-session"
  setJar game "reversi-game" cookie
  resumed <- post game "func=redraw"
  statusCode (simpleStatus resumed) @?= 200
  moves (simpleBody resumed) @?= baseline
  let (prefix, finalState) = B8.breakEnd (== '.') cookie
  setJar game "cookie-name" "unknown-session"
  setJar game "reversi-game" (prefix <> B8.map toUpper finalState)
  rejected <- post game "func=redraw"
  statusCode (simpleStatus rejected) @?= 409

findAlphabeticCookie :: Client -> Int -> IO B.ByteString
findAlphabeticCookie client square
  | square >= 16 * 16 = assertBool "legal play reaches a base-36 coordinate" False
      >> pure B.empty
  | otherwise = do
      reply <- post client ("func=reversiPlay&y=" <> B8.pack (show (square `div` 16))
        <> "&x=" <> B8.pack (show (square `mod` 16)))
      jar <- case client of Client _ ref -> readIORef ref
      let cookie = M.findWithDefault "" "reversi-game" jar
          state = snd (B8.breakEnd (== '.') cookie)
      if not ((utf8 "そのマスには置けません。") `B.isInfixOf` LBS.toStrict (simpleBody reply))
          && B8.any isAsciiLetter state
        then pure cookie
        else findAlphabeticCookie client (square + 1)

invalidSettings :: IO ()
invalidSettings = do
  client <- newClient
  startGame client 8
  played <- post client "func=reversiPlay&y=2&x=4"
  statusCode (simpleStatus played) @?= 200
  before <- post client "func=redraw"
  let baseline = moves (simpleBody before)
  assertBool "baseline has moves" (not (B.null baseline))
  bad <- post client "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A21%7D"
  statusCode (simpleStatus bad) @?= 400
  after <- post client "func=redraw"
  simpleBody after @?= simpleBody before
  moves (simpleBody after) @?= baseline

gameEnds :: IO ()
gameEnds = do
  client <- newClient
  startGame client 6
  finalMoves <- playUntilEnd client 6
  undo <- post client "func=undo"
  statusCode (simpleStatus undo) @?= 200
  moves (simpleBody undo) @?= finalMoves

secureCookies :: IO ()
secureCookies = mapM_ check [("https", True), ("http", False), ("", False)]
  where
    check (proto, secure) = do
      client <- newClient
      reply <- request client methodPost "/FrontController" [("X-Forwarded-Proto", proto)]
        (Just "func=reset")
      let cookies = [value | (name, value) <- simpleHeaders reply, name == "Set-Cookie"]
      length cookies @?= 2
      assertBool "secure, http only and same site" (all (\cookie ->
        (B.isInfixOf "; Secure" cookie == secure) && B.isInfixOf "; HttpOnly" cookie
          && B.isInfixOf "; SameSite=Lax" cookie) cookies)

serializedRequests :: IO ()
serializedRequests = do
  client@(Client app _) <- newClient
  startGame client 8
  jar <- case client of Client _ ref -> readIORef ref
  let cookie = B8.intercalate "; " [key <> "=" <> value | (key, value) <- M.toList jar]
  completions <- mapM (const newEmptyMVar) [1 .. (8 :: Int)]
  mapM_ (\done -> do
    _ <- forkIO $ do
      reply <- runSession (srequest (SRequest (defaultRequest { requestMethod = methodPost,
        rawPathInfo = "/FrontController", requestHeaders = [("Cookie", cookie)] })
        "func=reversiPlay&y=2&x=4")) app
      putMVar done reply
    pure ()) completions
  replies <- mapM takeMVar completions
  mapM_ ((@?= 200) . statusCode . simpleStatus) replies
  length (filter (not . B.isInfixOf (utf8 "そのマスには置けません。") . LBS.toStrict . simpleBody) replies) @?= 1
  final <- post client "func=redraw"
  length (B8.words (moves (simpleBody final))) @?= 1

japaneseCookie :: IO ()
japaneseCookie = do
  client <- newClient
  startGame client 8
  _ <- post client "func=reversiPlay&y=2&x=4"
  before <- moves . simpleBody <$> post client "func=redraw"
  jar <- case client of Client _ ref -> readIORef ref
  let session = M.findWithDefault "" "cookie-name" jar
  modifyJar client (M.delete "reversi-game" . M.insert "other-cookie" (utf8 "日本語"))
  resumed <- post client "func=redraw"
  statusCode (simpleStatus resumed) @?= 200
  moves (simpleBody resumed) @?= before
  jarAfter <- case client of Client _ ref -> readIORef ref
  M.lookup "cookie-name" jarAfter @?= Just session

duplicateCookie :: IO ()
duplicateCookie = do
  client@(Client app _) <- newClient
  startGame client 8
  jar <- case client of Client _ ref -> readIORef ref
  let session = M.findWithDefault "" "cookie-name" jar
      req = defaultRequest { requestMethod = methodPost, rawPathInfo = "/FrontController",
        requestHeaders = [("Cookie", "cookie-name=" <> session <> "; cookie-name=unknown")] }
  reply <- runSession (srequest (SRequest req "func=redraw")) app
  statusCode (simpleStatus reply) @?= 200

statusOf :: Client -> B.ByteString -> IO Int
statusOf client path = statusCode . simpleStatus <$> request client methodGet path [] Nothing

statusOfPost :: Client -> B.ByteString -> IO Int
statusOfPost client form = statusCode . simpleStatus <$> post client form

setJar :: Client -> B.ByteString -> B.ByteString -> IO ()
setJar (Client _ jar) key value = modifyIORef' jar (M.insert key value)

modifyJar :: Client -> (M.Map B.ByteString B.ByteString -> M.Map B.ByteString B.ByteString) -> IO ()
modifyJar (Client _ jar) change = modifyIORef' jar change

hasSetCookie :: SResponse -> Bool
hasSetCookie = any ((== "Set-Cookie") . fst) . simpleHeaders

isAsciiLetter :: Char -> Bool
isAsciiLetter character = (character >= 'a' && character <= 'z')
  || (character >= 'A' && character <= 'Z')

assertSecure :: SResponse -> IO ()
assertSecure reply = do
  lookup "X-Content-Type-Options" (simpleHeaders reply) @?= Just "nosniff"
  lookup "Referrer-Policy" (simpleHeaders reply) @?= Just "same-origin"

malformedValues :: [B.ByteString]
malformedValues =
  [ "", "1.1.2.1.1.1.1.8.1.", B.replicate 2000 120, "2.1.2.1.1.1.1.5.1."
  , "2.1.2.1.1.1.1.21.1.", "2.1.9.1.1.1.1.8.1.", "2.-1.2.1.1.1.1.8.1."
  , "2.1.2.1.1.1.1.8.0.1", "2.1.2.1.1.1.1.8.0.99", "2.1.2.1.1.1.1.8.0.9999"
  , "2.1.2.1.1.1.1.8.0.0000000000000000", (utf8 "2.1.2.1.1.1.1.8.0.0é!")
  , "2.0.2.2.1.1.1.8.0.", "2.1.2.1.1.1.1.8.0.0A", "2.0.1.2.1.1.1.8.0."
  , "2.1.1.1.1.1.1.16.0.7A"
  ]
