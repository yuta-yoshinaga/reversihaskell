-- | Checks router serialization and controller failure boundaries.
module RouterTest (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.MVar (newMVar)
import Control.Exception (throwIO)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.String (fromString)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBytes
import qualified Network.Wai.Handler.Warp
import Network.HTTP.Types (methodHead, methodPost, statusCode)
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod,
  rawPathInfo, responseStatus, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived(..))
import Network.Wai.Test (SRequest(..), SResponse(..), runSession, srequest)
import Reversi.Domain.Game (newGame)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application, applicationWith)
import Reversi.Web.Sessions (insert, newSessions, now)
import Reversi.Web.Server (serverSettings)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- | Groups focused router checks.
tests :: TestTree
tests = testGroup "router"
  [ testCase "controller requests return JSON and cookies" $ do
      app <- freshApp
      reply <- send app methodPost "/FrontController" [] "func=reset"
      statusCode (simpleStatus reply) @?= 200
      lookup "Content-Type" (simpleHeaders reply) @?= Just "application/json"
      assertBool "sets session and game cookies" (length (setCookieValues reply) == 2)
  , testCase "oversized forms are treated as empty" $ do
      app <- freshApp
      oversized <- send app methodPost "/FrontController" [] (LBS.fromStrict (B.replicate 1048577 120))
      empty <- send app methodPost "/FrontController" [] LBS.empty
      statusCode (simpleStatus oversized) @?= 200
      simpleBody oversized @?= simpleBody empty
  , testCase "body limit includes exactly one MiB" $ do
      app <- freshApp
      exact <- send app methodPost "/FrontController" []
        (LBS.fromStrict (B.replicate 1048576 120))
      oversized <- send app methodPost "/FrontController" []
        (LBS.fromStrict (B.replicate 1048577 120))
      empty <- send app methodPost "/FrontController" [] LBS.empty
      simpleBody exact @?= simpleBody empty
      simpleBody oversized @?= simpleBody empty
  , testCase "two hundred thousand one-byte chunks finish within five seconds" $ do
      app <- freshApp
      chunks <- newIORef (replicate 200000 "x" ++ [""])
      let nextChunk = atomicModifyIORef' chunks $ \remaining -> case remaining of
            [] -> ([], "")
            chunk : rest -> (rest, chunk)
          request = setRequestBodyChunks nextChunk
            defaultRequest { requestMethod = methodPost, rawPathInfo = "/FrontController" }
      result <- timeout 5000000 $ do
        status <- newEmptyMVar
        _ <- app request (\response -> putMVar status (statusCode (responseStatus response))
          >> pure ResponseReceived)
        takeMVar status
      assertBool "chunked request completes within five seconds" (result == Just 200)
  , testCase "Warp rejects malformed requests with safe 4xx responses" $ do
      app <- freshApp
      Network.Wai.Handler.Warp.testWithApplicationSettings (serverSettings 0) (pure app) $
        \port -> do
          badLength <- rawRequest port
            "POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: abc\r\nConnection: close\r\n\r\n"
          noHost <- rawRequest port "GET / HTTP/1.1\r\nConnection: close\r\n\r\n"
          mapM_ checkClientError [badLength, noHost]
  , testCase "HEAD version response has no body" $ do
      app <- freshApp
      reply <- send app methodHead "/version" [] LBS.empty
      statusCode (simpleStatus reply) @?= 200
      simpleBody reply @?= LBS.empty
  , testCase "picker exceptions preserve the session game" $ do
      firstPick <- newIORef True
      let picker = Picker $ \_ -> do
            shouldFail <- atomicModifyIORef' firstPick (\value -> (False, value))
            if shouldFail then throwIO (userError "picker failed") else pure 0
      app <- application "public" Nothing picker
      started <- send app methodPost "/FrontController" [] "func=reset"
      let cookies = [B.takeWhile (/= 59) (B.drop 1 (B.dropWhile (/= 61) value))
            | (name, value) <- simpleHeaders started, name == "Set-Cookie"]
          header = B.intercalate "; " (zipWith (\name value -> name <> "=" <> value)
            ["cookie-name", "reversi-game"] cookies)
      failed <- send app methodPost "/FrontController" [("Cookie", header)]
        "func=setSetting&para=%7B%22Mode%22%3A0%2C%22Player%22%3A2%7D"
      statusCode (simpleStatus failed) @?= 500
      preserved <- send app methodPost "/FrontController" [("Cookie", header)] "func=redraw"
      statusCode (simpleStatus preserved) @?= 200
      simpleBody preserved @?= simpleBody started
  , testCase "unknown session identifiers are replaced" $ do
      app <- freshApp
      reply <- send app methodPost "/FrontController" [("Cookie", "cookie-name=unknown-session")]
        "func=setSetting&para=%7B%22Mode%22%3A0%2C%22Player%22%3A2%7D"
      assertBool "a replacement session cookie is returned" (any
        (\value -> "cookie-name=" `B.isPrefixOf` value && not ("unknown-session" `B.isInfixOf` value))
        (setCookieValues reply))
  , testCase "all Cookie headers preserve a played move" $ do
      app <- freshApp
      started <- send app methodPost "/FrontController" []
        "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A8%7D"
      let session = cookieValue "cookie-name" started
          game = cookieValue "reversi-game" started
      reply <- send app methodPost "/FrontController"
        [("Cookie", "unrelated=value"), ("Cookie", "cookie-name=" <> session <> "; reversi-game=" <> game)]
        "func=reversiPlay&y=2&x=4"
      statusCode (simpleStatus reply) @?= 200
      assertBool "the played move appears in the callback" ("Moves" `B.isInfixOf` LBS.toStrict (simpleBody reply))
      assertBool "move list contains the played move" (not (B.null (moveList (simpleBody reply))))
  , testCase "requests waiting for one game leave other games responsive" $ do
      sessions <- newSessions
      gameVar <- newMVar =<< newGame (Picker (pure . const 0))
      session <- insert sessions gameVar =<< now
      app <- applicationWith sessions "public" Nothing (Picker (pure . const 0))
      _ <- takeMVar gameVar
      completions <- mapM (const newEmptyMVar) [1 .. (600 :: Int)]
      mapM_ (\done -> do
        _ <- forkIO $ do
          reply <- send app methodPost "/FrontController" [("Cookie", "cookie-name=" <> session)] "func=redraw"
          putMVar done (statusCode (simpleStatus reply))
        pure ()) completions
      other <- timeout 5000000 (send app methodPost "/FrontController" [] "func=reset")
      putMVar gameVar =<< newGame (Picker (pure . const 0))
      assertBool "another game responds within five seconds" (maybe False
        ((== 200) . statusCode . simpleStatus) other)
      statuses <- mapM takeMVar completions
      assertBool "all waiting requests completed" (all (== 200) statuses)
  ]

freshApp :: IO Application
freshApp = application "public" Nothing (Picker (pure . const 0))

send :: Application -> B.ByteString -> B.ByteString -> [(B.ByteString, B.ByteString)]
  -> LBS.ByteString -> IO SResponse
send app method path headers body = runSession (srequest (SRequest
  (defaultRequest { requestMethod = method, rawPathInfo = path,
    requestHeaders = map toHeader headers }) body)) app
  where
    toHeader (name, value) = (fromString (B8.unpack name), value)

setCookieValues :: SResponse -> [B.ByteString]
setCookieValues reply = [value | (name, value) <- simpleHeaders reply, name == "Set-Cookie"]

cookieValue :: B.ByteString -> SResponse -> B.ByteString
cookieValue wanted reply = case [B.takeWhile (/= 59) (B.drop 1 rest)
    | value <- setCookieValues reply, let (name, rest) = B.break (== 61) value,
      name == wanted] of
  value : _ -> value
  [] -> B.empty

moveList :: LBS.ByteString -> B.ByteString
moveList body = case B.breakSubstring marker (LBS.toStrict body) of
  (_, rest) | not (B.null rest) -> B.takeWhile (/= 34) (B.drop (B.length marker) rest)
  _ -> B.empty
  where
    marker = "\"Function\":\"Moves\",\"Param1\":\""

rawRequest :: Int -> B.ByteString -> IO B.ByteString
rawRequest port bytes = do
  socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.connect socket (Socket.SockAddrInet (fromIntegral port)
    (Socket.tupleToHostAddress (127, 0, 0, 1)))
  SocketBytes.sendAll socket bytes
  result <- receive socket []
  Socket.close socket
  pure (B.concat (reverse result))
  where
    receive socket chunks = do
      chunk <- SocketBytes.recv socket 4096
      if B.null chunk then pure chunks else receive socket (chunk : chunks)

checkClientError :: B.ByteString -> IO ()
checkClientError response = do
  let statusLine = B8.takeWhile (/= '\r') response
  assertBool "response status is 4xx" (any (`B.isPrefixOf` statusLine) ["HTTP/1.0 4", "HTTP/1.1 4"])
  assertBool "content type header is present"
    ("X-Content-Type-Options: nosniff" `B.isInfixOf` response)
  assertBool "referrer header is present"
    ("Referrer-Policy: same-origin" `B.isInfixOf` response)
