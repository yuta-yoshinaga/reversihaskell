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
import Network.HTTP.Types (methodHead, methodPost, statusCode)
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod, rawPathInfo)
import Network.Wai.Test (SRequest(..), SResponse(..), runSession, srequest)
import Reversi.Domain.Game (newGame)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application, applicationWith)
import Reversi.Web.Sessions (insert, newSessions, now)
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
