-- | Checks HTTP routing, security boundaries, and controller failures.
module RouterTest (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.MVar (newMVar)
import Control.Exception (throwIO)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.String (fromString)
import Network.HTTP.Types (methodGet, methodHead, methodPost, statusCode)
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod, rawPathInfo)
import Network.Wai.Test (SRequest(..), SResponse(..), runSession, srequest)
import Reversi.Domain.Game (newGame)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application, applicationWith)
import Reversi.Web.Sessions (insert, newSessions, now)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- | Groups in-process Router checks.
tests :: TestTree
tests = testGroup "router"
  [ testCase "version and asset responses carry security headers" $ do
      app <- application "public" (Just "revision") (Picker (pure . const 0))
      version <- send app methodGet "/version" [] LBS.empty
      statusCode (simpleStatus version) @?= 200
      simpleBody version @?= "revision\n"
      assertSecure version
      missing <- send app methodGet "/missing" [] LBS.empty
      statusCode (simpleStatus missing) @?= 404
      assertSecure missing
  , testCase "cross-site posts are refused without cookies" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodPost "/FrontController" [("Sec-Fetch-Site", "cross-site")]
        "func=reset"
      statusCode (simpleStatus reply) @?= 403
      simpleBody reply @?= LBS.empty
      assertSecure reply
      assertBool "no cookies set" (null (filter ((== "Set-Cookie") . fst) (simpleHeaders reply)))
  , testCase "a controller request returns JSON and cookies" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodPost "/FrontController" [] "func=reset"
      statusCode (simpleStatus reply) @?= 200
      lookup "Content-Type" (simpleHeaders reply) @?= Just "application/json"
      assertBool "sets session and game cookies"
        (length (filter ((== "Set-Cookie") . fst) (simpleHeaders reply)) == 2)
      assertSecure reply
  , testCase "oversized forms are treated as empty" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodPost "/FrontController" [] (LBS.fromStrict (B.replicate 1048577 120))
      statusCode (simpleStatus reply) @?= 200
      assertBool "request completes with JSON" ("application/json" `elem`
        map snd (filter ((== "Content-Type") . fst) (simpleHeaders reply)))
  , testCase "HEAD version response has no body" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodHead "/version" [] LBS.empty
      statusCode (simpleStatus reply) @?= 200
      simpleBody reply @?= LBS.empty
      assertSecure reply
  , testCase "picker exceptions return 500 and preserve the session game" $ do
      firstPick <- newIORef True
      let picker = Picker $ \_ -> do
            shouldFail <- atomicModifyIORef' firstPick (\value -> (False, value))
            if shouldFail then throwIO (userError "picker failed") else pure 0
      app <- application "public" Nothing picker
      started <- send app methodPost "/FrontController" [] "func=reset"
      let cookies = [B.takeWhile (/= 59) (B.drop 1 (B.dropWhile (/= 61) value))
            | (name, value) <- simpleHeaders started, name == "Set-Cookie"]
          cookieHeader = B.intercalate "; " (zipWith (\name value -> name <> "=" <> value)
            ["cookie-name", "reversi-game"] cookies)
      failed <- send app methodPost "/FrontController" [("Cookie", cookieHeader)]
        "func=setSetting&para=%7B%22Mode%22%3A0%2C%22Player%22%3A2%7D"
      statusCode (simpleStatus failed) @?= 500
      preserved <- send app methodPost "/FrontController" [("Cookie", cookieHeader)] "func=redraw"
      statusCode (simpleStatus preserved) @?= 200
      simpleBody preserved @?= simpleBody started
      assertSecure failed
  , testCase "unknown session identifiers are replaced" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodPost "/FrontController"
        [("Cookie", "cookie-name=unknown-session")]
        "func=setSetting&para=%7B%22Mode%22%3A0%2C%22Player%22%3A2%7D"
      let sessionCookies = [B.takeWhile (/= 59) value | (name, value) <- simpleHeaders reply,
            name == "Set-Cookie", "cookie-name=" `B.isPrefixOf` value]
      assertBool "a new session cookie is returned" (not (null sessionCookies))
      assertBool "the unknown identifier is not returned"
        (all (/= "cookie-name=unknown-session") sessionCookies)
  , testCase "all Cookie headers are read in their original order" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      started <- send app methodPost "/FrontController" [] "func=reset"
      let session = maybe B.empty (B.takeWhile (/= 59))
            (lookup "Set-Cookie" (simpleHeaders started))
      let sessionValue = B.drop (B.length "cookie-name=") session
      resumed <- send app methodPost "/FrontController"
        [("Cookie", "other=value"),
         ("Cookie", "cookie-name=" <> sessionValue)] "func=redraw"
      statusCode (simpleStatus resumed) @?= 200
  , testCase "requests waiting for one game leave other games responsive" $ do
      sessions <- newSessions
      gameVar <- newMVar =<< newGame (Picker (pure . const 0))
      session <- insert sessions gameVar =<< now
      app <- applicationWith sessions "public" Nothing (Picker (pure . const 0))
      _ <- takeMVar gameVar
      completions <- mapM (const newEmptyMVar) [1 .. (600 :: Int)]
      mapM_ (\done -> do
          _ <- forkIO $ do
            reply <- send app methodPost "/FrontController"
              [("Cookie", "cookie-name=" <> session)] "func=redraw"
            putMVar done (statusCode (simpleStatus reply))
          pure ()) completions
      other <- timeout 5000000
        (send app methodPost "/FrontController" [] "func=reset")
      putMVar gameVar =<< newGame (Picker (pure . const 0))
      assertBool "another game responds within five seconds" (maybe False
        ((== 200) . statusCode . simpleStatus) other)
      statuses <- mapM takeMVar completions
      assertBool "all waiting requests completed" (all (== 200) statuses)
  , testCase "lost sessions reject game commands and accept settings" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      let lost = [("Cookie", "cookie-name=unknown-session")]
      mapM_ (\command -> do
        reply <- send app methodPost "/FrontController" lost ("func=" <> command)
        statusCode (simpleStatus reply) @?= 409
        simpleBody reply @?= "{\"Auth\":\"\",\"Callbacks\":{\"Funcs\":[]}}"
        assertBool "lost commands do not set cookies"
          (null (filter ((== "Set-Cookie") . fst) (simpleHeaders reply))))
        ["reset", "redraw", "undo", "reversiPlay"]
      mapM_ (\command -> do
        reply <- send app methodPost "/FrontController" lost ("func=" <> command <> "&para=null")
        statusCode (simpleStatus reply) @?= 200)
        ["setSetting", "resume"]
  , testCase "HTTPS responses mark both cookies Secure" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      reply <- send app methodPost "/FrontController" [("X-Forwarded-Proto", "https")]
        "func=reset"
      let cookies = map snd (filter ((== "Set-Cookie") . fst) (simpleHeaders reply))
      assertBool "two cookies are set" (length cookies == 2)
      assertBool "each cookie is secure" (all (B.isInfixOf "; Secure") cookies)
      assertBool "each cookie is HttpOnly and SameSite" (all
        (\cookie -> B.isInfixOf "; HttpOnly" cookie && B.isInfixOf "; SameSite=Lax" cookie)
        cookies)
  , testCase "the first duplicate session cookie wins" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      started <- send app methodPost "/FrontController" [] "func=reset"
      let session = maybe B.empty (B.takeWhile (/= 59))
            (lookup "Set-Cookie" (simpleHeaders started))
          value = B.drop (B.length "cookie-name=") session
      reply <- send app methodPost "/FrontController"
        [("Cookie", "cookie-name=" <> value <> "; cookie-name=unknown-session")]
        "func=redraw"
      statusCode (simpleStatus reply) @?= 200
  , testCase "a saved game continues after its session is lost" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      started <- send app methodPost "/FrontController" []
        "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A8%7D"
      let cookieValues = [B.takeWhile (/= 59) value | (name, value) <- simpleHeaders started,
            name == "Set-Cookie"]
          gameCookie = maybe B.empty id (lookup "reversi-game"
            [(B.takeWhile (/= 61) value, B.drop 13 value) | value <- cookieValues])
      played <- send app methodPost "/FrontController"
        [("Cookie", "cookie-name=unknown-session; reversi-game=" <> gameCookie)]
        "func=reversiPlay&y=2&x=4"
      statusCode (simpleStatus played) @?= 200
      resumed <- send app methodPost "/FrontController"
        [("Cookie", "cookie-name=unknown-session; reversi-game=" <> gameCookie)] "func=redraw"
      statusCode (simpleStatus resumed) @?= 200
      assertBool "replacement session cookie does not reuse the unknown id"
        (all (not . B.isInfixOf "cookie-name=unknown-session")
          (map snd (filter ((== "Set-Cookie") . fst) (simpleHeaders resumed))))
  , testCase "invalid settings leave an existing game unchanged" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      _ <- send app methodPost "/FrontController" []
        "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A8%7D"
      played <- send app methodPost "/FrontController" [] "func=reversiPlay&y=2&x=4"
      statusCode (simpleStatus played) @?= 200
      before <- send app methodPost "/FrontController" [] "func=redraw"
      bad <- send app methodPost "/FrontController" []
        "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A21%7D"
      statusCode (simpleStatus bad) @?= 400
      after <- send app methodPost "/FrontController" [] "func=redraw"
      simpleBody after @?= simpleBody before
  , testCase "non-ASCII unrelated cookies preserve a known session" $ do
      app <- application "public" Nothing (Picker (pure . const 0))
      started <- send app methodPost "/FrontController" [] "func=reset"
      let session = maybe B.empty (B.takeWhile (/= 59))
            (lookup "Set-Cookie" (simpleHeaders started))
      before <- send app methodPost "/FrontController" [("Cookie", session)] "func=redraw"
      after <- send app methodPost "/FrontController"
        [("Cookie", session <> "; other-cookie=" <> B.pack [230,151,165,230,156,172])]
        "func=redraw"
      statusCode (simpleStatus after) @?= 200
      simpleBody after @?= simpleBody before
  ]

send :: Application -> B.ByteString -> B.ByteString -> [(B.ByteString, B.ByteString)]
  -> LBS.ByteString -> IO SResponse
send app method path headers body = runSession
  (srequest (SRequest (defaultRequest { requestMethod = method, rawPathInfo = path,
    requestHeaders = map toHeader headers }) body)) app
  where
    toHeader (name, value) = (fromString (B8.unpack name), value)

assertSecure :: SResponse -> IO ()
assertSecure reply = do
  lookup "X-Content-Type-Options" (simpleHeaders reply) @?= Just "nosniff"
  lookup "Referrer-Policy" (simpleHeaders reply) @?= Just "same-origin"
