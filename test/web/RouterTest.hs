-- | Checks HTTP routing, security boundaries, and controller failures.
module RouterTest (tests) where

import Control.Exception (throwIO)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.String (fromString)
import Network.HTTP.Types (methodGet, methodHead, methodPost, statusCode)
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod, rawPathInfo)
import Network.Wai.Test (SRequest(..), SResponse(..), runSession, srequest)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application)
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
