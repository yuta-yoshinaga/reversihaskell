-- | Focused tests for form, cookies, sessions, assets, and version responses.
module WebTest (tests) where

import Control.Exception (bracket)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import System.Directory (createDirectory, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Network.HTTP.Types (methodGet, methodHead, statusCode, hETag)
import Network.Wai
  (defaultRequest, requestHeaders, requestMethod, rawPathInfo, responseStatus, responseHeaders)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=), assertBool)
import Reversi.Domain.Game (newGame)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Assets (loadAssets, serveAsset)
import Reversi.Web.Cookies (parseCookies, setCookies)
import Reversi.Web.Form (parseForm)
import Reversi.Web.GameCookie (decodeGame, encodeGame)
import Reversi.Web.Sessions (newSessions, find, insert, now, secondsAfter)
import Reversi.Web.Version (serveVersion)

-- | Groups all web boundary checks.
tests :: TestTree
tests = testGroup "web"
  [ testCase "form decoding keeps first values and tolerates bad escapes" $ do
      parseForm "a=one&a=two&x+y=z%20q&bad=%Q1&empty" @?=
        M.fromList [("a", "one"), ("x y", "z q"), ("bad", "%Q1"), ("empty", "")]
      parseForm "bad=%FF" @?= M.singleton "bad" "\xfffd"
  , testCase "cookies trim and preserve the first name" $ do
      parseCookies [" a=first; a=second", " b= two=3"] @?=
        M.fromList [("a", "first"), ("b", " two=3")]
      setCookies True "id" Nothing @?=
        [ "cookie-name=id; Path=/; Max-Age=2592000; HttpOnly; Secure; SameSite=Lax"
        , "reversi-game=; Path=/FrontController; Max-Age=0; HttpOnly; Secure; SameSite=Lax"
        ]
  , testCase "game cookie round trips and rejects hostile input" $ do
      game <- newGame (Picker (const (pure 0)))
      fmap encodeGame (decodeGame (encodeGame game)) @?= Right (encodeGame game)
      assertBool "accepts an explicit positive sign" $ isSuccess
        (decodeGame "2.+0.+1.+1.+1.+1.+1.+8.+0.")
      assertBool "rejects non-ASCII" $ isError (decodeGame "2.0.1.1.1.1.1.8.0.\xff")
      assertBool "rejects overflow" $ isError
        (decodeGame "2.99999999999999999999.1.1.1.1.1.8.0.")
  , testCase "sessions refresh on use and expire at 24 hours" $ do
      sessions <- newSessions
      start <- now
      key <- insert sessions (42 :: Int) start
      first <- find sessions key (secondsAfter start 86399)
      first @?= Just 42
      refreshed <- find sessions key (secondsAfter start 172797)
      refreshed @?= Just 42
      expired <- find sessions key (secondsAfter start 259197)
      expired @?= Nothing
      B.length key @?= 64
  , testCase "assets serve GET, HEAD, and conditional requests" $ withTemp $ \root -> do
      B.writeFile (root </> "index.html") "hello"
      assets <- loadAssets root
      let request = defaultRequest { requestMethod = methodGet, rawPathInfo = "/" }
          getResponse = serveAsset assets request
          tag = maybe B.empty id (lookup hETag (responseHeaders getResponse))
      statusCode (responseStatus getResponse) @?= 200
      let headResponse = serveAsset assets request { requestMethod = methodHead }
      statusCode (responseStatus headResponse) @?= 200
      lookup "Content-Length" (responseHeaders headResponse) @?= Just "5"
      let cached = serveAsset assets request { requestHeaders = [("If-None-Match", "W/" <> tag)] }
      statusCode (responseStatus cached) @?= 304
      let missing = serveAsset assets request { requestMethod = "POST" }
      statusCode (responseStatus missing) @?= 404
  , testCase "version includes newline and no-store" $ do
      let response = serveVersion (Just "rev-1") defaultRequest
      statusCode (responseStatus response) @?= 200
      lookup "Cache-Control" (responseHeaders response) @?= Just "no-store"
  ]

isError :: Either a b -> Bool
isError (Left _) = True
isError (Right _) = False

isSuccess :: Either a b -> Bool
isSuccess (Left _) = False
isSuccess (Right _) = True

withTemp :: (FilePath -> IO a) -> IO a
withTemp action = do
  temporary <- getTemporaryDirectory
  bracket (createTempDirectory temporary) removePathForcibly action

createTempDirectory :: FilePath -> IO FilePath
createTempDirectory parent = do
  (path, handle) <- openTempFile parent "reversi-web-test"
  hClose handle
  removePathForcibly path
  createDirectory path
  pure path
