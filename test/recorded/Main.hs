-- | Replays the server recordings against the in-process application.
module Main (main) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Monad (forM)
import Crypto.Hash.SHA256 (hash)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:? ), FromJSON(..), withObject)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Base16 as Hex
import qualified Data.Map.Strict as M
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Network.HTTP.Types (methodPost, statusCode)
import Network.Wai (defaultRequest, requestHeaders, requestMethod, rawPathInfo)
import Network.Wai.Test (SRequest(..), runSession, srequest)
import qualified Network.Wai as Wai
import qualified Network.Wai.Test as WaiTest
import Reversi.Domain.Picker (Picker(..))
import Reversi.Web.Application (application)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

data Game = Game !String !Word64 ![Step]
data Step = Step !String !Bool !Int !String !String

instance FromJSON Game where
  parseJSON = withObject "Game" $ \object -> Game <$> object .: "name"
    <*> object .: "seed" <*> object .: "steps"

instance FromJSON Step where
  parseJSON = withObject "Step" $ \object -> Step <$> object .: "form"
    <*> (maybe False id <$> object .:? "drop_session")
    <*> object .: "status" <*> object .: "body" <*> object .: "cookie"

main :: IO ()
main = do
  input <- B.readFile "test/golden/cpu_games.jsonl"
  games <- forM (B8.lines input) $ \line -> case Aeson.eitherDecodeStrict' line of
    Left message -> fail message
    Right game -> pure game
  let recorded = map replayCase games ++ [countCase games, twoPlayerCase, fullGameCase]
  defaultMain (testGroup "recorded golden games" recorded)

countCase :: [Game] -> TestTree
countCase games = testCase "recording contains the expected game categories" $ do
  count "mode0-type0-" @?= 24
  count "mode0-type1-" @?= 24
  count "mode0-type2-" @?= 24
  count "mode0-type3-" @?= 24
  count "mode1-" @?= 6
  where
    count prefix = length [() | Game name _ _ <- games, prefix `prefixOf` name]
    prefixOf prefix value = take (length prefix) value == prefix

twoPlayerCase :: TestTree
twoPlayerCase = testCase "two player transcript matches the recording" $ do
  picker <- sequencePicker 1
  app <- application "public" Nothing picker
  client <- newMVar M.empty
  let steps =
        [("no command", ""), ("unknown command", "func=unknown"),
         ("setSetting", twoPlayers 8), ("black 2,4", moveForm 2 4),
         ("white 2,5", moveForm 2 5), ("illegal 0,0", moveForm 0 0),
         ("off board 8,0", moveForm 8 0), ("reset", "func=reset")]
  chunks <- mapM (\(name, form) -> do
    body <- sendForm app client (B8.pack form)
    pure (B8.pack ("== " ++ name ++ "\n") <> body <> "\n")) steps
  wanted <- B.readFile "test/golden/two_player.golden"
  B.concat chunks @?= wanted

fullGameCase :: TestTree
fullGameCase = testCase "full game transcript digest matches the recording" $ do
  picker <- sequencePicker 1
  app <- application "public" Nothing picker
  client <- newMVar M.empty
  opening <- sendForm app client (B8.pack (twoPlayers 6))
  (movesPlayed, transcript) <- playRounds app client 0 0 opening
  assertBool "game reaches an ending" (movesPlayed > 0)
  wanted <- B.readFile "test/golden/full_game.golden"
  let result = "moves=" ++ show movesPlayed ++ " sha256=" ++
        B8.unpack (Hex.encode (hash transcript)) ++ "\n"
  B8.pack result
    @?= wanted

playRounds :: Wai.Application -> MVar (M.Map B.ByteString B.ByteString) -> Int -> Int
  -> B.ByteString -> IO (Int, B.ByteString)
playRounds app client roundNumber total digestSoFar
  | roundNumber >= 100 = assertFailure "full game did not end" >> pure (total, digestSoFar)
  | otherwise = playSquares [0 .. 35] total digestSoFar
  where
    playSquares [] count digestValue = playRounds app client (roundNumber + 1) count digestValue
    playSquares (square:squares) count digestValue = do
      body <- sendForm app client (B8.pack (moveForm (square `div` 6) (square `mod` 6)))
      let illegal = TE.encodeUtf8 (T.pack "そのマスには置けません。") `B.isInfixOf` body
          ended = TE.encodeUtf8 (T.pack "ゲーム終了") `B.isInfixOf` body
          nextCount = count + if illegal then 0 else 1
          nextDigest = digestValue <> body
      if ended then pure (nextCount, nextDigest)
      else playSquares squares nextCount nextDigest

twoPlayers :: Int -> String
twoPlayers boardSize = "func=setSetting&para=%7B%22Mode%22%3A1%2C%22MasuCnt%22%3A" ++
  show boardSize ++ "%7D"

moveForm :: Int -> Int -> String
moveForm row column = "func=reversiPlay&y=" ++ show row ++ "&x=" ++ show column

sendForm :: Wai.Application -> MVar (M.Map B.ByteString B.ByteString) -> B.ByteString
  -> IO B.ByteString
sendForm app jar form = do
  cookies <- readMVar jar
  let cookieHeader = B.intercalate "; "
        [name <> "=" <> value | (name, value) <- M.toList cookies]
      headers = [(fromString "Content-Type", "application/x-www-form-urlencoded")] ++
        if B.null cookieHeader then [] else [(fromString "Cookie", cookieHeader)]
      request = defaultRequest { requestMethod = methodPost, rawPathInfo = "/FrontController",
        requestHeaders = headers }
  response <- runSession (srequest (SRequest request (LBS.fromStrict form))) app
  let responseCookies = filter ((== fromString "Set-Cookie") . fst) (WaiTest.simpleHeaders response)
  _ <- modifyMVar jar $ \entries -> pure
    (foldl update entries (map snd responseCookies), ())
  pure (LBS.toStrict (WaiTest.simpleBody response))

replayCase :: Game -> TestTree
replayCase (Game name seed steps) = testCase name $ do
  picker <- sequencePicker seed
  app <- application "public" Nothing picker
  client <- newMVar M.empty
  mapM_ (replayStep app client name) (zip [0 :: Int ..] steps)

replayStep :: Wai.Application -> MVar (M.Map B.ByteString B.ByteString) -> String
  -> (Int, Step) -> IO ()
replayStep app client gameName
  (index, Step form dropSession wantedStatus wantedBody wantedCookie) = do
  whenDrop dropSession
  cookies <- readMVar client
  let cookieHeader = B.intercalate "; "
        [name <> "=" <> value | (name, value) <- M.toList cookies]
      headers = [(fromString "Content-Type", "application/x-www-form-urlencoded")] ++
        if B.null cookieHeader then [] else [(fromString "Cookie", cookieHeader)]
      request = defaultRequest { requestMethod = methodPost, rawPathInfo = "/FrontController",
        requestHeaders = headers }
  response <- runSession (srequest (SRequest request (LBS.fromStrict (B8.pack form)))) app
  let linesSet = filter ((== fromString "Set-Cookie") . fst) (WaiTest.simpleHeaders response)
  gameCookie <- modifyMVar client $ \jar -> do
    let next = foldl update jar (map snd linesSet)
        value = case [cookie | cookie <- linesSet, "reversi-game=" `B.isPrefixOf` snd cookie] of
          [] -> B.empty
          cookie:_ -> snd cookie
    pure (next, value)
  let body = LBS.toStrict (WaiTest.simpleBody response)
      got = (statusCode (WaiTest.simpleStatus response), digest body,
        if B.null gameCookie then "" else digest gameCookie)
      wanted = (wantedStatus, wantedBody, wantedCookie)
  if got == wanted then pure () else assertFailure
    (gameName ++ " step " ++ show index ++ " form " ++ form ++ "\ngot: " ++ show got ++
      " expected: " ++ show wanted ++ "\ncookie: " ++
      B8.unpack gameCookie ++ "\nbody: " ++ B8.unpack (B.take 2000 body))
  where
    whenDrop True = modifyMVar client $ \jar -> pure (M.delete "cookie-name" jar, ())
    whenDrop False = pure ()

update :: M.Map B.ByteString B.ByteString -> B.ByteString -> M.Map B.ByteString B.ByteString
update jar line = case B.break (== 61) line of
  (name, rest) | not (B.null rest) ->
    let value = B.takeWhile (/= 59) (B.drop 1 rest)
    in if "; Max-Age=0" `B.isInfixOf` line then M.delete name jar else M.insert name value jar
  _ -> jar

sequencePicker :: Word64 -> IO (Picker IO)
sequencePicker seed = do
  state <- newIORef seed
  pure (Picker (next state))
  where
    next :: IORef Word64 -> Int -> IO Int
    next state bound = atomicModifyIORef' state $ \old ->
      let current = old * 6364136223846793005 + 1442695040888963407
          result = if bound <= 0 then 0 else fromIntegral ((current `div` 8589934592)
            `mod` fromIntegral bound)
      in (current, result)

digest :: B.ByteString -> String
digest = B8.unpack . Hex.encode . B.take 8 . hash
