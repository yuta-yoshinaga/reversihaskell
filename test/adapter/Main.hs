-- | Runs adapter tests.
module Main (main) where

import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Functor.Identity (Identity(..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Reversi.Adapter.Controller (Reply(..), Status(..), execute)
import Reversi.Adapter.Presenter (webPresenter)
import Reversi.Adapter.SettingParser (parseSetting)
import Reversi.Domain.Game (Game, newGame, setting)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Domain.Setting (defaultSetting, size)
import Reversi.UseCase (Presenter(..))
import Reversi.Domain.Event (Event(..))
import Reversi.Domain.Board (Mark(..), Point(..))
import Reversi.Domain.Color (Color(..))
import Reversi.Domain.Setting (Level(..))
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- | Runs focused adapter behavior checks.
main :: IO ()
main = defaultMain (testGroup "adapter"
  [ testCase "setting defaults and strict input" parserChecks
  , testCase "controller status and invalid setting" controllerChecks
  , testCase "coordinate parsing saturates without growing integers" atoiChecks
  , testCase "all JSON string escapes" escapeChecks
  , testCase "event fields and defaults" eventChecks
  , testCase "two player transcript matches Go recording" goldenChecks
  ])

parserChecks :: IO ()
parserChecks = do
  parseSetting "null" @?= Right defaultSetting
  mapM_ (\(key, wrong) -> assertBool key (isLeft (parseSetting (T.pack wrong))))
    [("Mode", "{\"Mode\":\"1\"}"), ("Type", "{\"Type\":false}"),
     ("Player", "{\"Player\":0}"), ("Assist", "{\"Assist\":2}"),
     ("GameSpd", "{\"GameSpd\":1.5}"), ("EndAnim", "{\"EndAnim\":null}"),
     ("MasuCntMenu", "{\"MasuCntMenu\":[]}"), ("MasuCnt", "{\"MasuCnt\":\"8\"}"),
     ("EndInterVal", "{\"EndInterVal\":1e1000000000}"),
     ("PlayerColor1", "{\"PlayerColor1\":1}"), ("PlayerColor2", "{\"PlayerColor2\":null}"),
     ("BackGroundColor", "{\"BackGroundColor\":false}"), ("BorderColor", "{\"BorderColor\":{}}")]
  assertBool "decimal integer value is accepted" (not (isLeft (parseSetting "{\"MasuCnt\":1.0}")))
  assertBool "large integer is rejected" (isLeft (parseSetting "{\"MasuCnt\":2147483648}"))
  assertBool "4096 characters are accepted"
    (not (isLeft (parseSetting ("{}" <> T.replicate 4094 " "))))
  assertBool "4097 characters are rejected" (isLeft (parseSetting ("{}" <> T.replicate 4095 " ")))

controllerChecks :: IO ()
controllerChecks = do
  game <- initialGame
  let bad = execute (Picker (pure . const 0)) (Map.fromList
        [("func", "setSetting"), ("para", "{\"MasuCnt\":0}")]) False game
  let (reply, unchanged) = runIdentity bad
  replyStatus reply @?= BadRequest
  size (setting unchanged) @?= 8
  let unknown = execute (Picker (pure . const 0)) Map.empty False game
  let (unknownReply, _) = runIdentity unknown
  unknownReply @?= Reply Ok (outputUnknown webPresenter)

atoiChecks :: IO ()
atoiChecks = do
  game <- initialGame
  let reply coordinate = fst (runIdentity (execute (Picker (pure . const 0))
        (moveText coordinate) False game))
      maxText = T.pack (show (maxBound :: Int))
      minText = T.pack (show (minBound :: Int))
  reply maxText @?= reply (maxText <> "0")
  reply minText @?= reply ("-" <> T.pack (show (negate (toInteger (minBound :: Int)))) <> "0")
  reply (T.replicate 1000000 "9") @?= reply maxText
  where
    moveText coordinate = Map.fromList
      [("func", "reversiPlay"), ("y", coordinate), ("x", "0")]

escapeChecks :: IO ()
escapeChecks = do
  let encoded = output webPresenter [Reversi.Domain.Event.CurColMsg "\"\\\n\r\t\b\f\NUL\SOH\x000b<>&\x2028\x2029é"]
  encoded @?= LBS.fromStrict (TE.encodeUtf8 (T.pack "{\"Auth\":\"[SUCCESS]\",\"Callbacks\":{\"Funcs\":[{\"Function\":\"CurColMsg\",\"Param1\":\"\\\"\\\\\\n\\r\\t\\b\\f\\u0000\\u0001\\u000b\\u003c\\u003e\\u0026\\u2028\\u2029é\",\"Param2\":\"\",\"Param3\":\"\",\"Param4\":\"\",\"Param5\":\"\"}]}}"))

eventChecks :: IO ()
eventChecks = output webPresenter
  [ ViewMsgDlg "t" "m"
  , DrawSingle (Point 1 2) (Just White) Best 3
  , LastMove Nothing
  , GameResult Nothing Nothing Nothing
  , GameResult (Just Black) (Just White) (Just Strong)
  , Moves "1d3" True
  ] @?= LBS.fromStrict (TE.encodeUtf8 (T.pack
    "{\"Auth\":\"[SUCCESS]\",\"Callbacks\":{\"Funcs\":[{\"Function\":\"ViewMsgDlg\",\"Param1\":\"t\",\"Param2\":\"m\",\"Param3\":\"\",\"Param4\":\"\",\"Param5\":\"\"},{\"Function\":\"DrawSingle\",\"Param1\":\"1\",\"Param2\":\"2\",\"Param3\":\"2\",\"Param4\":\"2\",\"Param5\":\"3\"},{\"Function\":\"LastMove\",\"Param1\":\"-1\",\"Param2\":\"-1\",\"Param3\":\"\",\"Param4\":\"\",\"Param5\":\"\"},{\"Function\":\"GameResult\",\"Param1\":\"0\",\"Param2\":\"0\",\"Param3\":\"0\",\"Param4\":\"\",\"Param5\":\"\"},{\"Function\":\"GameResult\",\"Param1\":\"1\",\"Param2\":\"2\",\"Param3\":\"2\",\"Param4\":\"\",\"Param5\":\"\"},{\"Function\":\"Moves\",\"Param1\":\"1d3\",\"Param2\":\"1\",\"Param3\":\"\",\"Param4\":\"\",\"Param5\":\"\"}]}}"))

goldenChecks :: IO ()
goldenChecks = do
  game <- initialGame
  let named = zip ["no command", "unknown command", "setSetting", "black 2,4", "white 2,5",
        "illegal 0,0", "off board 8,0", "reset"]
        [Map.empty, Map.singleton "func" "unknown",
        Map.fromList [("func", "setSetting"), ("para", "{\"Mode\":1,\"MasuCnt\":8}")],
        move 2 4, move 2 5, move 0 0, move 8 0, Map.singleton "func" "reset"]
  let transcript = runIdentity (foldl runStep (pure ("", game)) named)
  let (text, _) = transcript
  golden <- LBS.readFile "test/golden/two_player.golden"
  TE.encodeUtf8 (T.pack text) @?= LBS.toStrict golden
  where
    runStep prior (label, form) = do
      (text, game) <- prior
      let (reply, next) = runIdentity (execute (Picker (pure . const 0)) form False game)
      pure (text <> "== " <> label <> "\n" <> T.unpack (TE.decodeUtf8 (LBS.toStrict (replyBody reply))) <> "\n", next)

initialGame :: IO Game
initialGame = pure (runIdentity (newGame (Picker (pure . const 0))))

move :: Int -> Int -> Map.Map T.Text T.Text
move row column = Map.fromList [("func", "reversiPlay"), ("y", T.pack (show row)),
  ("x", T.pack (show column))]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
