-- | Executes page form commands against a game.
module Reversi.Adapter.Controller (Status(..), Reply(..), execute) where

import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Reversi.Adapter.Presenter (webPresenter)
import Reversi.Adapter.SettingParser (parseSetting)
import Reversi.Domain.Game (Game)
import Reversi.Domain.Picker (Picker)
import Reversi.UseCase (Presenter(..))
import qualified Reversi.UseCase as UseCase

-- | Category of a command response.
data Status = Ok | BadRequest | Conflict deriving (Eq, Show)

-- | Status and compact JSON response body.
data Reply = Reply { replyStatus :: !Status, replyBody :: !LBS.ByteString }
  deriving (Eq, Show)

-- | Executes one form command and returns the resulting game.
execute :: Monad m => Picker m -> Map Text Text -> Bool -> Game -> m (Reply, Game)
execute picker form lost game
  | lost && command `elem` ["reset", "redraw", "reversiPlay", "undo"] =
      pure (Reply Conflict (outputUnknown webPresenter), game)
  | command == "setSetting" || command == "resume" = settingCommand
  | command == "reset" = do
      (body, next) <- UseCase.reset webPresenter picker game
      pure (Reply Ok body, next)
  | command == "redraw" = let (body, next) = UseCase.redraw webPresenter game
      in pure (Reply Ok body, next)
  | command == "undo" = let (body, next) = UseCase.undo webPresenter game
      in pure (Reply Ok body, next)
  | command == "reversiPlay" = do
      (body, next) <- UseCase.play webPresenter picker (atoi (Map.lookup "y" form))
        (atoi (Map.lookup "x" form)) game
      pure (Reply Ok body, next)
  | otherwise = pure (Reply Ok (outputUnknown webPresenter), game)
  where
    command = Map.findWithDefault "" "func" form
    settingCommand = case Map.lookup "para" form >>= eitherToMaybe . parseSetting of
      Nothing -> pure (Reply BadRequest (outputUnknown webPresenter), game)
      Just proposed -> do
        result <- if command == "resume"
          then UseCase.resume webPresenter picker proposed game
          else UseCase.setSetting webPresenter picker proposed game
        pure $ case result of
          Left _ -> (Reply BadRequest (outputUnknown webPresenter), game)
          Right (body, next) -> (Reply Ok body, next)

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Left _) = Nothing
eitherToMaybe (Right value) = Just value

atoi :: Maybe Text -> Int
atoi input = case input of
  Nothing -> 0
  Just text -> case parseSigned text of
    Nothing -> 0
    Just value -> fromInteger (max (toInteger (minBound :: Int))
      (min (toInteger (maxBound :: Int)) value))

parseSigned :: Text -> Maybe Integer
parseSigned text = case T.unpack text of
  [] -> Nothing
  '+' : digits -> digitsInteger False digits
  '-' : digits -> digitsInteger True digits
  digits -> digitsInteger False digits

digitsInteger :: Bool -> String -> Maybe Integer
digitsInteger negative digits
  | null digits || any (\digit -> digit < '0' || digit > '9') digits = Nothing
  | otherwise = Just (sign * foldl step 0 digits)
  where
    sign = if negative then -1 else 1
    step acc digit = acc * 10 + toInteger (fromEnum digit - fromEnum '0')

