-- | Executes page form commands against a game.
module Reversi.Adapter.Controller (Status(..), Reply(..), execute) where

import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text (Text)
import Reversi.Adapter.Presenter (webPresenter)
import Reversi.Adapter.SettingParser (parseSetting)
import Reversi.Domain.Game (Game)
import Reversi.Domain.Picker (Picker)
import Reversi.UseCase (Presenter(..))
import qualified Reversi.UseCase as UseCase

-- | Category of a command response.
data Status = Ok -- ^ Command completed.
  | BadRequest -- ^ The command or setting was invalid.
  | Conflict -- ^ The game session is no longer available.
  deriving (Eq, Show)

-- | Status and compact JSON response body.
data Reply = Reply { replyStatus :: !Status -- ^ HTTP outcome category.
  , replyBody :: !LBS.ByteString -- ^ Compact JSON response bytes.
  }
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

-- | Provides the eitherToMaybe operation.
eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Left _) = Nothing
eitherToMaybe (Right value) = Just value

-- | Provides the atoi operation.
atoi :: Maybe Text -> Int
atoi = maybe 0 parseSigned

-- | Provides the parseSigned operation.
parseSigned :: T.Text -> Int
parseSigned text = case T.uncons text of
  Nothing -> 0
  Just ('+', digits) -> parseDigits False digits
  Just ('-', digits) -> parseDigits True digits
  Just _ -> parseDigits False text

-- | Provides the parseDigits operation.
parseDigits :: Bool -> T.Text -> Int
parseDigits negative digits
  | T.null digits = 0
  | not valid = 0
  | otherwise = signedValue negative magnitude
  where
    limit = if negative then negate (toInteger (minBound :: Int))
      else toInteger (maxBound :: Int)
    (valid, magnitude) = T.foldl' step (True, 0 :: Integer) digits
    step (ok, value) digit
      | digit < '0' || digit > '9' = (False, value)
      | value > limit `div` 10 || (value == limit `div` 10
          && toInteger (fromEnum digit - fromEnum '0') > limit `mod` 10) = (ok, limit)
      | otherwise = (ok, value * 10 + toInteger (fromEnum digit - fromEnum '0'))
    signedValue True value
      | value >= negate (toInteger (minBound :: Int)) = minBound
      | otherwise = negate (fromInteger value)
    signedValue False value
      | value >= toInteger (maxBound :: Int) = maxBound
      | otherwise = fromInteger value

