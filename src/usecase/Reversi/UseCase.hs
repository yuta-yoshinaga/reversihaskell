-- | Coordinates domain operations and presents their events.
module Reversi.UseCase
  ( Presenter(..), setSetting, resume, reset, redraw, undo, play
  ) where

import Data.Text (Text)
import Reversi.Domain.Event (Event)
import Reversi.Domain.Game (Game, continueWith, start, takeEvents)
import qualified Reversi.Domain.Game as Game
import Reversi.Domain.Picker (Picker)
import Reversi.Domain.Setting (Setting, validate)

-- | Formats successful events and unknown commands.
data Presenter r = Presenter
  { output :: [Event] -> r
  , outputUnknown :: r
  }

-- | Starts a game using the proposed setting.
setSetting :: Monad m => Presenter r -> Picker m -> Setting -> Game -> m (Either Text (r, Game))
setSetting presenter picker proposed game = do
  result <- start picker proposed game
  pure (fmap (present presenter) result)

-- | Continues a compatible game or starts another game.
resume :: Monad m => Presenter r -> Picker m -> Setting -> Game -> m (Either Text (r, Game))
resume presenter picker proposed game = case validate proposed of
  Left problem -> pure (Left problem)
  Right valid -> case continueWith valid game of
    Just continued -> pure (Right (present presenter continued))
    Nothing -> setSetting presenter picker valid game

-- | Resets a game and presents its events.
reset :: Monad m => Presenter r -> Picker m -> Game -> m (r, Game)
reset presenter picker game = present presenter <$> Game.reset picker game

-- | Redraws a game and presents its events.
redraw :: Presenter r -> Game -> (r, Game)
redraw presenter = present presenter . Game.redraw

-- | Takes back the last turn and presents its events.
undo :: Presenter r -> Game -> (r, Game)
undo presenter = present presenter . Game.undo

-- | Plays a row and column and presents its events.
play :: Monad m => Presenter r -> Picker m -> Int -> Int -> Game -> m (r, Game)
play presenter picker row column game = present presenter <$> Game.play picker row column game

-- | Provides the present operation.
present :: Presenter r -> Game -> (r, Game)
present presenter game = (output presenter events, cleared)
  where
    (events, cleared) = takeEvents game
