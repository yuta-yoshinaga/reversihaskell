-- | CPU move selection.
module Reversi.Domain.Cpu (choose) where

import Reversi.Domain.Board (Board, Point(..), boardSize, legalMoves, captureCount, mark, edgeTier, checkEdge, stoneCount, Mark(..))
import Reversi.Domain.Color (Color, opponent)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Domain.Setting (Level(..))
import Reversi.Domain.Search (bestMoves, levelBudget)

-- | Chooses a CPU move while consuming its prescribed initial choice.
choose :: Monad m => Picker m -> Board -> Level -> Color -> Int -> m (Maybe Point)
choose picker board lev color budget = do
  case moves of
    [] -> pure Nothing
    _ -> do
      first <- pick picker (length moves)
      case lev of
        Weak -> pure (atChoice first)
        Strong -> searched
        FairlyStrong -> searched
        Normal -> normal
  where
    moves = legalMoves board color
    searched = do
      let candidates = bestMoves board color (levelBudget lev (boardSize board) budget)
      selected <- pick picker (length candidates)
      pure (candidateAt selected candidates)
    normal =
      let takesAll = filter (\p -> captureCount board color p == Just (stoneCount board (opponent color))) moves
          near = filter ((== Just 1) . edgeTier board) moves
          regular = filter ((/= Just 1) . edgeTier board) moves
          candidates = if null regular then near else regular
          maximums = filter ((== Best) . mark board color) candidates
          fallback = case reverse maximums of
            p:_ -> pure (Just p)
            [] -> do
              i <- pick picker (length candidates)
              pure (case drop i candidates of p:_ -> Just p; [] -> Nothing)
          preferred = if null regular
            then reverse (filter (checkEdge board color) near)
            else concatMap (\tier -> reverse (filter ((== Just tier) . edgeTier board) regular)) [0,2,3]
      in case reverse takesAll of
        p:_ -> pure (Just p)
        [] -> do
          fallbackMove <- fallback
          pure (case preferred of p:_ -> Just p; [] -> fallbackMove)
    atChoice n = case drop n moves of
      p:_ -> Just p
      [] -> Nothing
    candidateAt i candidates = case drop i candidates of
      index:_ -> case drop index moves of p:_ -> Just p; [] -> Nothing
      [] -> Nothing
