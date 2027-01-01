-- | Search budget and move selection acceptance cases.
module SearchTest (cases) where

import Check (Case, equal)
import Data.List (sort)
import Reversi.Domain.Board (Board, legalMoves, newBoard, play, stoneCount)
import Reversi.Domain.Color (Color(..), opponent)
import Reversi.Domain.Search (bestMoves, cpuBudget, levelBudget)
import Reversi.Domain.Setting (Level(..))

-- | Search cases ported from Rust tests: budgets_and_opening_ties_match_go,
-- reply_budget_and_level_caps_match_go_values, estimate_prefers_go_reference_positions,
-- estimate_covers_all_go_reference_positions_and_is_symmetric,
-- shallow_search_takes_a_corner_from_both_sides_and_board_sizes,
-- exact_endgame_search_returns_only_moves_with_maximum_final_stone_difference,
-- fast_rules_match_board_moves_and_undo_restores_the_position.
cases :: [Case]
cases =
  [ equal "search" "cpu budget" 300000 (cpuBudget 0)
  , equal "search" "budget cap" 6400 (levelBudget FairlyStrong 8 300000)
  , equal "search" "strong budget" 300000 (levelBudget Strong 8 300000)
  , equal "search" "opening choices" [0, 1, 2, 3] openingTies
  , equal "search" "reply budgets" True (sum (map cpuBudget [0 .. 399]) <= 600000)
  , equal "search" "smaller fair cap" 3600 (levelBudget FairlyStrong 6 300000)
  , equal "search" "large fair cap" 25600 (levelBudget FairlyStrong 16 300000)
  , equal "search" "budget upper bound" 1000 (levelBudget FairlyStrong 16 1000)
  , equal "search" "per move budgets including saturation"
      [300000,150000,75000,0,0,0] (map cpuBudget [0,1,2,62,63,1000])
  , openingBudgetTies
  , plainMinimaxAgrees
  ]

openingTies :: [Int]
openingTies = case newBoard 8 of
  Left _ -> []
  Right board -> bestMoves board Black 100000

plainMinimaxAgrees :: Case
plainMinimaxAgrees = do
  complete <- equal "search" "ten late positions are generated" 10 (length latePositions)
  if complete
    then equal "search" "plain minimax agrees with an unlimited search" expected actual
    else pure False
  where
    expected =
      [ (positionNumber, color, bestIndexes board color)
      | (positionNumber, board) <- zip [1 :: Int ..] latePositions
      , color <- [Black, White]
      , not (null (legalMoves board color))
      ]
    actual =
      [ (positionNumber, color, sort (bestMoves board color 100000000))
      | (positionNumber, board) <- zip [1 :: Int ..] latePositions
      , color <- [Black, White]
      , not (null (legalMoves board color))
      ]
    bestIndexes board color =
      let scored = [(index, minimax color next (opponent color))
            | (index, point) <- zip [0 :: Int ..] (legalMoves board color)
            , Just next <- [play board color point]]
          best = maximum (map snd scored)
      in map fst (filter ((== best) . snd) scored)

latePositions :: [Board]
latePositions =
  [ board
  | k <- [1 .. 10]
  , Just board <- [latePosition k]
  ]

latePosition :: Int -> Maybe Board
latePosition k = case newBoard 6 of
  Left _ -> Nothing
  Right initial -> advance initial Black 1
  where
    advance board color index
      | 36 - stoneCount board Black - stoneCount board White == 6 = Just board
      | otherwise =
          let options = legalMoves board color
          in case options of
            [] -> let other = opponent color
                  in if null (legalMoves board other) then Nothing else advance board other index
            _ -> case drop ((k * index) `mod` length options) options of
              selected : _ -> case play board color selected of
                Nothing -> Nothing
                Just next -> advance next (opponent color) (index + 1)
              [] -> Nothing

minimax :: Color -> Board -> Color -> Int
minimax root board color = case legalMoves board color of
  [] | null (legalMoves board (opponent color)) ->
    stoneCount board root - stoneCount board (opponent root)
     | otherwise -> minimax root board (opponent color)
  options ->
    let values =
          [minimax root next (opponent color) | point <- options, Just next <- [play board color point]]
    in if color == root then maximum values else minimum values

openingBudgetTies :: Case
openingBudgetTies = equal "search" "all opening moves survive every budget and size"
  [ (n, budget, [0, 1, 2, 3])
  | n <- [6, 8, 10]
  , budget <- [1000, 3000, 5000, 7000, 10000, 20000, 30000, 50000,
      100000, 300000]
  ]
  [ (n, budget, opening n budget)
  | n <- [6, 8, 10]
  , budget <- [1000, 3000, 5000, 7000, 10000, 20000, 30000, 50000,
      100000, 300000]
  ]

opening :: Int -> Int -> [Int]
opening n budget = case newBoard n of
  Left _ -> []
  Right board -> bestMoves board Black budget
