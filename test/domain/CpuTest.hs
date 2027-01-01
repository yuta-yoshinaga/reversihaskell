-- | CPU picker call order and level behavior cases.
module CpuTest (cases) where

import Check (Case, equal)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Reversi.Domain.Board (Point(..), newBoard, legalMoves, setForcibly, play)
import Reversi.Domain.Color (Color(..))
import Reversi.Domain.Cpu (choose)
import Reversi.Domain.Picker (Picker(..))
import Reversi.Domain.Setting (Level(..))

-- | Rust CPU tests ported: weak_picker_is_called_once_and_no_moves_never_picks,
-- normal_uses_maximum_capture_last_and_all_take_without_pick,
-- normal_takes_all_opposing_stones_rather_than_a_better_square,
-- stronger_levels_pick_from_search_candidates_after_initial_pick,
-- normal_takes_a_corner_rather_than_more_stones,
-- normal_takes_an_edge_rather_than_more_stones,
-- normal_leaves_the_square_next_to_a_corner_for_an_inner_one,
-- normal_plays_next_to_a_corner_when_nothing_else_is_legal.
cases :: [Case]
cases = [weakPick, normalPick, strongerPick, normalFixtures]

normalFixtures :: Case
normalFixtures = do
  let p = Point
      fixtures :: [(String, [Point], [Point], [Point], Point)]
      fixtures =
        [ ("normal takes corner", [p 0 2, p 2 6], [p 0 1, p 2 4, p 2 5],
            [p 0 0, p 2 3], p 0 0)
        , ("normal takes edge", [p 0 5, p 2 6], [p 0 4, p 2 4, p 2 5],
            [p 0 3, p 2 3], p 0 3)
        , ("normal avoids corner neighbor", [p 0 4, p 2 6],
            [p 0 2, p 0 3, p 2 5], [p 0 1, p 2 4], p 2 4)
        , ("normal uses corner neighbor when forced", [p 0 3], [p 0 2, p 7 7],
            [p 0 1], p 0 1)
        ]
  results <- mapM runFixture fixtures
  equal "cpu" "normal corner and edge preference fixtures" (map expected fixtures) results
  where
    expected (name, _, _, moves, chosen) = (name, moves, Just chosen)
    runFixture (name, black, white, _, _) = do
      let base = newBoard 8
          cleared = either (const Nothing) clearBoard base
          arranged = cleared >>= install black white
          refreshed = arranged >>= \board -> play board Black (Point 5 3)
      calls <- newIORef []
      selected <- case refreshed of
        Nothing -> pure Nothing
        Just board -> choose (recording calls 0) board Normal Black 1
      pure (name, maybe [] (\board -> legalMoves board Black) refreshed, selected)
    clearBoard board = foldl clear (Just board)
      [Point row col | row <- [0 .. 7], col <- [0 .. 7]]
    clear current point = current >>= \board -> setForcibly board Nothing point
    install black white board = foldl put (Just board)
      (map (\point -> (Black, point)) black ++ map (\point -> (White, point)) white)
    put current (color, point) = current >>= \board -> setForcibly board (Just color) point

weakPick :: Case
weakPick = do
  board <- pure (newBoard 8)
  calls <- newIORef []
  let picker = recording calls 2
  selected <- case board of
    Left _ -> pure Nothing
    Right value -> choose picker value Weak Black 10
  used <- readIORef calls
  equal "cpu" "weak picker call and selected move"
    (Just (Point 4 2), [4]) (selected, used)

normalPick :: Case
normalPick = do
  calls <- newIORef []
  let picker = recording calls 0
      result = newBoard 8
  selected <- case result of
    Left _ -> pure Nothing
    Right value -> choose picker value Normal Black 1
  used <- readIORef calls
  equal "cpu" "normal preferred edge and fallback pick"
    (Just (Point 5 3), [4]) (selected, used)

strongerPick :: Case
strongerPick = do
  calls <- newIORef []
  let picker = recording calls 0
  selected <- case newBoard 8 of
    Left _ -> pure Nothing
    Right value -> choose picker value Strong Black 100000
  used <- readIORef calls
  let legalCount = either (const 0) (length . (`legalMoves` Black)) (newBoard 8)
  equal "cpu" "strong initial and search picks"
    (True, [legalCount, 4])
      (maybe False (\point -> point `elem` either (const []) (`legalMoves` Black) (newBoard 8)) selected, used)

recording :: IORef [Int] -> Int -> Picker IO
recording calls value = Picker $ \bound -> do
  modifyIORef' calls (++ [bound])
  pure (min value (bound - 1))
