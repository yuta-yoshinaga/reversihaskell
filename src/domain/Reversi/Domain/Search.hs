-- | Budgeted iterative deepening alpha-beta search.
module Reversi.Domain.Search (bestMoves, cpuBudget, levelBudget) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, newListArray)
import Data.Array.Unboxed ((!))
import Data.Array.Base (unsafeRead, unsafeWrite)
import Data.List (sortBy)
import Data.Ord (comparing)
import Reversi.Domain.Board (Board, Point(..), cells, legalMoves, boardSize)
import Reversi.Domain.Color (Color(..), opponent)
import Reversi.Domain.Setting (Level(..))

-- | Returns the per-move CPU budget.
cpuBudget :: Int -> Int
cpuBudget n = 300000 `div` (2 ^ min 62 n)

-- | Applies the fair level board-size cap.
levelBudget :: Level -> Int -> Int -> Int
levelBudget FairlyStrong n b = min b (100 * n * n)
levelBudget _ _ b = b

-- | Returns indexes of legal moves tied at the best completed depth.
bestMoves :: Board -> Color -> Int -> [Int]
bestMoves board color budget = runST (searchBest board color budget)

data Square = Square !Int !Int !Int

-- | Provides the searchBest operation.
searchBest :: Board -> Color -> Int -> ST s [Int]
searchBest board color budget = do
  let size = boardSize board
      width = size + 2
      total = width * width
      legal = legalMoves board color
      boardCells = cells board
      squares = sortBy (flip (comparing squareValue))
        [makeSquare width size y x | y <- [0 .. size - 1], x <- [0 .. size - 1]]
      bordered = [if r == 0 || c == 0 || r == width - 1 || c == width - 1 then 3
                  else fromIntegral (boardCells ! ((r - 1) * size + c - 1))
                 | r <- [0 .. width - 1], c <- [0 .. width - 1]]
  cellsArray <- newListArray (0, total - 1) bordered :: ST s (STUArray s Int Int)
  squareArray <- newListArray (0, 3 * size * size - 1)
    (concatMap (\(Square at val corner) -> [at, val, corner]) squares)
    :: ST s (STUArray s Int Int)
  flips <- newArray (0, size * size * size * size) 0 :: ST s (STUArray s Int Int)
  flipTop <- newArray (0, 0) 0 :: ST s (STUArray s Int Int)
  state <- newListArray (0, 1) [budget, 0] :: ST s (STUArray s Int Int)
  moveArray <- newListArray (0, max 0 (length legal - 1))
    (map (pointAt width) legal) :: ST s (STUArray s Int Int)
  let count = length legal
  bestLoop cellsArray squareArray flips flipTop state moveArray width (size * size)
    color 0 [0 .. count - 1] []

-- | Provides the squareValue operation.
squareValue :: Square -> Int
squareValue (Square _ value _) = value

-- | Provides the makeSquare operation.
makeSquare :: Int -> Int -> Int -> Int -> Square
makeSquare width size y x = Square at value corner
  where
    dy = min y (size - 1 - y)
    dx = min x (size - 1 - x)
    near = min dy dx
    far = max dy dx
    at = (y + 1) * width + x + 1
    corner = if far == 1 then
      let cy = if y > dy then size - 1 else 0
          cx = if x > dx then size - 1 else 0
      in (cy + 1) * width + cx + 1
      else -1
    value | far == 0 = 100
          | far == 1 && near == 1 = -50
          | far == 1 = -25
          | near == 0 = 8
          | near == 1 = -2
          | otherwise = 1

-- | Provides the pointAt operation.
pointAt :: Int -> Point -> Int
pointAt width (Point y x) = (y + 1) * width + x + 1

-- | Provides the bestLoop operation.
bestLoop :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> Int -> Int -> Color -> Int -> [Int] -> [Int] -> ST s [Int]
bestLoop board squares flips top state moves width squareCount color depth order previous
  | depth >= squareCount = pure previous
  | otherwise = do
      empty <- countEmpty board squares squareCount 0
      if depth >= empty then pure previous else do
        (best, exhausted) <- scoreOrder board squares flips top state moves width squareCount
          color depth order
        if exhausted && depth > 0 then pure previous
          else if exhausted then pure best
          else bestLoop board squares flips top state moves width squareCount color
            (depth + 1) (best ++ filter (`notElem` best) order) best

-- | Provides the countEmpty operation.
countEmpty :: STUArray s Int Int -> STUArray s Int Int -> Int -> Int -> ST s Int
countEmpty board squares count ix
  | ix >= count = pure 0
  | otherwise = do
      at <- unsafeRead squares (ix * 3)
      cell <- unsafeRead board at
      rest <- countEmpty board squares count (ix + 1)
      pure (rest + if cell == 0 then 1 else 0)

-- | Provides the scoreOrder operation.
scoreOrder :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> Int -> Int -> Color -> Int -> [Int] -> ST s ([Int], Bool)
scoreOrder board squares flips top state moves width squareCount color depth order =
  go order (-1073741824) []
  where
    go [] _ best = do
      exhausted <- (== 1) <$> unsafeRead state 1
      pure (best, exhausted)
    go (ix:rest) value best = do
      at <- unsafeRead moves ix
      mark <- unsafeRead top 0
      _ <- playAt board flips top width at color
      score <- negate <$> searchNode board squares flips top state width squareCount (opponent color)
        depth (-1073741824) (negate (value - 1))
      undoAt board flips top at color mark
      exhausted <- (== 1) <$> unsafeRead state 1
      if exhausted && depth > 0 then pure (reverse best, True) else
        let nextValue = max value score
            nextBest = if score > value then [ix] else if score == value then best ++ [ix] else best
        in go rest nextValue nextBest

-- | Provides the searchNode operation.
searchNode :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> STUArray s Int Int -> STUArray s Int Int -> Int -> Int -> Color -> Int -> Int -> Int
  -> ST s Int
searchNode board squares flips top state width squareCount color depth alpha beta
  | depth == 0 = estimate board squares state width squareCount color
  | otherwise = do
      spend state squareCount
      exhausted <- (== 1) <$> unsafeRead state 1
      if exhausted then pure 0 else searchChildren 0 (-1073741824) alpha False
  where
    searchChildren ix value currentAlpha moved
      | ix >= squareCount = if moved then pure value else passOrScore value
      | otherwise = do
          at <- unsafeRead squares (ix * 3)
          cell <- unsafeRead board at
          if cell /= 0 then searchChildren (ix + 1) value currentAlpha moved else do
            mark <- unsafeRead top 0
            didPlay <- playAt board flips top width at color
            if not didPlay then searchChildren (ix + 1) value currentAlpha moved else do
              score <- negate <$> searchNode board squares flips top state width squareCount
                (opponent color) (depth - 1) (negate beta) (negate currentAlpha)
              undoAt board flips top at color mark
              exhausted <- (== 1) <$> unsafeRead state 1
              if exhausted then pure 0 else
                let nextValue = max value score
                    nextAlpha = max currentAlpha nextValue
                in if nextAlpha >= beta then pure nextValue
                   else searchChildren (ix + 1) nextValue nextAlpha True
    passOrScore _ = do
      can <- canMove board squares width squareCount (opponent color)
      if can then negate <$> searchNode board squares flips top state width squareCount
        (opponent color) depth (negate beta) (negate alpha)
      else stones board squares squareCount color >>= pure . (* 100000)

-- | Provides the estimate operation.
estimate :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int
  -> Int -> Int -> Color -> ST s Int
estimate board squares state width count color = do
  spend state count
  estimateLoop 0 0 0 0
  where
    ownColor = colorCode color
    otherColor = colorCode (opponent color)
    estimateLoop ix value own other
      | ix >= count = if own == 0 && other == 0
          then stones board squares count color >>= pure . (* 100000)
          else pure (value + 6 * (own - other))
      | otherwise = do
          at <- unsafeRead squares (ix * 3)
          cell <- unsafeRead board at
          if cell == 0 then do
            a <- legalAt board at width ownColor
            b <- legalAt board at width otherColor
            estimateLoop (ix + 1) value (own + fromEnum a) (other + fromEnum b)
          else do
            raw <- unsafeRead squares (ix * 3 + 1)
            corner <- unsafeRead squares (ix * 3 + 2)
            occupied <- if corner < 0 then pure False else (/= 0) <$> unsafeRead board corner
            let adjusted = if occupied then 8 else raw
                next = if cell == ownColor then value + adjusted else value - adjusted
            estimateLoop (ix + 1) next own other

-- | Provides the spend operation.
spend :: STUArray s Int Int -> Int -> ST s ()
spend state amount = do
  budget <- unsafeRead state 0
  let next = budget - amount
  unsafeWrite state 0 next
  when (next < 0) (unsafeWrite state 1 1)

-- | Provides the canMove operation.
canMove :: STUArray s Int Int -> STUArray s Int Int -> Int -> Int -> Color -> ST s Bool
canMove board squares width count color = loop 0
  where
    loop ix | ix >= count = pure False
    loop ix = do
      at <- unsafeRead squares (ix * 3)
      cell <- unsafeRead board at
      if cell == 0 then do
        yes <- legalAt board at width (colorCode color)
        if yes then pure True else loop (ix + 1)
      else loop (ix + 1)

-- | Provides the stones operation.
stones :: STUArray s Int Int -> STUArray s Int Int -> Int -> Color -> ST s Int
stones board squares count color = loop 0 0
  where
    mine = colorCode color
    loop ix value | ix >= count = pure value
    loop ix value = do
      at <- unsafeRead squares (ix * 3)
      cell <- unsafeRead board at
      loop (ix + 1) (value + if cell == mine then 1 else if cell == 0 then 0 else -1)

-- | Provides the legalAt operation.
legalAt :: STUArray s Int Int -> Int -> Int -> Int -> ST s Bool
legalAt board at width color = go [1, -1, width, -width, width + 1, width - 1,
  -width + 1, -width - 1]
  where
    other = if color == 1 then 2 else 1
    go [] = pure False
    go (step:steps) = do
      first <- unsafeRead board (at + step)
      if first /= other then go steps else scan (at + step * 2) step steps
    scan ix step steps = do
      cell <- unsafeRead board ix
      if cell == other then scan (ix + step) step steps
      else if cell == color then pure True else goRest
      where
        goRest = go steps

-- | Provides the playAt operation.
playAt :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int -> Int
  -> Int -> Color -> ST s Bool
playAt board flips top width at color = do
  mark <- unsafeRead top 0
  forM_ [1, -1, width, -width, width + 1, width - 1, -width + 1, -width - 1] $ \step -> do
    first <- unsafeRead board (at + step)
    when (first == other) $ do
      end <- ray (at + step * 2) step
      if end >= 0 then flipRay (at + step) step end else pure ()
  end <- unsafeRead top 0
  if end == mark then pure False else unsafeWrite board at mine >> pure True
  where
    mine = colorCode color
    other = colorCode (opponent color)
    ray ix step = do
      cell <- unsafeRead board ix
      if cell == other then ray (ix + step) step
      else pure (if cell == mine then ix else -1)
    flipRay ix step end
      | ix == end = pure ()
      | otherwise = do
          unsafeWrite board ix mine
          pointer <- unsafeRead top 0
          unsafeWrite flips pointer ix
          unsafeWrite top 0 (pointer + 1)
          flipRay (ix + step) step end

-- | Provides the undoAt operation.
undoAt :: STUArray s Int Int -> STUArray s Int Int -> STUArray s Int Int -> Int -> Color
  -> Int -> ST s ()
undoAt board flips top at color mark = do
  end <- unsafeRead top 0
  forM_ [mark .. end - 1] $ \ix -> do
    cell <- unsafeRead flips ix
    unsafeWrite board cell other
  unsafeWrite top 0 mark
  unsafeWrite board at 0
  where
    other = colorCode (opponent color)

-- | Provides the colorCode operation.
colorCode :: Color -> Int
colorCode Black = 1
colorCode White = 2
