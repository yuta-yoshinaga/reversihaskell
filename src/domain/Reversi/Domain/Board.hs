-- | Immutable Reversi positions with cached legal moves and stone counts.
module Reversi.Domain.Board
  ( Point(..)
  , Mark(..)
  , Board
  , newBoard
  , boardSize
  , cells
  , stone
  , oldStone
  , mark
  , captureCount
  , legalMoves
  , stoneCount
  , play
  , setForcibly
  , edgeTier
  , checkEdge
  ) where

import Data.Array.Unboxed (UArray, (!), (//), listArray)
import Data.Word (Word8)
import Data.Text (Text)
import qualified Data.Text as T
import Reversi.Domain.Color (Color(..), colorNumber, opponent)

-- | Row and column coordinate.
data Point = Point
  { y :: !Int -- ^ Row from the top.
  , x :: !Int -- ^ Column from the left.
  } deriving (Eq, Ord, Show)

-- | Legal move status.
data Mark
  = NoMark -- ^ Square is not a legal move.
  | Legal -- ^ Legal move with fewer captures than the maximum.
  | Best -- ^ Legal move tied for the maximum capture count.
  deriving (Eq, Show)

-- | Cached immutable board state.
data Board = Board
  { boardSize :: !Int -- ^ Number of squares along each side.
  , cells :: !(UArray Int Word8) -- ^ Row-major cells with zero empty, one black, and two white.
  , old :: !(UArray Int Word8)
  , marksB :: !(UArray Int Word8)
  , marksW :: !(UArray Int Word8)
  , countsB :: !(UArray Int Word8)
  , countsW :: !(UArray Int Word8)
  , movesB :: ![Point]
  , movesW :: ![Point]
  , stonesB :: !Int
  , stonesW :: !Int
  }

-- | Creates the standard starting board for sizes from six through twenty.
newBoard :: Int -> Either Text Board
newBoard n
  | n < 6 || n > 20 = Left ("board size " <> showText n <> " is outside 6-20")
  | otherwise = Right (initial { old = cells initial })
  where
    center = n `div` 2
    base = listArray (0, n * n - 1) [initialCell i | i <- [0 .. n * n - 1]]
    initialCell i
      | i == (center - 1) * n + center - 1 || i == center * n + center = 1
      | i == (center - 1) * n + center || i == center * n + center - 1 = 2
      | otherwise = 0
    initial = recalc n base base

-- | Reads a stone, returning Nothing outside the board or on an empty square.
stone :: Board -> Point -> Maybe Color
stone b p = decode =<< get (cells b) b p

-- | Reads the stone at a square before the last board change.
oldStone :: Board -> Point -> Maybe Color
oldStone b p = decode =<< get (old b) b p

-- | Reads the cached mark at a square.
mark :: Board -> Color -> Point -> Mark
mark b c p = maybe NoMark decodeMark (get (marks b c) b p)

-- | Reads the cached number of captured stones, or Nothing outside the board.
captureCount :: Board -> Color -> Point -> Maybe Int
captureCount b c p = fromIntegral <$> get (counts b c) b p

-- | Lists cached legal moves in row-major order.
legalMoves :: Board -> Color -> [Point]
legalMoves b Black = movesB b
legalMoves b White = movesW b

-- | Counts stones of a color in the last recalculated position.
stoneCount :: Board -> Color -> Int
stoneCount b Black = stonesB b
stoneCount b White = stonesW b

-- | Applies a legal move and refreshes all cached information.
play :: Board -> Color -> Point -> Maybe Board
play b c p = case at b p of
  Just i | mark b c p /= NoMark ->
    let color = fromIntegral (colorNumber c)
        changed = cells b // ((i, color) : [(j, color) | j <- captured b c p])
    in Just (recalc (boardSize b) changed (cells b))
  _ -> Nothing

-- | Replaces a square and records the previous cells without refreshing caches.
setForcibly :: Board -> Maybe Color -> Point -> Maybe Board
setForcibly b c p = case at b p of
  Nothing -> Nothing
  Just i -> Just b
    { cells = cells b // [(i, maybe 0 (fromIntegral . colorNumber) c)], old = cells b }

-- | Returns the corner proximity tier for an edge square.
edgeTier :: Board -> Point -> Maybe Int
edgeTier b (Point row col)
  | row < 0 || col < 0 || row >= n || col >= n = Nothing
  | corner = Just 0
  | tierOne = Just 1
  | tierTwo = Just 2
  | edge = Just 3
  | otherwise = Nothing
  where
    n = boardSize b
    corner = (row == 0 || row == n - 1) && (col == 0 || col == n - 1)
    tierOne = ((row == 0 || row == n - 1) && (col == 1 || col == n - 2))
      || ((col == 0 || col == n - 1) && (row == 1 || row == n - 2))
      || ((row == 1 || row == n - 2) && (col == 1 || col == n - 2))
    tierTwo = ((row == 0 || row == n - 1) && (col == 2 || col == n - 3))
      || ((col == 0 || col == n - 1) && (row == 2 || row == n - 3))
      || ((row == 2 || row == n - 3) && (col == 2 || col == n - 3))
    edge = ((row == 0 || row == n - 1) && col >= 3 && col <= n - 4)
      || ((col == 0 || col == n - 1) && row >= 3 && row <= n - 4)

-- | Tests whether a corner edge has a safe uninterrupted line of stones.
checkEdge :: Board -> Color -> Point -> Bool
checkEdge b c p = any check matchingCases
  where
    n = boardSize b
    row = y p
    col = x p
    cases =
      [ ((row == 0 && col == 1), 0, 1)
      , ((row == 1 && col == 0), 1, 0)
      , ((row == 1 && col == 1), 1, 1)
      , ((row == 0 && col == n - 2), 0, -1)
      , ((row == 1 && col == n - 1), 1, 0)
      , ((row == 1 && col == n - 2), 1, -1)
      , ((row == n - 2 && col == 0), -1, 0)
      , ((row == n - 1 && col == 1), 0, 1)
      , ((row == n - 2 && col == 1), -1, 1)
      , ((row == n - 2 && col == n - 1), -1, 0)
      , ((row == n - 1 && col == n - 2), 0, -1)
      , ((row == n - 2 && col == n - 2), -1, -1)
      ]
    matchingCases = [(dy, dx) | (matches, dy, dx) <- cases, matches]
    check (dy, dx) = scan row col False False dy dx
    scan scanRow scanCol own enemy dy dx
      | scanRow < 0 || scanCol < 0 || scanRow >= n || scanCol >= n = own && not enemy
      | otherwise =
          let value = cells b ! (scanRow * n + scanCol)
              ownNext = own || value == fromIntegral (colorNumber c)
              enemyNext = enemy || (own && value /= 0 && value /= fromIntegral (colorNumber c))
          in if value == 0 && own
               then not enemy
               else scan (scanRow + dy) (scanCol + dx) ownNext enemyNext dy dx

-- | Provides the get operation.
get :: UArray Int Word8 -> Board -> Point -> Maybe Word8
get array b p = (array !) <$> at b p

-- | Provides the at operation.
at :: Board -> Point -> Maybe Int
at b (Point row col)
  | row >= 0 && col >= 0 && row < boardSize b && col < boardSize b =
      Just (row * boardSize b + col)
  | otherwise = Nothing

-- | Provides the decode operation.
decode :: Word8 -> Maybe Color
decode 1 = Just Black
decode 2 = Just White
decode _ = Nothing

-- | Provides the decodeMark operation.
decodeMark :: Word8 -> Mark
decodeMark 1 = Legal
decodeMark 2 = Best
decodeMark _ = NoMark

-- | Provides the marks operation.
marks :: Board -> Color -> UArray Int Word8
marks b Black = marksB b
marks b White = marksW b

-- | Provides the counts operation.
counts :: Board -> Color -> UArray Int Word8
counts b Black = countsB b
counts b White = countsW b

-- | Provides the captured operation.
captured :: Board -> Color -> Point -> [Int]
captured b color (Point row col) = concatMap ray directions
  where
    n = boardSize b
    directions = [(dy, dx) | dy <- [-1 .. 1], dx <- [-1 .. 1], (dy, dx) /= (0, 0)]
    ray (dy, dx) = captureRay (row + dy) (col + dx) dy dx []
    captureRay r c dy dx run
      | r < 0 || c < 0 || r >= n || c >= n = []
      | cells b ! (r * n + c) == fromIntegral (colorNumber (opponent color)) =
          captureRay (r + dy) (c + dx) dy dx ((r * n + c) : run)
      | cells b ! (r * n + c) == fromIntegral (colorNumber color) && not (null run) = run
      | otherwise = []

-- | Provides the recalc operation.
recalc :: Int -> UArray Int Word8 -> UArray Int Word8 -> Board
recalc n board previous = moveCount `seq` Board n board previous marksBlack marksWhite
  countsBlack countsWhite movesBlack movesWhite blackStones whiteStones
  where
    squareCount = n * n
    indices = [0 .. squareCount - 1]
    points = [Point (i `div` n) (i `mod` n) | i <- indices]
    countFor color = listArray (0, squareCount - 1)
      [fromIntegral (if board ! i == 0 then countCaptured n board (colorNumber color) i else 0)
      | i <- indices]
    countsBlack = countFor Black
    countsWhite = countFor White
    maxBlack = maximum (0 : [countsBlack ! i | i <- indices])
    maxWhite = maximum (0 : [countsWhite ! i | i <- indices])
    markArray array maximumCount = listArray (0, squareCount - 1)
      [if count == 0 then 0 else if count == maximumCount then 2 else 1
      | i <- indices, let count = array ! i]
    marksBlack = markArray countsBlack maxBlack
    marksWhite = markArray countsWhite maxWhite
    movesBlack = [pointAt | (i, pointAt) <- zip indices points, countsBlack ! i > 0]
    movesWhite = [pointAt | (i, pointAt) <- zip indices points, countsWhite ! i > 0]
    moveCount = length movesBlack + length movesWhite
    blackStones = length [() | i <- indices, board ! i == fromIntegral (colorNumber Black)]
    whiteStones = length [() | i <- indices, board ! i == fromIntegral (colorNumber White)]

-- | Counts the stones that a move would turn over, without building lists: undo
-- and the game cookie replay whole games, so this runs for every square and move.
-- | Provides the countCaptured operation.
countCaptured :: Int -> UArray Int Word8 -> Int -> Int -> Int
countCaptured n board own i =
  ray (-1) (-1) + ray (-1) 0 + ray (-1) 1 + ray 0 (-1)
    + ray 0 1 + ray 1 (-1) + ray 1 0 + ray 1 1
  where
    !row = i `quot` n
    !col = i `rem` n
    !enemy = 3 - own
    ray :: Int -> Int -> Int
    ray !dy !dx = walk (row + dy) (col + dx) 0
      where
        walk :: Int -> Int -> Int -> Int
        walk !r !c !run
          | r < 0 || c < 0 || r >= n || c >= n = 0
          | value == enemy = walk (r + dy) (c + dx) (run + 1)
          | value == own = run
          | otherwise = 0
          where
            value = fromIntegral (board ! (r * n + c))

-- | Provides the showText operation.
showText :: Int -> Text
showText = T.pack . show
