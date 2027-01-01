-- | Board cache, move, and edge acceptance cases.
module BoardTest (cases) where

import Check (Case, equal)
import Reversi.Domain.Board
import Reversi.Domain.Color (Color(..))

-- | Runs board opening, cache, forced update, and edge cases.
cases :: [Case]
cases =
  [ initialMoves
  , maximumCaptureMarks
  , moveUpdatesCaches
  , forcedChangeKeepsCaches
  , edgeTiers
  , checkEdges
  ]

initialMoves :: Case
initialMoves = do
  a <- equal "board" "initial black moves at sizes six and seven"
    ( [Point 1 3, Point 2 4, Point 3 1, Point 4 2]
    , [Point 1 3, Point 2 4, Point 3 1, Point 4 2]
    )
    (movesAt 6, movesAt 7)
  b <- equal "board" "initial black moves at size eight"
    [Point 2 4, Point 3 5, Point 4 2, Point 5 3] (movesAt 8)
  c <- equal "board" "opening marks, counts, and stone totals"
    (True, (2, 2))
    (case newBoard 8 of
      Left _ -> (False, (0, 0))
      Right board ->
        ( all (\point -> mark board Black point == Best
            && captureCount board Black point == Just 1) (legalMoves board Black)
        , (stoneCount board Black, stoneCount board White)
        ))
  pure (a && b && c)

maximumCaptureMarks :: Case
maximumCaptureMarks = do
  let board = either (const Nothing) Just (newBoard 8)
  equal "board" "only moves tied for maximum captures are best"
    (replicate 4 (Just 1, Best))
    (maybe [] (\position ->
      [(captureCount position Black point, mark position Black point)
      | point <- legalMoves position Black]) board)

moveUpdatesCaches :: Case
moveUpdatesCaches = do
  let result = case newBoard 8 of
        Left _ -> Nothing
        Right board -> play board Black (Point 2 4)
  equal "board" "move updates old board, counts, and white legal cache"
    ( [Point 2 3, Point 2 5, Point 4 5]
    , (Best, Best, Best)
    , (4, 1)
    , (Nothing, Just White)
    )
    (case result of
      Nothing -> ([], (NoMark, NoMark, NoMark), (0, 0), (Nothing, Nothing))
      Just board ->
        ( legalMoves board White
        , ( mark board White (Point 2 3), mark board White (Point 2 5)
          , mark board White (Point 4 5))
        , (stoneCount board Black, stoneCount board White)
        , (oldStone board (Point 2 4), oldStone board (Point 3 4))
        ))

forcedChangeKeepsCaches :: Case
forcedChangeKeepsCaches = do
  let initial = newBoard 8
      outsideMove = case initial of
        Left _ -> True
        Right board -> case play board Black (Point 8 0) of
          Nothing -> True
          Just _ -> False
      details = case initial of
        Left _ -> ([], 0, Nothing, Nothing)
        Right board ->
          let changed = setForcibly board (Just Black) (Point 0 0)
          in case changed of
            Nothing -> ([], 0, Nothing, Nothing)
            Just updated ->
              ( legalMoves updated Black
              , stoneCount updated Black
              , stone updated (Point 0 0)
              , oldStone updated (Point 0 0)
              )
  equal "board" "outside move rejected and forced change preserves stale caches"
    (True, ([Point 2 4, Point 3 5, Point 4 2, Point 5 3], 2,
      Just Black, Nothing))
    (outsideMove, details)

edgeTiers :: Case
edgeTiers = do
  let rows =
        [ "01233210", "11....11", "2.2..2.2", "3......3"
        , "3......3", "2.2..2.2", "11....11", "01233210"
        ]
      actual = case newBoard 8 of
        Left _ -> []
        Right board ->
          [ fmap intToChar (edgeTier board (Point row col))
          | row <- [0 .. 7]
          , col <- [0 .. 7]
          ]
  equal "board" "all edge tiers match Go map"
    (map charToMaybe (concat rows)) actual

checkEdges :: Case
checkEdges = do
  let specs =
        [ (Point 0 1, (0, 1)), (Point 1 0, (1, 0)), (Point 1 1, (1, 1))
        , (Point 0 6, (0, -1)), (Point 1 7, (1, 0)), (Point 1 6, (1, -1))
        , (Point 6 0, (-1, 0)), (Point 7 1, (0, 1)), (Point 6 1, (-1, 1))
        , (Point 6 7, (-1, 0)), (Point 7 6, (0, -1)), (Point 6 6, (-1, -1))
        ]
      results = map runEdge specs
  equal "board" "checkEdge covers all corner directions" (replicate 12 (True, False)) results

movesAt :: Int -> [Point]
movesAt n = either (const []) (\board -> legalMoves board Black) (newBoard n)

runEdge :: (Point, (Int, Int)) -> (Bool, Bool)
runEdge (target, (dy, dx)) = case newBoard 8 of
  Left _ -> (False, False)
  Right starting ->
    let cleared = foldl clear starting [Point row col | row <- [0 .. 7], col <- [0 .. 7]]
        endpoint = lastPoint target dy dx
        withOwn = setForcibly cleared (Just Black) endpoint
        noLine = case withOwn of
          Nothing -> False
          Just ownBoard ->
            let prior = Point (y endpoint - dy) (x endpoint - dx)
                withoutOwn = setForcibly ownBoard Nothing endpoint
                withEnemy = withoutOwn >>= \board -> setForcibly board (Just Black) prior
                finalBoard = withEnemy >>= \board -> setForcibly board (Just White) endpoint
            in maybe False (\board -> checkEdge board Black target) finalBoard
    in (maybe False (\board -> checkEdge board Black target) withOwn, noLine)
  where
    clear board point = maybe board id (setForcibly board Nothing point)

lastPoint :: Point -> Int -> Int -> Point
lastPoint (Point row col) dy dx =
  let nextRow = row + dy
      nextCol = col + dx
  in if nextRow < 0 || nextCol < 0 || nextRow >= 8 || nextCol >= 8
       then Point row col
       else lastPoint (Point nextRow nextCol) dy dx

intToChar :: Int -> Char
intToChar value = toEnum (fromEnum '0' + value)

charToMaybe :: Char -> Maybe Char
charToMaybe '.' = Nothing
charToMaybe value = Just value
