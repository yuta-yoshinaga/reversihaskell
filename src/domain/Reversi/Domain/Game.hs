-- | Runs games and records page events in their required order.
module Reversi.Domain.Game
  ( Move(..), Game, newGame, start, reset, play, replay, continueWith
  , redraw, undo, takeEvents, setting, moves, undone, ended
  ) where

import qualified Data.Text as T
import Data.Text (Text)
import Reversi.Domain.Board (Board, Mark(..), Point(..), boardSize, captureCount, legalMoves,
  mark, newBoard, oldStone, stone, stoneCount)
import qualified Reversi.Domain.Board as Board
import Reversi.Domain.Color (Color(..), colorNumber, opponent)
import Reversi.Domain.Cpu (choose)
import Reversi.Domain.Event (Event(..))
import Reversi.Domain.Picker (Picker(..))
import Reversi.Domain.Search (cpuBudget)
import Reversi.Domain.Setting (Mode(..), Setting(..), defaultSetting, validate,
  endDrawInterval, playCpuInterval, playDrawInterval)

-- | One stone that was placed.
data Move = Move { moveColor :: !Color -- ^ Color that placed the stone.
  , movePoint :: !Point -- ^ Location of the placed stone.
  } deriving (Eq, Show)

-- | A game with its current board, move history, and pending events.
data Game = Game
  { gameBoard :: !Board
  , gameSetting :: !Setting
  , gameTurn :: !Color
  , gameMoves :: ![Move]
  , gameEvents :: ![Event] -- ^ Newest first, so that adding one is cheap.
  , gameEnded :: !Bool
  , gameUndone :: !Bool
  }

-- | Returns the game's settings.
setting :: Game -> Setting
setting = gameSetting

-- | Returns moves in order.
moves :: Game -> [Move]
moves = gameMoves

-- | Reports whether a move was taken back.
undone :: Game -> Bool
undone = gameUndone

-- | Reports whether the result has been announced.
ended :: Game -> Bool
ended = gameEnded

-- | Creates an initial game.
newGame :: Monad m => Picker m -> m Game
newGame picker = snd . takeEvents <$> reset picker (empty defaultSetting)

-- | Starts a new game with validated settings.
start :: Monad m => Picker m -> Setting -> Game -> m (Either Text Game)
start picker proposed game = case validate proposed of
  Left problem -> pure (Left problem)
  Right valid -> Right <$> reset picker ((empty valid) { gameEvents = gameEvents game })

-- | Resets a game and draws its opening position.
reset :: Monad m => Picker m -> Game -> m Game
reset picker game = do
  let cleared = empty (gameSetting game)
      initialTurn = if mode (gameSetting game) == Cpu then player (gameSetting game) else Black
      opening = cleared { gameTurn = initialTurn }
  prepared <- if initialTurn == White
    then do
      let options = legalMoves (gameBoard opening) Black
      selected <- pick picker (length options)
      pure (place Black (safeChoice selected options) opening)
    else pure opening
  pure (drawGame (assist (gameSetting prepared)) prepared)

-- | Plays a row and column, treating every outside coordinate as illegal.
play :: Monad m => Picker m -> Int -> Int -> Game -> m Game
play picker row column game
  | gameEnded game = pure (appendEvent (Moves (moveText game) (hasUndo game)) game)
  | otherwise = case pointAt (gameBoard game) row column of
      Just point | mark (gameBoard game) (gameTurn game) point /= NoMark -> do
        played <- playLegal picker point game
        pure (appendEvent (Moves (moveText played) (hasUndo played)) played)
      _ -> pure (appendEvent (Moves (moveText withError) (hasUndo withError)) withError)
  where
    withError = appendEvent (ViewMsgDlg "エラー" "そのマスには置けません。") game

-- | Rebuilds an unfinished game from its sequence of moves without picking.
replay :: Setting -> [Point] -> Bool -> Either Text Game
replay proposed recorded wasUndone = do
  valid <- validate proposed
  initial <- newBoard (size valid)
  (board, history, turn) <- replayPoints initial [] Black 0 recorded
  if mode valid == Cpu && turn /= player valid
    then Left "the CPU is to move"
    else if null (legalMoves board turn)
      then Left "the game is over"
      else Right (Game board valid turn history [] False wasUndone)

-- | Applies settings that preserve the identity of the current game.
continueWith :: Setting -> Game -> Maybe Game
continueWith proposed game
  | gameEnded game = Nothing
  | mode proposed /= mode (gameSetting game) = Nothing
  | level proposed /= level (gameSetting game) = Nothing
  | player proposed /= player (gameSetting game) = Nothing
  | size proposed /= size (gameSetting game) = Nothing
  | otherwise = Just (drawGame (assist proposed) game { gameSetting = proposed, gameEvents = [] })

-- | Draws the current position, including the result if the game ended.
redraw :: Game -> Game
redraw game
  | gameEnded game = showResult (drawGame False game)
  | otherwise = drawGame (assist (gameSetting game)) game

-- | Takes back the last turn and redraws the position.
undo :: Game -> Game
undo game = case keepCount game of
  Nothing -> redraw game
  Just kept -> case replay (gameSetting game) (map movePoint (take kept (gameMoves game))) True of
    Left _ -> redraw game
    Right restored -> drawGame (assist (gameSetting game)) restored
      { gameEvents = gameEvents game }

-- | Returns queued events and clears them.
takeEvents :: Game -> ([Event], Game)
takeEvents game = (reverse (gameEvents game), game { gameEvents = [] })

-- | Provides the empty operation.
empty :: Setting -> Game
empty proposed = case newBoard (size proposed) of
  Right board -> Game board proposed Black [] [] False False
  Left _ -> Game (mustBoard 8) proposed Black [] [] False False

-- | Provides the mustBoard operation.
mustBoard :: Int -> Board
mustBoard n = case newBoard n of
  Right board -> board
  Left _ -> mustBoard 8

-- | Provides the pointAt operation.
pointAt :: Board -> Int -> Int -> Maybe Point
pointAt board row column
  | row < 0 || column < 0 || row >= boardSize board || column >= boardSize board = Nothing
  | otherwise = Just (Point row column)

-- | Provides the safeChoice operation.
safeChoice :: Int -> [Point] -> Point
safeChoice selected options = case drop selected options of
  point : _ -> point
  [] -> Point 0 0

-- | Provides the place operation.
place :: Color -> Point -> Game -> Game
place color point game = case Board.play (gameBoard game) color point of
  Just board -> game { gameBoard = board, gameMoves = gameMoves game ++ [Move color point] }
  Nothing -> game

-- | Provides the appendEvent operation.
appendEvent :: Event -> Game -> Game
appendEvent event game = game { gameEvents = event : gameEvents game }

-- | Provides the playLegal operation.
playLegal :: Monad m => Picker m -> Point -> Game -> m Game
playLegal picker point original = do
  let placed = place (gameTurn original) point original
      assisted = if assist (gameSetting placed) then drawAll False placed else placed
      shown = showMove point assisted
      other = opponent (gameTurn shown)
      over = isOver shown
      canOther = not (null (legalMoves (gameBoard shown) other))
  if over
    then pure (appendEvent (Wait 0) (endGame shown))
    else if not canOther
      then do
        let passed = showPass other shown
            marked = if assist (gameSetting passed) then drawAll True passed else passed
        pure (appendEvent (Wait 0) marked)
      else if mode (gameSetting shown) == Cpu
        then do
          let waiting = appendEvent (Wait (playCpuInterval (gameSetting shown))) shown
          playCpu picker 0 other waiting
        else do
          let changedTurn = shown { gameTurn = other }
              marked = if assist (gameSetting changedTurn) then drawAll True changedTurn else changedTurn
          pure (appendEvent (Wait 0) (drawChanges marked))

-- | Provides the playCpu operation.
playCpu :: Monad m => Picker m -> Int -> Color -> Game -> m Game
playCpu picker number color game = do
  answer <- choose picker (gameBoard game) (level (gameSetting game)) color (cpuBudget number)
  case answer of
    Nothing -> pure game
    Just point -> do
      let placed = place color point game
          shown = showMove point placed
          drawn = if assist (gameSetting shown) then drawAll True shown else shown
      if isOver drawn
        then pure (endGame drawn)
        else if null (legalMoves (gameBoard drawn) (gameTurn drawn))
          then playCpu picker (number + 1) color (showPass (gameTurn drawn) drawn)
          else pure drawn

-- | Provides the isOver operation.
isOver :: Game -> Bool
isOver game = null (legalMoves (gameBoard game) Black) && null (legalMoves (gameBoard game) White)

-- | Provides the keepCount operation.
keepCount :: Game -> Maybe Int
keepCount game
  | gameEnded game = Nothing
  | otherwise = case [index | (index, move) <- zip [0..] (gameMoves game),
      mode (gameSetting game) == TwoPlayers || moveColor move == gameTurn game] of
      [] -> Nothing
      indices -> Just (last indices)

-- | Provides the hasUndo operation.
hasUndo :: Game -> Bool
hasUndo = maybe False (const True) . keepCount

-- | Provides the moveText operation.
moveText :: Game -> Text
moveText = T.intercalate " " . map formatMove . gameMoves

-- | Provides the formatMove operation.
formatMove :: Move -> Text
formatMove move = T.pack (show (colorNumber (moveColor move)))
  <> T.singleton (toEnum (fromEnum 'a' + x (movePoint move)))
  <> T.pack (show (y (movePoint move) + 1))

-- | Provides the points operation.
points :: Board -> [Point]
points board = [Point row column | row <- [0 .. boardSize board - 1],
  column <- [0 .. boardSize board - 1]]

-- | Provides the draw operation.
draw :: Point -> Game -> Game
draw point game = appendEvent (DrawSingle point (stone (gameBoard game) point)
  (mark (gameBoard game) (gameTurn game) point)
  (maybe 0 id (captureCount (gameBoard game) (gameTurn game) point))) game

-- | Provides the drawAll operation.
drawAll :: Bool -> Game -> Game
drawAll withMarks game = foldl' drawPoint game (points (gameBoard game))
  where
    drawPoint current point
      | withMarks = draw point current
      | otherwise = appendEvent (DrawSingle point (stone (gameBoard current) point) NoMark 0) current

-- | Provides the drawGame operation.
drawGame :: Bool -> Game -> Game
drawGame withMarks game = showTurnAndScore (showMoves (showLastMove (drawAll withMarks
  (drawAll True game))))

-- | Provides the showMove operation.
showMove :: Point -> Game -> Game
showMove point game = drawChanges (showLastMove (draw point game))

-- | Provides the drawChanges operation.
drawChanges :: Game -> Game
drawChanges game = showTurnAndScore (foldl' changed game (points (gameBoard game)))
  where
    changed current point
      | stone (gameBoard current) point /= oldStone (gameBoard current) point =
          draw point (appendEvent (Wait (playDrawInterval (gameSetting current))) current)
      | otherwise = current

-- | Provides the showTurnAndScore operation.
showTurnAndScore :: Game -> Game
showTurnAndScore game = appendEvent (CurStsMsg (score game))
  (appendEvent (CurColMsg message) game)
  where
    message = case mode (gameSetting game) of
      Cpu -> "あなたはプレイヤー" <> number <> "です "
      TwoPlayers -> "プレイヤー" <> number <> "の番です "
    number = T.pack (show (colorNumber (gameTurn game)))

-- | Provides the score operation.
score :: Game -> Text
score game = "プレイヤー1 = " <> T.pack (show (stoneCount (gameBoard game) Black))
  <> " プレイヤー2 = " <> T.pack (show (stoneCount (gameBoard game) White))

-- | Provides the showLastMove operation.
showLastMove :: Game -> Game
showLastMove game = appendEvent (LastMove lastPoint) game
  where
    lastPoint = if gameEnded game && endAnim (gameSetting game) then Nothing
      else movePoint <$> lastMaybe (gameMoves game)

-- | Provides the lastMaybe operation.
lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe (value : rest) = Just (foldl' (\_ next -> next) value rest)

-- | Provides the showMoves operation.
showMoves :: Game -> Game
showMoves game = appendEvent (Moves (moveText game) (hasUndo game)) game

-- | Provides the showPass operation.
showPass :: Color -> Game -> Game
showPass color game = appendEvent (ViewMsgDlg "" message) game
  where
    message = case mode (gameSetting game) of
      Cpu | color == gameTurn game -> "あなたはパスです。"
      Cpu -> "CPUはパスです。"
      TwoPlayers -> "プレイヤー" <> T.pack (show (colorNumber color)) <> "はパスです。"

-- | Provides the endGame operation.
endGame :: Game -> Game
endGame original = finalState
  where
    endedGame = original { gameEnded = True }
    animated = endAnim (gameSetting endedGame)
    prepared = if animated then animateEnd endedGame else endedGame
    afterResult = showResult (appendEvent (Wait 0) prepared)
    finalState = if animated then showTurnAndScore afterResult else afterResult

-- | Provides the animateEnd operation.
animateEnd :: Game -> Game
animateEnd game = animatePairs black white allPoints lastIndex prepared
  where
    black = stoneCount (gameBoard game) Black
    white = stoneCount (gameBoard game) White
    started = appendEvent (Wait (endInterval (gameSetting game)))
      (appendEvent (CurStsMsg "") (appendEvent (CurColMsg "") game))
    cleared = foldl' (flip (replaceStone Nothing)) started allPoints
    prepared = showLastMove (drawAll False cleared)
    allPoints = points (gameBoard game)
    lastIndex = boardSize (gameBoard game) - 1

-- | Provides the animatePairs operation.
animatePairs :: Int -> Int -> [Point] -> Int -> Game -> Game
animatePairs 0 0 _ _ game = game
animatePairs black white (point : rest) lastIndex game =
  let withBlack = if black > 0 then draw point (replaceStone (Just Black) point game) else game
      mirror = Point (lastIndex - y point) (lastIndex - x point)
      withWhite = if white > 0 then draw mirror (replaceStone (Just White) mirror withBlack)
        else withBlack
      next = appendEvent (Wait (endDrawInterval (gameSetting game))) withWhite
  in animatePairs (max 0 (black - 1)) (max 0 (white - 1)) rest lastIndex next
animatePairs _ _ [] _ game = game

-- | Provides the replaceStone operation.
replaceStone :: Maybe Color -> Point -> Game -> Game
replaceStone color point game = case Board.setForcibly (gameBoard game) color point of
  Just board -> game { gameBoard = board }
  Nothing -> game

-- | Provides the showResult operation.
showResult :: Game -> Game
showResult game = appendEvent (ViewMsgDlg "ゲーム終了" (score game <> "\n" <> resultText))
  (appendEvent (GameResult winner recordPlayer recordLevel) game)
  where
    black = stoneCount (gameBoard game) Black
    white = stoneCount (gameBoard game) White
    winner = if black > white then Just Black else if white > black then Just White else Nothing
    isCpu = mode (gameSetting game) == Cpu
    resultText = resultTextBase <> if isCpu && gameUndone game
      then "\n待ったを使ったので、戦績には数えません。"
      else ""
    resultTextBase = case winner of
      Nothing -> "引き分けです。"
      Just color | not isCpu -> "プレイヤー" <> T.pack (show (colorNumber color)) <> "の勝ちです。"
      Just color | color == gameTurn game -> "あなたの勝ちです。"
      Just _ -> "あなたの負けです。"
    recordPlayer = if isCpu && not (gameUndone game) then Just (gameTurn game) else Nothing
    recordLevel = if isCpu && not (gameUndone game) then Just (level (gameSetting game)) else Nothing

-- | Provides the replayPoints operation.
replayPoints :: Board -> [Move] -> Color -> Int -> [Point]
  -> Either Text (Board, [Move], Color)
replayPoints board history turn _ [] = Right (board, history, nextTurn board turn)
replayPoints board history turn index (point : rest) =
  let active = nextTurn board turn
  in case Board.play board active point of
    Nothing -> Left ("move " <> T.pack (show (index + 1)) <> " is illegal")
    Just changed -> replayPoints changed (history ++ [Move active point]) (opponent active)
      (index + 1) rest

-- | Provides the nextTurn operation.
nextTurn :: Board -> Color -> Color
nextTurn board turn
  | null (legalMoves board turn) = opponent turn
  | otherwise = turn
