-- | Acceptance cases for game transitions and event ordering.
module GameTest (cases) where

import Check (Case, equal)
import qualified Data.Text
import Data.Functor.Identity (Identity(..))
import Reversi.Domain
import qualified Reversi.Domain.Board as Board

-- | Deterministic picker that always selects the first choice.
firstPicker :: Picker Identity
firstPicker = Picker (const (Identity 0))

-- | Extracts the successful game produced by start.
startedGame :: Either Data.Text.Text Game -> Game
startedGame (Right game) = game
startedGame (Left _) = runIdentity (newGame firstPicker)

-- | Runs the game acceptance cases.
cases :: [Case]
cases =
  [ moveHistoryCase
  , illegalMoveCase
  , replayCase
  , undoCase
  , continueCase
  , newGameHasNoPendingEvents
  , replayFailureCases
  , twoPlayerEndCase
  , whiteCpuOpeningHandsTurnToWhite
  ]

moveHistoryCase :: Case
moveHistoryCase = do
  let initial = runIdentity (newGame firstPicker)
      started = startedGame (runIdentity (start firstPicker
        defaultSetting { mode = TwoPlayers } initial))
      played = runIdentity (play firstPicker 2 4 started)
  equal "game" "move list and event" ([Move Black (Point 2 4)], True)
    (moves played, Moves "1e3" True `elem` fst (takeEvents played))

illegalMoveCase :: Case
illegalMoveCase = do
  let initial = runIdentity (newGame firstPicker)
      result = runIdentity (play firstPicker minBound maxBound initial)
      (events, _) = takeEvents result
  equal "game" "outside move is rejected" True
    (ViewMsgDlg "エラー" "そのマスには置けません。" `elem` events)

replayCase :: Case
replayCase = do
  let settingTwo = defaultSetting { mode = TwoPlayers }
      valid = replay settingTwo [Point 2 4] False
      invalid = replay settingTwo [Point 0 0] False
  validResult <- equal "game" "replay accepted" (Right [Move Black (Point 2 4)])
    (fmap moves valid)
  if validResult then equal "game" "illegal replay rejected" True (isLeft invalid)
    else pure False
  where
    isLeft (Left _) = True
    isLeft (Right _) = False

undoCase :: Case
undoCase = do
  let two = defaultSetting { mode = TwoPlayers }
      initial = runIdentity (newGame firstPicker)
      started = startedGame (runIdentity (start firstPicker two initial))
      one = runIdentity (play firstPicker 2 4 started)
      twoMoves = runIdentity (play firstPicker 2 5 one)
      restored = undo twoMoves
  equal "game" "undo restores prior move and marks usage" ([Move Black (Point 2 4)], True)
    (moves restored, undone restored)

continueCase :: Case
continueCase = do
  let initial = runIdentity (newGame firstPicker)
      two = defaultSetting { mode = TwoPlayers }
      started = startedGame (runIdentity (start firstPicker two initial))
      update = two { speed = Slow, assist = False }
  equal "game" "display preferences can change" (Just update)
    (setting <$> continueWith update started)

newGameHasNoPendingEvents :: Case
newGameHasNoPendingEvents = do
  let game = runIdentity (newGame firstPicker)
      (events, drained) = takeEvents game
  equal "game" "newGame clears its initial draw events" ([], []) (events, fst (takeEvents drained))

replayFailureCases :: Case
replayFailureCases = do
  let cpuSetting = defaultSetting { mode = Cpu, player = Black }
      twoSetting = defaultSetting { mode = TwoPlayers, size = 6 }
      finished = finishedMoves
      outcomes :: (Either Data.Text.Text String, Either Data.Text.Text String,
        Either Data.Text.Text String)
      outcomes =
        ( fmap (const "accepted") (replay twoSetting [Point 0 0] False)
        , fmap (const "accepted") (replay cpuSetting [Point 2 4] False)
        , fmap (const "accepted") (replay twoSetting finished False)
        )
  equal "game" "replay rejects illegal, CPU-turn, and finished positions"
    (Left "move 1 is illegal", Left "the CPU is to move", Left "the game is over")
    outcomes

twoPlayerEndCase :: Case
twoPlayerEndCase = do
  let plain = finishedGame False
      animated = finishedGame True
      plainEvents = fst (takeEvents plain)
      animatedEvents = fst (takeEvents animated)
      lastPoint = movePoint (lastMove plain)
      tailAfterLastDraw = reverse . takeUntilDraw lastPoint . reverse
      expected =
        [ CurColMsg "プレイヤー2の番です "
        , CurStsMsg "プレイヤー1 = 24 プレイヤー2 = 12"
        , Wait 0
        , GameResult (Just Black) Nothing Nothing
        , ViewMsgDlg "ゲーム終了"
            "プレイヤー1 = 24 プレイヤー2 = 12\nプレイヤー1の勝ちです。"
        , Wait 0
        , Moves "1d2 2c2 1b1 2c1 1d1 2e1 1f1 2e2 1b2 2a2 1a1 2b3 1f2 2e4 1a3 1e3 1b5 2b4 1a5 2a4 1c5 2a6 1f4 2d5 1b6 2f3 1e5 2f5 1c6 2d6 1e6 2f6" False
        ]
      finalScores events = take 1 [message | CurStsMsg message <- reverse events]
  matched <- equal "game" "the end of a two-player game" expected
    (tailAfterLastDraw plainEvents)
  if matched then equal "game" "end animation keeps both final scores"
    (finalScores plainEvents) (finalScores animatedEvents) else pure False
  where
    takeUntilDraw _ [] = []
    takeUntilDraw target (event : rest) = case event of
      DrawSingle point _ _ _ | point == target -> []
      _ -> event : takeUntilDraw target rest
    lastMove game = case reverse (moves game) of
      move : _ -> move
      [] -> Move Black (Point 0 0)
    finishedGame animated =
      let two = defaultSetting { mode = TwoPlayers, size = 6, assist = False, endAnim = animated }
          initial = startedGame (runIdentity (start firstPicker two (runIdentity (newGame firstPicker))))
      in case Board.newBoard 6 of
        Left _ -> initial
        Right board -> playToEnd initial board Black
    playToEnd game board color
      | ended game = game
      | otherwise = case Board.legalMoves board color of
          point : _ -> case Board.play board color point of
            Nothing -> game
            Just nextBoard ->
              let nextGame = runIdentity (play firstPicker (y point) (x point) game)
                  nextColor = if null (Board.legalMoves nextBoard (other color))
                    then color else other color
              in playToEnd nextGame nextBoard nextColor
          [] | null (Board.legalMoves board (other color)) -> game
             | otherwise -> playToEnd game board (other color)
      where
        other Black = White
        other White = Black

whiteCpuOpeningHandsTurnToWhite :: Case
whiteCpuOpeningHandsTurnToWhite = do
  let proposed = defaultSetting { mode = Cpu, player = White, size = 6 }
      initial = runIdentity (newGame firstPicker)
      opening = startedGame (runIdentity (start firstPicker proposed initial))
      squares = [(row, column) | row <- [0 .. 5], column <- [0 .. 5]]
      whiteCanMove = any (isWhiteMove opening) squares
  equal "game" "CPU opening leaves the human player to move" True whiteCanMove
  where
    isWhiteMove game (row, column) =
      let next = runIdentity (play firstPicker row column game)
      in any isWhite (moves next)
    isWhite (Move color _) = color == White

finishedMoves :: [Point]
finishedMoves = go initial Black [] 0
  where
    initial = newBoard 6
    go (Left _) _ recorded (_ :: Int) = recorded
    go (Right board) turn recorded passes
      | passes >= 2 = recorded
      | otherwise = case legalMoves board turn of
          point : _ -> case Board.play board turn point of
            Nothing -> recorded
            Just next -> go (Right next) (opponent turn) (recorded ++ [point]) 0
          [] -> go (Right board) (opponent turn) recorded (passes + 1)
