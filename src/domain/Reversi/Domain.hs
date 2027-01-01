-- | Public interface for the Reversi domain.
module Reversi.Domain
  ( module Reversi.Domain.Color, module Reversi.Domain.Setting
  , Point(..), Mark(..), Board, newBoard, boardSize, stone, oldStone, mark
  , captureCount, legalMoves, stoneCount, cells
  , module Reversi.Domain.Event, module Reversi.Domain.Picker, module Reversi.Domain.Game
  , choose, cpuBudget, bestMoves, levelBudget
  ) where

import Reversi.Domain.Board hiding (play, setForcibly, edgeTier, checkEdge)
import Reversi.Domain.Color
import Reversi.Domain.Cpu (choose)
import Reversi.Domain.Event
import Reversi.Domain.Game
import Reversi.Domain.Picker
import Reversi.Domain.Search (bestMoves, cpuBudget, levelBudget)
import Reversi.Domain.Setting
