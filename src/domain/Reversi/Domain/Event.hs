-- | Events consumed by the page renderer.
module Reversi.Domain.Event (Event(..)) where

import Data.Text (Text)
import Reversi.Domain.Board (Mark, Point)
import Reversi.Domain.Color (Color)
import Reversi.Domain.Setting (Level)

-- | One page drawing or status event.
data Event
  = DrawSingle !Point !(Maybe Color) !Mark !Int -- ^ Updates one square and its capture hint.
  -- | Displays the current color message.
  | CurColMsg !Text
  -- | Displays the current stone count message.
  | CurStsMsg !Text
  -- | Displays a dialog title and body.
  | ViewMsgDlg !Text !Text
  -- | Waits for a number of milliseconds.
  | Wait !Int
  -- | Marks the previous move, or clears the mark.
  | LastMove !(Maybe Point)
  -- | Announces the winner and optional CPU record context.
  | GameResult !(Maybe Color) !(Maybe Color) !(Maybe Level)
  -- | Sends formatted move history and undo availability.
  | Moves !Text !Bool
  deriving (Eq, Show)
