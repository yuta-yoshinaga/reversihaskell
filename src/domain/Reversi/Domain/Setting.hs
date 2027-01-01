-- | Validated settings and animation intervals.
module Reversi.Domain.Setting (Mode(..), Level(..), Speed(..), Setting(..), defaultSetting,
  modeNumber, modeFromNumber, levelNumber, levelFromNumber, speedNumber, speedFromNumber,
  validate, playCpuInterval, playDrawInterval, endDrawInterval) where

import Data.Text (Text, pack)
import qualified Data.Text as T
import Data.Char (ord)
import Reversi.Domain.Color (Color(..))

-- | Game mode.
data Mode
  = Cpu -- ^ Play against the computer.
  | TwoPlayers -- ^ Play with a second human player.
  deriving (Eq, Show, Enum, Bounded)
-- | CPU strength.
data Level
  = Weak -- ^ Weak computer strength.
  | Normal -- ^ Normal computer strength.
  | Strong -- ^ Strong computer strength.
  | FairlyStrong -- ^ Fairly strong computer strength.
  deriving (Eq, Show, Enum, Bounded)
-- | Animation speed.
data Speed
  = Fast -- ^ Fast animation.
  | SpeedNormal -- ^ Normal animation.
  | Slow -- ^ Slow animation.
  deriving (Eq, Show, Enum, Bounded)

-- | User preferences and board configuration.
data Setting = Setting
  { mode :: !Mode -- ^ Game mode.
  , level :: !Level -- ^ Computer strength.
  , player :: !Color -- ^ Human color in computer mode.
  , assist :: !Bool -- ^ Whether legal move hints are shown.
  , speed :: !Speed -- ^ Animation speed.
  , endAnim :: !Bool -- ^ Whether the final animation is enabled.
  , masuCntMenu :: !Int -- ^ Board size menu position.
  , size :: !Int -- ^ Board side length.
  , endInterval :: !Int -- ^ Final animation interval in milliseconds.
  , playerColor1 :: !Text -- ^ Black stone page color.
  , playerColor2 :: !Text -- ^ White stone page color.
  , backgroundColor :: !Text -- ^ Board background page color.
  , borderColor :: !Text -- ^ Board border page color.
  }
  deriving (Eq, Show)

-- | Default page settings.
defaultSetting :: Setting
defaultSetting = Setting Cpu Normal Black True SpeedNormal True 1 8 500 "#000000" "#FFFFFF" "#00FF00" "#000000"

-- | Encodes a mode.
modeNumber :: Mode -> Int
modeNumber = fromEnum
-- | Decodes a mode.
modeFromNumber :: Int -> Maybe Mode
modeFromNumber 0 = Just Cpu
modeFromNumber 1 = Just TwoPlayers
modeFromNumber _ = Nothing
-- | Encodes a level.
levelNumber :: Level -> Int
levelNumber = fromEnum
-- | Decodes a level.
levelFromNumber :: Int -> Maybe Level
levelFromNumber n | n >= 0 && n <= 3 = Just (toEnum n)
                  | otherwise = Nothing
-- | Encodes a speed.
speedNumber :: Speed -> Int
speedNumber Fast = 0
speedNumber SpeedNormal = 1
speedNumber Slow = 2
-- | Decodes a speed.
speedFromNumber :: Int -> Maybe Speed
speedFromNumber 0 = Just Fast
speedFromNumber 1 = Just SpeedNormal
speedFromNumber 2 = Just Slow
speedFromNumber _ = Nothing
-- | Checks supported board dimensions and UTF-8 color lengths.
validate :: Setting -> Either Text Setting
validate s | size s < 6 || size s > 20 = Left (pack ("MasuCnt " ++ show (size s) ++ " is outside the allowed range 6-20"))
           | Just (name, value) <- oversized = Left (pack (name ++ " length " ++ show (utf8Length value) ++ " exceeds maximum 64 bytes"))
           | otherwise = Right s
  where
    colors = [("PlayerColor1", playerColor1 s), ("PlayerColor2", playerColor2 s),
      ("BackGroundColor", backgroundColor s), ("BorderColor", borderColor s)]
    oversized = case filter ((> 64) . utf8Length . snd) colors of
      first : _ -> Just first
      [] -> Nothing
    utf8Length :: Text -> Int
    utf8Length = T.foldl' (\n c -> n + if ord c <= 0x7f then 1 else if ord c <= 0x7ff then 2 else if ord c <= 0xffff then 3 else 4) 0
-- | CPU response delay in milliseconds.
playCpuInterval :: Setting -> Int
playCpuInterval s = case speed s of Fast -> 0; SpeedNormal -> 500; Slow -> 1000
-- | Changed square delay in milliseconds.
playDrawInterval :: Setting -> Int
playDrawInterval s = case speed s of Fast -> 0; SpeedNormal -> 50; Slow -> 100
-- | Final animation delay in milliseconds.
endDrawInterval :: Setting -> Int
endDrawInterval s = divisor `div` (size s * size s) where
  divisor = case speed s of Fast -> 1000; SpeedNormal -> 3000; Slow -> 6000
