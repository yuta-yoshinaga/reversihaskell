-- | Setting defaults, numeric values, and validation acceptance cases.
module SettingTest (cases) where

import Check (Case, equal)
import qualified Data.Text as T
import Reversi.Domain.Color (Color(..))
import Reversi.Domain.Setting

-- | Runs setting defaults, supported values, intervals, and validation cases.
cases :: [Case]
cases =
  [ do
      a <- equal "setting" "defaults and interval calculation match Go"
        (Cpu, Normal, Black, True, SpeedNormal, (500, 50, 46))
        (mode defaultSetting, level defaultSetting, player defaultSetting, assist defaultSetting,
          speed defaultSetting,
          (playCpuInterval defaultSetting, playDrawInterval defaultSetting,
            endDrawInterval defaultSetting))
      b <- equal "setting" "numeric encodings round trip"
        ((Just TwoPlayers, Just FairlyStrong, Just Slow), (1, 3, 2))
        ((modeFromNumber 1, levelFromNumber 3, speedFromNumber 2),
          (modeNumber TwoPlayers, levelNumber FairlyStrong, speedNumber Slow))
      c <- equal "setting" "rejects invalid modes, levels, and speeds"
        (Nothing, Nothing, Nothing)
        (modeFromNumber 9, levelFromNumber (-1), speedFromNumber 3)
      pure (a && b && c)
  , do
      sizeLow <- equal "setting" "rejects board size below range"
        True (isLeft (validate defaultSetting { size = 5 }))
      sizeHigh <- equal "setting" "rejects board size above range"
        True (isLeft (validate defaultSetting { size = 21 }))
      bytes <- equal "setting" "validates UTF-8 color byte length"
        (False, True)
        (isLeft (validate defaultSetting { playerColor1 = T.replicate 32 "é" }),
          isLeft (validate defaultSetting { playerColor1 = T.replicate 33 "é" }))
      pure (sizeLow && sizeHigh && bytes)
  , do
      a <- equal "setting" "speed intervals follow configured speed and size"
        ((1000, 100, 166), (0, 0, 27))
        (intervals defaultSetting { speed = Slow, size = 6 },
          intervals defaultSetting { speed = Fast, size = 6 })
      pure a
  ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

intervals :: Setting -> (Int, Int, Int)
intervals setting =
  (playCpuInterval setting, playDrawInterval setting, endDrawInterval setting)
