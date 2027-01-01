-- | Encodes and validates unfinished games in browser cookies.
module Reversi.Web.GameCookie (encodeGame, decodeGame) where

import qualified Data.ByteString.Char8 as B
import Data.ByteString (ByteString)
import Data.Int (Int32)
import Data.List (intercalate)
import Data.Char (ord)
import Data.Text (Text)
import Reversi.Domain.Color (Color(..))
import Reversi.Domain.Board (Point(..))
import Reversi.Domain.Game (Game, replay, moves, undone, setting, Move(..))
import Reversi.Domain.Setting

-- | Encodes settings, the undo flag, and move coordinates.
encodeGame :: Game -> ByteString
encodeGame game = B.pack $ "2." ++ intercalate "." numbers ++ "." ++ moveText
  where
    config = setting game
    numbers = map show
      [ modeNumber (mode config), levelNumber (level config), colorValue (player config)
      , bool (assist config), speedNumber (speed config), bool (endAnim config), size config
      , bool (undone game)
      ]
    moveText = concatMap (\m -> [base36 (y (movePoint m)), base36 (x (movePoint m))]) (moves game)
    bool False = 0
    bool True = 1
    colorValue Black = 1
    colorValue White = 2

-- | Decodes a cookie, rejecting malformed numbers and move encodings.
decodeGame :: ByteString -> Either Text Game
decodeGame input
  | B.length input > 864 || B.any ((>= 128) . ord) input =
      Left "saved game is too long or not ASCII"
  | otherwise = case B.split '.' input of
      ["2", a,b,c,d,e,f,g,h,state] -> decodeFields [a,b,c,d,e,f,g,h] state
      _ -> Left "unknown saved game format"
  where
    decodeFields fields state = do
      nums <- traverse number fields
      case nums of
        [m,l,p,a,s,e,n,u] -> do
          md <- maybe (Left "invalid mode") Right (modeFromNumber m)
          lv <- maybe (Left "invalid level") Right (levelFromNumber l)
          col <- case p of
            1 -> Right Black
            2 -> Right White
            _ -> Left "invalid player color"
          sp <- maybe (Left "invalid speed") Right (speedFromNumber s)
          flag <- bit e
          undoFlag <- bit u
          if a < 0 || a > 1 then Left "invalid assist flag" else pure ()
          points <- parseMoves state
          let proposed = defaultSetting { mode = md, level = lv, player = col, assist = a == 1,
                speed = sp, endAnim = flag, size = n }
          valid <- validate proposed
          replay valid points undoFlag
        _ -> Left "invalid saved setting"
    number bytes = case B.unpack bytes of
      [] -> Left "invalid saved setting"
      first:rest ->
        let sign = if first == '-' || first == '+' then [first] else []
            digits = if null sign then first : rest else rest
            negative = first == '-'
        in if null digits || any (\c -> c < '0' || c > '9') digits
             then Left "invalid saved setting"
             else let magnitude = foldl' (\total digit -> total * 10 + toInteger (ord digit - ord '0')) 0 digits
                      value = if negative then negate magnitude else magnitude
                  in if value >= toInteger (minBound :: Int32)
                        && value <= toInteger (maxBound :: Int32)
                       then Right (fromInteger value)
                       else Left "invalid saved setting"
    bit 0 = Right False
    bit 1 = Right True
    bit _ = Left "invalid flag"
    parseMoves bytes
      | odd (B.length bytes) = Left "invalid move list"
      | B.any (\x -> not (digit x)) bytes = Left "invalid move list"
      | otherwise = traverse pair [0,2 .. B.length bytes - 2]
      where
        pair i = case (B.index bytes i, B.index bytes (i + 1)) of
          (r,c) -> Right (Point (value r) (value c))
        digit x = (x >= '0' && x <= '9') || (x >= 'a' && x <= 'z')
        value x | x <= '9' = ord x - ord '0'
                | otherwise = ord x - ord 'a' + 10

-- | Provides the base36 operation.
base36 :: Int -> Char
base36 value = case drop value "0123456789abcdefghijklmnopqrstuvwxyz" of
  character:_ -> character
  [] -> '0'

