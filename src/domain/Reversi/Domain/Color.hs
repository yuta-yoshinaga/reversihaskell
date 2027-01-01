-- | Page protocol stone colors.
module Reversi.Domain.Color (Color(..), opponent, colorNumber, colorFromNumber) where

-- | A stone color.
data Color
  = Black -- ^ First player color.
  | White -- ^ Second player color.
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Returns the opposing color.
opponent :: Color -> Color
opponent Black = White
opponent White = Black

-- | Returns the page protocol number.
colorNumber :: Color -> Int
colorNumber Black = 1
colorNumber White = 2

-- | Decodes a page protocol number.
colorFromNumber :: Int -> Maybe Color
colorFromNumber 1 = Just Black
colorFromNumber 2 = Just White
colorFromNumber _ = Nothing
