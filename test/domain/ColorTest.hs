-- | Color protocol acceptance cases.
module ColorTest (cases) where

import Check (Case, equal)
import Reversi.Domain.Color (Color(..), colorFromNumber, colorNumber, opponent)

-- | Color protocol and opponent cases.
cases :: [Case]
cases =
  [ do
      a <- equal "color" "page numbers and opponents match protocol"
        (Just Black, Just White, Nothing, White, 2)
        (colorFromNumber 1, colorFromNumber 2, colorFromNumber 0, opponent Black,
          colorNumber White)
      pure a
  ]
