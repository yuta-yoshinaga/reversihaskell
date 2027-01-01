-- | Effectful deterministic choice interface.
module Reversi.Domain.Picker (Picker(..)) where

-- | A caller supplied choice effect.
newtype Picker m = Picker
  { pick :: Int -> m Int -- ^ Chooses an integer from the requested range.
  }
