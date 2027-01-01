-- | Parses browser form bodies without rejecting malformed input.
module Reversi.Web.Form (parseForm) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Word (Word8)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

-- | Parses URL-encoded pairs, keeping the first value for each name.
parseForm :: ByteString -> Map Text Text
parseForm input = foldl add M.empty (filter (not . B.null) (B.split 38 input))
  where
    add values segment =
      let (key, rest) = B.break (== 61) segment
          value = if B.null rest then B.empty else B.drop 1 rest
          name = decode key
      in M.insertWith (\_ old -> old) name (decode value) values

-- | Provides the decode operation.
decode :: ByteString -> Text
decode input = TE.decodeUtf8With TEE.lenientDecode output
  where
    (output, _) = B.unfoldrN (B.length input) next 0
    next index
      | index >= B.length input = Nothing
      | byte == 43 = Just (32, index + 1)
      | byte == 37 && index + 2 < B.length input = case
          (hex (B.index input (index + 1)), hex (B.index input (index + 2))) of
            (Just x, Just y) -> Just (x * 16 + y, index + 3)
            _ -> Just (37, index + 1)
      | otherwise = Just (byte, index + 1)
      where
        byte = B.index input index
    hex :: Word8 -> Maybe Word8
    hex byte
      | byte >= 48 && byte <= 57 = Just (byte - 48)
      | byte >= 65 && byte <= 70 = Just (byte - 55)
      | byte >= 97 && byte <= 102 = Just (byte - 87)
      | otherwise = Nothing
