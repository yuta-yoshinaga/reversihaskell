-- | Parses browser form bodies without rejecting malformed input.
module Reversi.Web.Form (parseForm) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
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

decode :: ByteString -> Text
decode = TE.decodeUtf8With TEE.lenientDecode . B.pack . go . B.unpack
  where
    go [] = []
    go (43 : rest) = 32 : go rest
    go (37 : a : b : rest) = case (hex a, hex b) of
      (Just x, Just y) -> (x * 16 + y) : go rest
      _ -> 37 : go (a : b : rest)
    go (byte : rest) = byte : go rest
    hex byte
      | byte >= 48 && byte <= 57 = Just (byte - 48)
      | byte >= 65 && byte <= 70 = Just (byte - 55)
      | byte >= 97 && byte <= 102 = Just (byte - 87)
      | otherwise = Nothing
