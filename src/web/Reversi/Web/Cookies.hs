-- | Reads and writes the browser's two session cookies.
module Reversi.Web.Cookies (parseCookies, setCookies) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)

-- | Parses cookie headers, keeping the first cookie with each name.
parseCookies :: [ByteString] -> Map ByteString ByteString
parseCookies = foldl add M.empty . concatMap (B.split 59)
  where
    add values part = case B.break (== 61) (trim part) of
      (name, rest) | not (B.null rest) -> M.insertWith (\_ old -> old) name (B.drop 1 rest) values
      _ -> values
    trim = B.dropWhile space . B.dropWhileEnd space
    space byte = byte == 32 || byte == 9

-- | Builds the session and game Set-Cookie values.
setCookies :: Bool -> ByteString -> Maybe ByteString -> [ByteString]
setCookies secure session game =
  [ line "cookie-name" session "/" 2592000
  , line "reversi-game" (maybe B.empty id game) "/FrontController" (maybe 0 (const 2592000) game)
  ]
  where
    flag = if secure then "; Secure" else B.empty
    line :: ByteString -> ByteString -> ByteString -> Int -> ByteString
    line name value path age = B.concat
      [name, "=", value, "; Path=", path, "; Max-Age=", decimal age,
       "; HttpOnly", flag, "; SameSite=Lax"]
    decimal = B.pack . map (fromIntegral . fromEnum) . show
