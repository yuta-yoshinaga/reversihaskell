-- | Encodes game events as compact page protocol JSON.
module Reversi.Adapter.Presenter (webPresenter) where

import Data.ByteString.Builder (Builder, char7, string8, toLazyByteString, byteString)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Char (ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Reversi.Domain.Board (Mark(..), Point(..))
import Reversi.Domain.Color (colorNumber)
import Reversi.Domain.Event (Event(..))
import Reversi.UseCase (Presenter(..))

-- | Presents game events using the page's fixed JSON field order.
webPresenter :: Presenter LBS.ByteString
webPresenter = Presenter (encodeEvents "[SUCCESS]") (encodeEvents "" [])

-- | Provides the encodeEvents operation.
encodeEvents :: Text -> [Event] -> LBS.ByteString
encodeEvents auth events = toLazyByteString $
  string8 "{\"Auth\":" <> jsonText auth <> string8 ",\"Callbacks\":{\"Funcs\":["
    <> separated (map eventBuilder events) <> string8 "]}}"

-- | Provides the separated operation.
separated :: [Builder] -> Builder
separated [] = mempty
separated (first : rest) = first <> foldMap (string8 "," <>) rest

-- | Provides the eventBuilder operation.
eventBuilder :: Event -> Builder
eventBuilder event = functionBuilder function params
  where
    (function, params) = case event of
      DrawSingle (Point row column) stone mark count ->
        ("DrawSingle", [num row, num column, num (maybe 0 colorNumber stone),
          num (case mark of NoMark -> 0; Legal -> 1; Best -> 2), num (if mark == NoMark then 0 else count)])
      CurColMsg value -> ("CurColMsg", [value])
      CurStsMsg value -> ("CurStsMsg", [value])
      ViewMsgDlg title body -> ("ViewMsgDlg", [title, body])
      Wait millis -> ("Wait", [num millis])
      LastMove point -> ("LastMove", maybe ["-1", "-1"] (\(Point row column) -> [num row, num column]) point)
      GameResult winner who levelValue -> ("GameResult", [num (maybe 0 colorNumber winner),
        num (maybe 0 colorNumber who), num (maybe 0 fromEnum levelValue)])
      Moves text canUndo -> ("Moves", [text, if canUndo then "1" else ""])
    num = T.pack . show

-- | Provides the functionBuilder operation.
functionBuilder :: Text -> [Text] -> Builder
functionBuilder name values = string8 "{\"Function\":" <> jsonText name
  <> foldMap field (zip [1 :: Int ..] (take 5 (values ++ repeat ""))) <> char7 '}'
  where
    field (index, value) = string8 (",\"Param" <> show index <> "\":") <> jsonText value

-- | Provides the jsonText operation.
jsonText :: Text -> Builder
jsonText value = char7 '"' <> foldMap escaped (T.unpack value) <> char7 '"'

-- | Provides the escaped operation.
escaped :: Char -> Builder
escaped character = case character of
  '"' -> string8 "\\\""
  '\\' -> string8 "\\\\"
  '\n' -> string8 "\\n"
  '\r' -> string8 "\\r"
  '\t' -> string8 "\\t"
  '\b' -> string8 "\\b"
  '\f' -> string8 "\\f"
  '<' -> string8 "\\u003c"
  '>' -> string8 "\\u003e"
  '&' -> string8 "\\u0026"
  '\x2028' -> string8 "\\u2028"
  '\x2029' -> string8 "\\u2029"
  _ | ord character < 0x20 -> string8 "\\u00" <> hexByte (ord character)
    | otherwise -> utf8Bytes (TE.encodeUtf8 (T.singleton character))

-- | Provides the hexByte operation.
hexByte :: Int -> Builder
hexByte value = char7 (digit (value `div` 16)) <> char7 (digit (value `mod` 16))
  where
    digit n = case n of
      0 -> '0'; 1 -> '1'; 2 -> '2'; 3 -> '3'; 4 -> '4'
      5 -> '5'; 6 -> '6'; 7 -> '7'; 8 -> '8'; 9 -> '9'
      10 -> 'a'; 11 -> 'b'; 12 -> 'c'; 13 -> 'd'; 14 -> 'e'; _ -> 'f'

-- | Provides the utf8Bytes operation.
utf8Bytes :: ByteString -> Builder
utf8Bytes = byteString
