-- | Parses page settings with strict field types and bounded integers.
module Reversi.Adapter.SettingParser (parseSetting) where

import Data.Aeson (Object, Value(..), eitherDecodeStrict', withObject)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither, parseJSON)
import Data.Int (Int32, Int64)
import Data.Scientific (Scientific, toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Reversi.Domain.Color (Color(..), colorNumber)
import Reversi.Domain.Setting (Level(..), Mode(..), Setting(..), Speed(..), defaultSetting, modeNumber, levelNumber, speedNumber)

-- | Parses a JSON setting object, using defaults for absent fields.
parseSetting :: Text -> Either Text Setting
parseSetting source
  | source == "null" = Right defaultSetting
  | otherwise = case eitherDecodeStrict' (TE.encodeUtf8 source) of
      Left problem -> Left (Text.pack problem)
      Right value -> case parseEither settingValue value of
        Left problem -> Left (Text.pack problem)
        Right result -> Right result
  where

settingValue :: Value -> Parser Setting
settingValue = withObject "Setting" $ \object -> do
  modeValue <- enumField "Mode" modeNumberField (modeNumber (mode defaultSetting)) object
  levelValue <- enumField "Type" levelNumberField (levelNumber (level defaultSetting)) object
  playerValue <- enumField "Player" colorNumberField (colorNumber (player defaultSetting)) object
  assistValue <- enumField "Assist" boolNumberField (if assist defaultSetting then 1 else 0) object
  speedValue <- enumField "GameSpd" speedNumberField (speedNumber (speed defaultSetting)) object
  endValue <- enumField "EndAnim" boolNumberField (if endAnim defaultSetting then 1 else 0) object
  menuValue <- integerField "MasuCntMenu" (masuCntMenu defaultSetting) object
  sizeValue <- integerField "MasuCnt" (size defaultSetting) object
  intervalValue <- fromIntegral <$> int64Field "EndInterVal" (fromIntegral (endInterval defaultSetting)) object
  blackValue <- textField "PlayerColor1" (playerColor1 defaultSetting) object
  whiteValue <- textField "PlayerColor2" (playerColor2 defaultSetting) object
  backgroundValue <- textField "BackGroundColor" (backgroundColor defaultSetting) object
  borderValue <- textField "BorderColor" (borderColor defaultSetting) object
  pure (Setting modeValue levelValue playerValue (boolValue assistValue) speedValue
    (boolValue endValue) menuValue sizeValue intervalValue blackValue whiteValue
    backgroundValue borderValue)

enumField :: String -> (Int -> Maybe a) -> Int -> Object -> Parser a
enumField name decode fallback object = do
  number <- maybe (pure fallback) (\value -> parseJSON value >>= bounded name)
    (KeyMap.lookup (Key.fromString name) object)
  maybe (fail (name ++ " has an unsupported value")) pure (decode number)

integerField :: String -> Int -> Object -> Parser Int
integerField name fallback object = do
  -- Aeson normalizes numeric spelling, so 1.0 is an integral Scientific value here.
  maybe (pure fallback) (\value -> parseJSON value >>= bounded name)
    (KeyMap.lookup (Key.fromString name) object)

int64Field :: String -> Int64 -> Object -> Parser Int64
int64Field name fallback object = maybe (pure fallback) (\value -> do
  scientific <- parseJSON value
  case toBoundedInteger scientific of
    Just number -> pure number
    Nothing -> fail (name ++ " must be a bounded whole number"))
  (KeyMap.lookup (Key.fromString name) object)

textField :: String -> Text -> Object -> Parser Text
textField name fallback object = do
  maybe (pure fallback) parseJSON (KeyMap.lookup (Key.fromString name) object)

bounded :: String -> Scientific -> Parser Int
bounded name value = case toBoundedInteger value :: Maybe Int32 of
  Just number -> pure (fromIntegral number)
  Nothing -> fail (name ++ " must be a bounded whole number")

modeNumberField :: Int -> Maybe Mode
modeNumberField 0 = Just Cpu
modeNumberField 1 = Just TwoPlayers
modeNumberField _ = Nothing

levelNumberField :: Int -> Maybe Level
levelNumberField 0 = Just Weak
levelNumberField 1 = Just Normal
levelNumberField 2 = Just Strong
levelNumberField 3 = Just FairlyStrong
levelNumberField _ = Nothing

speedNumberField :: Int -> Maybe Speed
speedNumberField 0 = Just Fast
speedNumberField 1 = Just SpeedNormal
speedNumberField 2 = Just Slow
speedNumberField _ = Nothing

colorNumberField :: Int -> Maybe Color
colorNumberField 1 = Just Black
colorNumberField 2 = Just White
colorNumberField _ = Nothing

boolNumberField :: Int -> Maybe Int
boolNumberField 0 = Just 0
boolNumberField 1 = Just 1
boolNumberField _ = Nothing

boolValue :: Int -> Bool
boolValue = (== 1)
