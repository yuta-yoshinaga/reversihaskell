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
import Reversi.Domain.Color (Color(..), colorFromNumber, colorNumber)
import Reversi.Domain.Setting (Level(..), Mode(..), Setting(..), Speed(..), defaultSetting,
  modeFromNumber, modeNumber, levelFromNumber, levelNumber, speedFromNumber, speedNumber)

-- | Parses a JSON setting object, using defaults for absent fields.
parseSetting :: Text -> Either Text Setting
parseSetting source
  | source == "null" = Right defaultSetting
  | Text.compareLength source 4096 == GT = Left "setting exceeds 4096 characters"
  | otherwise = case eitherDecodeStrict' (TE.encodeUtf8 source) of
      Left problem -> Left (Text.pack problem)
      Right value -> case parseEither settingValue value of
        Left problem -> Left (Text.pack problem)
        Right result -> Right result

-- | Provides the settingValue operation.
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

-- | Provides the enumField operation.
enumField :: String -> (Int -> Maybe a) -> Int -> Object -> Parser a
enumField name decode fallback object = do
  number <- maybe (pure fallback) (\value -> parseJSON value >>= bounded name)
    (KeyMap.lookup (Key.fromString name) object)
  maybe (fail (name ++ " has an unsupported value")) pure (decode number)

-- | Provides the integerField operation.
integerField :: String -> Int -> Object -> Parser Int
integerField name fallback object = do
  -- Whole numbers may use decimal or exponent notation, unlike in Go.
  maybe (pure fallback) (\value -> parseJSON value >>= bounded name)
    (KeyMap.lookup (Key.fromString name) object)

-- | Provides the int64Field operation.
int64Field :: String -> Int64 -> Object -> Parser Int64
int64Field name fallback object = maybe (pure fallback) (\value -> do
  scientific <- parseJSON value
  case toBoundedInteger scientific of
    Just number -> pure number
    Nothing -> fail (name ++ " must be a bounded whole number"))
  (KeyMap.lookup (Key.fromString name) object)

-- | Provides the textField operation.
textField :: String -> Text -> Object -> Parser Text
textField name fallback object = do
  maybe (pure fallback) parseJSON (KeyMap.lookup (Key.fromString name) object)

-- | Provides the bounded operation.
bounded :: String -> Scientific -> Parser Int
bounded name value = case toBoundedInteger value :: Maybe Int32 of
  Just number -> pure (fromIntegral number)
  Nothing -> fail (name ++ " must be a bounded whole number")

-- | Provides the modeNumberField operation.
modeNumberField :: Int -> Maybe Mode
modeNumberField = modeFromNumber

-- | Provides the levelNumberField operation.
levelNumberField :: Int -> Maybe Level
levelNumberField = levelFromNumber

-- | Provides the speedNumberField operation.
speedNumberField :: Int -> Maybe Speed
speedNumberField = speedFromNumber

-- | Provides the colorNumberField operation.
colorNumberField :: Int -> Maybe Color
colorNumberField = colorFromNumber

-- | Provides the boolNumberField operation.
boolNumberField :: Int -> Maybe Int
boolNumberField 0 = Just 0
boolNumberField 1 = Just 1
boolNumberField _ = Nothing

-- | Provides the boolValue operation.
boolValue :: Int -> Bool
boolValue = (== 1)
