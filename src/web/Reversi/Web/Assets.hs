-- | Loads immutable files and serves them with validators.
module Reversi.Web.Assets (Assets, loadAssets, serveAsset) where

import qualified Crypto.Hash.SHA256 as SHA
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Base16 as Hex
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import System.Directory (doesFileExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>), makeRelative, takeExtension, splitDirectories)
import Network.HTTP.Types
  (status200, status304, status404, methodGet, methodHead, hCacheControl, hETag,
   hContentType, hContentLength, hIfNoneMatch)
import Network.HTTP.Types.URI (urlDecode)
import Network.HTTP.Types.Header (HeaderName)
import Network.Wai (Request, Response, requestMethod, rawPathInfo, requestHeaders, responseLBS)

-- | Strict in-memory asset collection.
newtype Assets = Assets (Map ByteString (ByteString, ByteString, ByteString))

-- | Loads every regular file below a directory, requiring index.html.
loadAssets :: FilePath -> IO Assets
loadAssets root = do
  exists <- doesFileExist (root </> "index.html")
  if not exists then ioError (userError ("missing index.html in " ++ root)) else do
    files <- walk root root
    entries <- mapM load files
    pure (Assets (M.fromList entries))
  where
    walk base dir = do
      names <- listDirectory dir
      fmap concat $ mapM (\name -> do
        let path = dir </> name
        isLink <- pathIsSymbolicLink path
        if isLink then pure [] else do
          isFile <- doesFileExist path
          if isFile then pure [path] else walk base path) names
    load path = do
      body <- B.readFile path
      let relative = intercalateSlash (splitDirectories (makeRelative root path))
          key = B.pack (map (fromIntegral . fromEnum) ('/' : relative))
          digest = B.concat ["\"", Hex.encode (SHA.hash body), "\""]
      pure (key, (body, digest, contentType (takeExtension path)))
    intercalateSlash [] = []
    intercalateSlash [part] = part
    intercalateSlash (part:parts) = part ++ "/" ++ intercalateSlash parts

-- | Serves GET and HEAD requests, including conditional requests.
serveAsset :: Assets -> Request -> Response
serveAsset (Assets assets) request
  | requestMethod request /= methodGet && requestMethod request /= methodHead = missing
  | otherwise = case M.lookup key assets of
      Nothing -> missing
      Just (body, tag, mime)
        | matches tag (concatMap (B.split 44 . snd) validators) ->
            responseLBS status304
              [(hCacheControl, "no-cache"), (hETag, tag), (hContentType, mime)] L.empty
        | requestMethod request == methodHead -> responseLBS status200
            (assetHeaders tag mime body) L.empty
        | otherwise -> responseLBS status200
            (assetHeaders tag mime body)
            (L.fromStrict body)
  where
    validators = filter ((== hIfNoneMatch) . fst) (requestHeaders request)
    decoded = urlDecode False (rawPathInfo request)
    key = if decoded == "/" then "/index.html" else decoded
    missing = responseLBS status404 [(hCacheControl, "no-cache")] L.empty

-- | Provides the assetHeaders operation.
assetHeaders :: ByteString -> ByteString -> ByteString -> [(HeaderName, ByteString)]
assetHeaders tag mime body =
  [(hCacheControl, "no-cache"), (hETag, tag), (hContentType, mime),
   (hContentLength, decimal (B.length body))]

-- | Provides the matches operation.
matches :: ByteString -> [ByteString] -> Bool
matches tag = any (\candidate -> let item = trim candidate
  in item == "*" || stripWeak item == tag)
  where
    stripWeak value = if "W/" `B.isPrefixOf` value then B.drop 2 value else value
    trim = B.dropWhile (== 32) . B.dropWhileEnd (== 32)

-- | Provides the contentType operation.
contentType :: String -> ByteString
contentType ext = case ext of
  ".html" -> "text/html; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".json" -> "application/json; charset=utf-8"
  ".svg" -> "image/svg+xml; charset=utf-8"
  ".txt" -> "text/plain; charset=utf-8"
  ".map" -> "application/json; charset=utf-8"
  ".png" -> "image/png"
  ".ico" -> "image/x-icon"
  ".woff" -> "font/woff"
  ".woff2" -> "font/woff2"
  ".ttf" -> "font/ttf"
  ".eot" -> "application/vnd.ms-fontobject"
  _ -> "application/octet-stream"

-- | Provides the decimal operation.
decimal :: Int -> ByteString
decimal = B.pack . map (fromIntegral . fromEnum) . show
