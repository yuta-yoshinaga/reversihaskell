-- | Serves the build revision as plain text.
module Reversi.Web.Version (serveVersion) where

import qualified Data.ByteString.Lazy as L
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Network.HTTP.Types (status200)
import Network.Wai (Request, Response, responseLBS)

-- | Builds a no-store revision response, using "unknown" when unset.
serveVersion :: Maybe ByteString -> Request -> Response
serveVersion revision _ = responseLBS status200
  [("Content-Type", "text/plain; charset=utf-8"), ("Cache-Control", "no-store")]
  (L.fromStrict (maybe "unknown" id revision <> B.singleton 10))
