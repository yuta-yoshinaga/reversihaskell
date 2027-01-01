-- | Bounded in-memory sessions with sliding expiration.
module Reversi.Web.Sessions
  (Sessions, Time, newSessions, find, insert, store, now, secondsAfter) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Entropy (getEntropy)
import Data.ByteString.Base16 (encode)

-- | Monotonic time in nanoseconds.
newtype Time = Time Word64 deriving (Eq, Ord, Show)

-- | Opaque, bounded session storage.
newtype Sessions a = Sessions (IORef (Map ByteString (a, Time)))

-- | Creates an empty store.
newSessions :: IO (Sessions a)
newSessions = Sessions <$> newIORef M.empty

-- | Reads a live session and refreshes its last-use time.
find :: Sessions a -> ByteString -> Time -> IO (Maybe a)
find (Sessions ref) key time = atomicModifyIORef' ref $ \entries ->
  let ownedKey = B.copy key
      live = M.filter (not . expired time . snd) entries
  in case M.lookup ownedKey live of
    Just (value, _) -> (M.insert ownedKey (value, time) live, Just value)
    Nothing -> (live, Nothing)

-- | Creates a random 32-byte identifier and stores its value.
insert :: Sessions a -> a -> Time -> IO ByteString
insert sessions value time = do
  key <- encode <$> getEntropy 32
  store sessions key value time
  pure key

-- | Stores a value under an existing identifier.
store :: Sessions a -> ByteString -> a -> Time -> IO ()
store (Sessions ref) key value time = atomicModifyIORef' ref $ \entries ->
  value `seq` (let live = M.filter (not . expired time . snd) entries
                   ownedKey = B.copy key
                   room = if M.size live >= 10000 && M.notMember ownedKey live
                     then removeOldest live else live
               in (M.insert ownedKey (value, time) room, ()))

-- | Reads the current monotonic time.
now :: IO Time
now = Time <$> getMonotonicTimeNSec

-- | Adds whole seconds to a monotonic timestamp.
secondsAfter :: Time -> Word64 -> Time
secondsAfter (Time value) seconds = Time (value + seconds * 1000000000)

-- | Provides the expired operation.
expired :: Time -> Time -> Bool
expired (Time current) (Time used) = current >= used && current - used >= 86400000000000

-- | Provides the removeOldest operation.
removeOldest :: Map ByteString (a, Time) -> Map ByteString (a, Time)
removeOldest entries = case M.foldlWithKey' choose Nothing entries of
  Just (key, _) -> M.delete key entries
  Nothing -> entries
  where
    choose Nothing key (_, stamp) = Just (key, stamp)
    choose old@(Just (_, oldest)) key (_, stamp)
      | stamp < oldest = Just (key, stamp)
      | otherwise = old
