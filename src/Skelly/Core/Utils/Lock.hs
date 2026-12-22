module Skelly.Core.Utils.Lock (
  Lock,
  new,
  with,
) where

import UnliftIO.MVar (MVar, newMVar, withMVar)

newtype Lock = Lock (MVar ())

new :: IO Lock
new = Lock <$> newMVar ()

with :: Lock -> IO a -> IO a
with (Lock lock) m = withMVar lock (\_ -> m)
