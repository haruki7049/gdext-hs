-- | The functions which are connected to signals and have not been released. It
-- is hidden from the users of the library (see "Godot.Signal").
module Godot.Connections
  ( Connections,
    Entry (..),
    newConnections,
    reserveKey,
    insertEntry,
    lookupEntry,
    removeEntry,
    disconnections,
    callbacks,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Foreign.Ptr (FunPtr, Ptr)

data Entry = Entry
  { -- | What the entry is for, to report its failures
    entryLabel :: String,
    -- | Runs the function, given the pointers to the arguments and their number
    entryInvoke :: Ptr (Ptr ()) -> Int -> IO (),
    -- | Takes the connection down
    entryDisconnect :: IO ()
  }

type CallCallback = Ptr () -> Ptr (Ptr ()) -> Word -> Ptr () -> Ptr () -> IO ()

type FreeCallback = Ptr () -> IO ()

data Connections = Connections
  { entries :: IORef (Int, IntMap.IntMap Entry),
    madeCallbacks :: IORef (Maybe (FunPtr CallCallback, FunPtr FreeCallback))
  }

newConnections :: IO Connections
newConnections = Connections <$> newIORef (1, IntMap.empty) <*> newIORef Nothing

-- | A key which no other entry has had. It is never zero.
reserveKey :: Connections -> IO Int
reserveKey connections = atomicModifyIORef' (entries connections) $ \(next, live) -> ((next + 1, live), next)

insertEntry :: Connections -> Int -> Entry -> IO ()
insertEntry connections key = change connections . IntMap.insert key

lookupEntry :: Connections -> Int -> IO (Maybe Entry)
lookupEntry connections key = IntMap.lookup key . snd <$> readIORef (entries connections)

removeEntry :: Connections -> Int -> IO ()
removeEntry connections key = change connections (IntMap.delete key)

change :: Connections -> (IntMap.IntMap Entry -> IntMap.IntMap Entry) -> IO ()
change connections f =
  atomicModifyIORef' (entries connections) $ \(next, live) ->
    let changed = f live
     in -- At once, as a change which is put off keeps the entry which it removes,
        -- and with it the function.
        changed `seq` ((next, changed), ())

-- | The actions which take down the connections which are left.
disconnections :: Connections -> IO [IO ()]
disconnections connections = map entryDisconnect . IntMap.elems . snd <$> readIORef (entries connections)

-- | The callbacks of the engine, which the action makes the first time. They are
-- never freed, as the engine may still hold calls which it has put off.
callbacks :: Connections -> IO (FunPtr CallCallback, FunPtr FreeCallback) -> IO (FunPtr CallCallback, FunPtr FreeCallback)
callbacks connections make = do
  made <- readIORef (madeCallbacks connections)
  case made of
    Just found -> pure found
    Nothing -> do
      found <- make
      writeIORef (madeCallbacks connections) (Just found)
      pure found
