-- | The functions which the engine calls through custom callables and which have
-- not been released: those connected to signals and those of "Godot.Callable".
-- It is hidden from the users of the library.
module Godot.Connections
  ( Connections,
    Entry (..),
    newConnections,
    reserveKey,
    insertEntry,
    lookupEntry,
    removeEntry,
    takeEntry,
    takeEntries,
    disconnections,
    isClosing,
    callbacks,
    Callbacks (..),
    ArgumentCountCallback,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Word (Word8)
import Foreign.Ptr (FunPtr, Ptr)

data Entry = Entry
  { -- | What the entry is for, to report its failures
    entryLabel :: String,
    -- | Runs the function, given the pointers to the arguments, their number,
    -- the pointer to the result and the one to the @GDExtensionCallError@
    entryInvoke :: Ptr (Ptr ()) -> Int -> Ptr () -> Ptr () -> IO (),
    -- | Takes the connection down
    entryDisconnect :: IO (),
    -- | Runs once the engine has given up the callable
    entryReleased :: IO (),
    -- | Whether the callable can still be called
    entryValid :: IO Bool,
    -- | The number of arguments which the callable takes
    entryArguments :: Int
  }

type CallCallback = Ptr () -> Ptr (Ptr ()) -> Word -> Ptr () -> Ptr () -> IO ()

type FreeCallback = Ptr () -> IO ()

type ValidCallback = Ptr () -> IO Word8

-- | Takes the data of the callable and the place to say whether the count is
-- known, and gives the count.
type ArgumentCountCallback = Ptr () -> Ptr Word8 -> IO Int

-- | The functions which the engine calls for a custom callable
data Callbacks = Callbacks
  { onCall :: FunPtr CallCallback,
    onFree :: FunPtr FreeCallback,
    onValid :: FunPtr ValidCallback,
    onArgumentCount :: FunPtr ArgumentCountCallback
  }

data Connections = Connections
  { entries :: IORef (Int, IntMap.IntMap Entry),
    madeCallbacks :: IORef (Maybe Callbacks),
    -- | Whether the extension is being unloaded
    closing :: IORef Bool
  }

newConnections :: IO Connections
newConnections = Connections <$> newIORef (1, IntMap.empty) <*> newIORef Nothing <*> newIORef False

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

-- | Removes the entry and yields it, so that only one caller gets it.
takeEntry :: Connections -> Int -> IO (Maybe Entry)
takeEntry connections key =
  atomicModifyIORef' (entries connections) $ \(next, live) ->
    let remaining = IntMap.delete key live
     in remaining `seq` ((next, remaining), IntMap.lookup key live)

-- | Removes every entry and yields them.
takeEntries :: Connections -> IO [Entry]
takeEntries connections =
  atomicModifyIORef' (entries connections) $ \(next, live) -> ((next, IntMap.empty), IntMap.elems live)

-- | Marks the extension as being unloaded, and yields the actions which take
-- down the connections which are left.
disconnections :: Connections -> IO [IO ()]
disconnections connections = do
  writeIORef (closing connections) True
  map entryDisconnect . IntMap.elems . snd <$> readIORef (entries connections)

isClosing :: Connections -> IO Bool
isClosing = readIORef . closing

-- | The callbacks of the engine, which the action makes the first time. They are
-- never freed, as the engine may still hold calls which it has put off.
callbacks :: Connections -> IO Callbacks -> IO Callbacks
callbacks connections make = do
  made <- readIORef (madeCallbacks connections)
  case made of
    Just found -> pure found
    Nothing -> do
      found <- make
      writeIORef (madeCallbacks connections) (Just found)
      pure found
