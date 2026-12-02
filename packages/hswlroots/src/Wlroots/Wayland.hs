{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TupleSections #-}

-- | The parts of libwayland-server which a compositor is built on: the display,
-- its event loop, and the listeners on the signals of wlroots.
--
-- wlroots is not thread safe. Call everything from the one thread which owns the
-- display, and run 'eventLoopDispatch' on it as well, since the listeners run
-- inside of it.
module Wlroots.Wayland
  ( -- * Display
    Display,
    displayCreate,
    displayDestroy,
    displayDestroyClients,
    displayAddSocketAuto,
    displayGetEventLoop,
    displayFlushClients,

    -- * Event loop
    EventLoop,
    eventLoopDispatch,

    -- * Signals
    Signal,
    Listener,
    listen,
    unlisten,
    newSignal,
    emitSignal,
    freeSignal,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullPtr)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | @struct wl_display@
data Display

-- | @struct wl_event_loop@
data EventLoop

-- | @struct wl_signal@
data Signal

foreign import ccall unsafe "wl_display_create"
  displayCreate :: IO (Ptr Display)

-- | Destroys the display, which emits the destroy signals of everything on it.
foreign import ccall safe "wl_display_destroy"
  c_displayDestroy :: Ptr Display -> IO ()

foreign import ccall safe "wl_display_destroy_clients"
  c_displayDestroyClients :: Ptr Display -> IO ()

foreign import ccall unsafe "wl_display_add_socket_auto"
  c_displayAddSocketAuto :: Ptr Display -> IO CString

foreign import ccall unsafe "wl_display_get_event_loop"
  displayGetEventLoop :: Ptr Display -> IO (Ptr EventLoop)

foreign import ccall safe "wl_display_flush_clients"
  c_displayFlushClients :: Ptr Display -> IO ()

foreign import ccall safe "wl_event_loop_dispatch"
  c_eventLoopDispatch :: Ptr EventLoop -> CInt -> IO CInt

displayDestroy :: Ptr Display -> IO ()
displayDestroy display = c_displayDestroy display >> releaseCallbacks

displayDestroyClients :: Ptr Display -> IO ()
displayDestroyClients display = c_displayDestroyClients display >> releaseCallbacks

-- | Adds a socket with the first free name of @wayland-0@, @wayland-1@ and so on,
-- in @XDG_RUNTIME_DIR@. Returns its name.
displayAddSocketAuto :: Ptr Display -> IO (Maybe String)
displayAddSocketAuto display = do
  name <- c_displayAddSocketAuto display
  if name == nullPtr then pure Nothing else Just <$> peekCString name

-- | Sends the buffered events to the clients.
displayFlushClients :: Ptr Display -> IO ()
displayFlushClients display = c_displayFlushClients display >> releaseCallbacks

-- | Handles the events which are ready, waiting for at most the given number of
-- milliseconds (0: not at all, -1: until there is one). The listeners run in
-- here. Returns 0 on success.
eventLoopDispatch :: Ptr EventLoop -> Int -> IO Int
eventLoopDispatch loop timeout = do
  result <- c_eventLoopDispatch loop (fromIntegral timeout)
  releaseCallbacks
  pure (fromIntegral result)

-- Listeners -------------------------------------------------------------------

type Callback = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapCallback :: Callback -> IO (FunPtr Callback)

foreign import ccall unsafe "hswlr_listen"
  c_listen :: Ptr Signal -> FunPtr Callback -> Ptr () -> IO (Ptr ())

foreign import ccall unsafe "hswlr_unlisten"
  c_unlisten :: Ptr () -> IO ()

-- | A function which hears a signal, until it is removed with 'unlisten'.
data Listener = Listener (Ptr ()) (FunPtr Callback)

-- | The callbacks which are no longer needed. They are freed after the dispatch
-- which ran them, not while they run.
{-# NOINLINE unusedCallbacks #-}
unusedCallbacks :: IORef [FunPtr Callback]
unusedCallbacks = unsafePerformIO (newIORef [])

releaseCallbacks :: IO ()
releaseCallbacks = do
  callbacks <- atomicModifyIORef' unusedCallbacks ([],)
  mapM_ freeHaskellFunPtr callbacks

-- | Runs the action with the data of the signal every time the signal is
-- emitted. A Haskell exception in the action is reported and dropped, since it
-- could not cross into C.
listen :: Ptr Signal -> (Ptr a -> IO ()) -> IO Listener
listen signal action = do
  callback <- wrapCallback $ \_ payload -> do
    result <- try (action (castPtr payload))
    case result of
      Left exception -> hPutStrLn stderr ("[hswlroots] listener failed: " ++ show (exception :: SomeException))
      Right () -> pure ()
  raw <- c_listen signal callback nullPtr
  unless (raw /= nullPtr) $ ioError (userError "hswlroots: out of memory")
  pure (Listener raw callback)

-- | Stops listening. Allowed inside of the action of the listener itself.
unlisten :: Listener -> IO ()
unlisten (Listener raw callback) = do
  c_unlisten raw
  atomicModifyIORef' unusedCallbacks (\old -> (callback : old, ()))

-- Signals of our own, which have no owner in wlroots ----------------------------

foreign import ccall unsafe "hswlr_signal_new"
  newSignal :: IO (Ptr Signal)

foreign import ccall safe "hswlr_signal_emit"
  c_emitSignal :: Ptr Signal -> Ptr () -> IO ()

foreign import ccall unsafe "hswlr_signal_free"
  freeSignal :: Ptr Signal -> IO ()

-- | Emits the signal, with the pointer as its data.
emitSignal :: Ptr Signal -> Ptr a -> IO ()
emitSignal signal payload = c_emitSignal signal (castPtr payload) >> releaseCallbacks
