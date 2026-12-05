{-# LANGUAGE ForeignFunctionInterface #-}

-- | Connects Haskell functions to signals of engine objects.
--
-- The signals of the classes are described in @Godot.Signals.A@ to
-- @Godot.Signals.Z@, which fix the types of the arguments of the function:
--
-- > _ <- connect self timerSignalTimeout timer $ modifyState ref countUp
--
-- A connection belongs to an owner, usually the node which sets it up: the
-- engine takes it down when the owner or the object which emits the signal is
-- freed, and the function is released with it. The ones which are left are taken
-- down when the extension is unloaded.
--
-- The function runs on the thread which emits the signal, at once, unless the
-- connection is 'Deferred'. Most signals of the engine are emitted on its main
-- thread. On another one, the rules of Godot for threads apply to what the
-- function does: for example, it must not touch the nodes of the active scene
-- tree.
module Godot.Signal
  ( -- * Signals
    ObjectSignal,
    signalName,
    unsafeSignal,

    -- * Connections
    Connection,
    ConnectOption (..),
    connect,
    connectWith,
    disconnect,
    isConnected,

    -- * Failures
    SignalFailure (..),

    -- * Support for the descriptions of the signals
    unsafeTypedSignal,
    argument,
    objectArgument,
    anyObjectArgument,
    requiredArgument,
    wrongArguments,
  )
where

import Control.Exception (Exception (..), throwIO)
import Data.Bits ((.|.))
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Word (Word64)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (FunPtr, Ptr, castPtr, intPtrToPtr, nullFunPtr, ptrToIntPtr)
import Foreign.Storable (poke)
import Godot.Cast (castTo)
import Godot.Class (guarded)
import Godot.ClassTypes (asObject)
import Godot.Classes.O (objectConnect, objectDisconnect, objectGetInstanceId, objectIsConnected)
import Godot.Connections
import Godot.Core
import qualified Godot.Enumeration as E
import Godot.Enums.E (Error (ErrorOk))
import Godot.Enums.O (ObjectConnectFlags (..))
import Godot.Handle (newHandle)
import Godot.Interface
import Godot.Variant (Variant (..), peekVariant)
import Godot.VirtualMethod (EngineClass)

-- | A signal of the class @p@ and of those derived from it. @f@ is the type of
-- the functions which can be connected to it, such as @Double -> GodotM ()@.
data ObjectSignal p f = ObjectSignal String (f -> [Variant] -> GodotM ())

-- | The name in the engine, such as @timeout@
signalName :: ObjectSignal p f -> String
signalName (ObjectSignal name _) = name

-- | A signal by its name, for one which has no description, such as one of a
-- script or of another extension. The function gets the arguments as they are.
-- Nothing checks that there is such a signal.
unsafeSignal :: String -> ObjectSignal p ([Variant] -> GodotM ())
unsafeSignal name = ObjectSignal name id

-- | A signal with the way to call a function with its arguments. Nothing checks
-- it against the engine.
unsafeTypedSignal :: String -> (f -> [Variant] -> GodotM ()) -> ObjectSignal p f
unsafeTypedSignal = ObjectSignal

-- | A connection which could not be made, or arguments of a signal which are not
-- the ones its description says.
newtype SignalFailure = SignalFailure String
  deriving (Show)

instance Exception SignalFailure where
  displayException (SignalFailure what) = what

failure :: String -> GodotM a
failure = liftIO . throwIO . SignalFailure

-- | The argument as the function reads it, or a failure naming it.
argument :: String -> (Variant -> Maybe a) -> Variant -> GodotM a
argument what reading value = maybe (failure ("Unexpected type of " ++ what)) pure (reading value)

-- | An object of any class, or nothing.
anyObjectArgument :: String -> Variant -> GodotM (Maybe Object)
anyObjectArgument _ VariantNil = pure Nothing
anyObjectArgument _ (VariantObject object) = pure object
anyObjectArgument what _ = failure ("Unexpected type of " ++ what)

-- | An object of the class, or nothing. An object of another class is a failure.
objectArgument :: String -> EngineClass p -> Variant -> GodotM (Maybe (Obj p))
objectArgument what cls value = do
  found <- anyObjectArgument what value
  case found of
    Nothing -> pure Nothing
    Just object -> castTo cls object >>= maybe (failure ("Unexpected class of " ++ what)) (pure . Just)

-- | An argument which the engine says is never nothing.
requiredArgument :: String -> Maybe a -> GodotM a
requiredArgument what = maybe (failure ("Nothing as " ++ what)) pure

wrongArguments :: String -> [Variant] -> GodotM a
wrongArguments what given = failure (what ++ " was emitted with " ++ show (length given) ++ " arguments")

-- | A connection of a function to a signal: its key, the name of the signal and
-- the instance ids of the object which emits it and of the owner. It does not
-- refer to the function, so that a function can hold on to its own connection.
data Connection = Connection Int String Word64 Word64

-- | How a function is connected.
data ConnectOption
  = -- | The connection is taken down after the first call
    OneShot
  | -- | The function is called on the main thread when the engine is idle, not
    -- at once
    Deferred
  deriving (Eq, Show)

-- | Connects the function to the signal of the emitter, for the owner, whose end
-- takes the connection down.
connect :: Obj o -> ObjectSignal p f -> Obj p -> f -> GodotM Connection
connect = connectWith []

-- | Like 'connect', with options.
connectWith :: [ConnectOption] -> Obj o -> ObjectSignal p f -> Obj p -> f -> GodotM Connection
connectWith options owner (ObjectSignal name call) emitter function = withContext $ \ctx -> do
  let live = connections ctx
  ownerId <- instanceId ctx owner
  emitterId <- instanceId ctx emitter
  key <- reserveKey live
  let connection = Connection key name emitterId ownerId
      invoke arguments count = do
        given <- peekArray count arguments >>= mapM (peekVariant ctx)
        runGodot ctx (call function given)
  made <- makeCallbacks ctx
  insertEntry live key (Entry ("signal " ++ name) invoke (runGodot ctx (disconnect connection)))
  result <- withCallable ctx made key ownerId $ \callable ->
    runGodot ctx (objectConnect (asObject emitter) name callable (foldl' (\flags option -> flags .|. flag option) 0 options))
  case result of
    ErrorOk -> pure connection
    other -> do
      removeEntry live key
      runGodot ctx (failure ("Could not connect to " ++ name ++ ": " ++ show (E.toRaw other)))
  where
    flag :: ConnectOption -> Int64
    flag OneShot = E.toRaw ObjectConnectFlagsOneShot
    flag Deferred = E.toRaw ObjectConnectFlagsDeferred

-- | Takes the connection down and releases the function. Nothing happens if it
-- is down already.
disconnect :: Connection -> GodotM ()
disconnect connection@(Connection _ name _ _) = onConnected connection () $ \emitter callable ->
  objectDisconnect emitter name callable

-- | Whether the connection is still up.
isConnected :: Connection -> GodotM Bool
isConnected connection = onConnected connection False (\_ _ -> pure True)

-- | Runs the action with the emitter and a value which the engine takes for the
-- callable of the connection, if that is still up.
onConnected :: Connection -> a -> (Object -> Callable -> GodotM a) -> GodotM a
onConnected (Connection key name emitterId ownerId) down action = withContext $ \ctx -> do
  entry <- lookupEntry (connections ctx) key
  pointer <- objectGetInstanceFromId (interface ctx) emitterId
  case (entry, borrowedObject pointer) of
    (Just _, Just emitter) -> do
      (call, _) <- makeCallbacks ctx
      -- Without a function which releases the entry, as this value is only for
      -- comparing: equal callables have the same call function and key. It has
      -- to name the owner too, whose list of connections the engine clears by
      -- the object of the callable it is given to disconnect.
      withCallable ctx (call, nullFunPtr) key ownerId $ \callable -> runGodot ctx $ do
        connected <- objectIsConnected emitter name callable
        if connected then action emitter callable else pure down
    _ -> pure down

instanceId :: Context -> Obj c -> IO Word64
instanceId ctx object = fromIntegral <$> runGodot ctx (objectGetInstanceId (asObject object))

type CallCallback = Ptr () -> Ptr (Ptr ()) -> Word -> Ptr () -> Ptr () -> IO ()

type FreeCallback = Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapCall :: CallCallback -> IO (FunPtr CallCallback)

foreign import ccall "wrapper"
  wrapFree :: FreeCallback -> IO (FunPtr FreeCallback)

foreign import ccall unsafe "hs_gd_create_callable"
  createCallable ::
    FunPtr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    Word64 ->
    FunPtr CallCallback ->
    FunPtr FreeCallback ->
    IO ()

makeCallbacks :: Context -> IO (FunPtr CallCallback, FunPtr FreeCallback)
makeCallbacks ctx = callbacks (connections ctx) $ do
  call <- wrapCall $ \userdata arguments count _result callError -> do
    -- @GDExtensionCallError@ starts with the code, and zero is success.
    poke (castPtr callError) (0 :: CInt)
    releasePendingValues ctx
    found <- lookupEntry (connections ctx) (keyOf userdata)
    case found of
      Nothing -> pure ()
      Just entry -> guarded (entryLabel entry) () (entryInvoke entry arguments (fromIntegral count))
  release <- wrapFree $ \userdata -> removeEntry (connections ctx) (keyOf userdata)
  pure (call, release)
  where
    keyOf = fromIntegral . ptrToIntPtr

-- | Runs the action with a callable which calls the function of the key, and
-- gives up the value afterwards: the engine keeps one of its own.
withCallable :: Context -> (FunPtr CallCallback, FunPtr FreeCallback) -> Int -> Word64 -> (Callable -> IO a) -> IO a
withCallable ctx (call, release) key owner action = do
  let variantType = opaqueType (Proxy :: Proxy Callable)
  value <- mallocBytes (opaqueSize (Proxy :: Proxy Callable))
  createCallable
    (callableCustomCreate (interface ctx))
    value
    (intPtrToPtr (fromIntegral key))
    (library ctx)
    owner
    call
    release
  callable <- opaqueFromHandle <$> newHandle (handles ctx) value (destroy ctx variantType value >> free value)
  result <- action callable
  releaseOpaque ctx callable
  pure result
