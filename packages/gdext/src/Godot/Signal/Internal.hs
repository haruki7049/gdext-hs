-- | The representation of signals and connections, for "Godot.Signal" and
-- "Godot.Task".
module Godot.Signal.Internal
  ( ObjectSignal (..),
    Connection (..),
    ConnectOption (..),
    SignalFailure (..),
    failure,
    connectFunction,
    disconnect,
    isConnected,
  )
where

import Control.Exception (Exception (..), throwIO)
import Control.Monad (zipWithM)
import Data.Bits ((.|.))
import Data.Int (Int64)
import Data.Word (Word64)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullFunPtr)
import Godot.Call (converted)
import Godot.ClassTypes (asObject)
import Godot.Classes.O (objectConnect, objectDisconnect, objectIsConnected)
import Godot.Connections
import Godot.Core
import Godot.Custom
import qualified Godot.Enumeration as E
import Godot.Enums.E (Error (ErrorOk))
import Godot.Enums.O (ObjectConnectFlags (..))
import Godot.Interface
import Godot.ValueType.Internal (Info (..))
import Godot.Variant (Variant, peekVariant)

-- | A signal of the class @p@ and of those derived from it. @f@ is the type of
-- the functions which can be connected to it, such as @Double -> GodotM ()@.
data ObjectSignal p f
  = ObjectSignal
      String
      -- | The names and the types of the arguments, for a signal which a class
      -- of an extension declares
      [(String, Info)]
      -- | Calls a function with the arguments
      (f -> [Variant] -> GodotM ())
      -- | The function which passes its arguments on, for emitting
      (([Variant] -> GodotM ()) -> f)

-- | A connection which could not be made, or arguments of a signal which are not
-- the ones its description says.
newtype SignalFailure = SignalFailure String
  deriving (Show)

instance Exception SignalFailure where
  displayException (SignalFailure what) = what

failure :: String -> GodotM a
failure = liftIO . throwIO . SignalFailure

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

-- | Connects a function which gets the arguments of the signal, for the owner
-- with the instance id. The last action runs once the engine has given up the
-- connection, which it also does after a failure to connect.
--
-- The arguments are converted to the types of the description of the signal,
-- if it has one with as many arguments, as the engine converts the arguments of
-- methods: for example, an @int@ for a @float@ argument. The ones which cannot
-- be converted are passed on as they are, for the function to refuse them.
connectFunction ::
  [ConnectOption] ->
  Word64 ->
  String ->
  [(String, Info)] ->
  Obj p ->
  ([Variant] -> GodotM ()) ->
  IO () ->
  GodotM Connection
connectFunction options ownerId name wanted emitter function released = withContext $ \ctx -> do
  let live = connections ctx
  emitterId <- instanceId ctx emitter
  key <- reserveKey live
  let connection = Connection key name emitterId ownerId
      invoke arguments count _result _callError = do
        pointers <- peekArray count arguments
        given <-
          if length wanted == count
            then zipWithM (convertedOrAsIs ctx) (map (infoType . snd) wanted) pointers
            else mapM (peekVariant ctx) pointers
        runGodot ctx (function given)
  made <- makeCallbacks ctx
  insertEntry live key (Entry ("signal " ++ name) invoke (runGodot ctx (disconnect connection)) released (pure True) (length wanted))
  result <- withCallable ctx made key ownerId $ \callable ->
    runGodot ctx (objectConnect (asObject emitter) name callable (foldl (\flags option -> flags .|. flag option) 0 options))
  case result of
    ErrorOk -> pure connection
    other -> do
      removeEntry live key
      runGodot ctx (failure ("Could not connect to " ++ name ++ ": " ++ show (E.toRaw other)))
  where
    convertedOrAsIs :: Context -> CInt -> Ptr () -> IO Variant
    convertedOrAsIs ctx wantedType pointer =
      converted ctx wantedType pointer >>= maybe (peekVariant ctx pointer) pure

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
      made <- makeCallbacks ctx
      -- Without a function which releases the entry, as this value is only for
      -- comparing: equal callables have the same call function and key. It has
      -- to name the owner too, whose list of connections the engine clears by
      -- the object of the callable it is given to disconnect.
      withCallable ctx made {onFree = nullFunPtr} key ownerId $ \callable -> runGodot ctx $ do
        connected <- objectIsConnected emitter name callable
        if connected then action emitter callable else pure down
    _ -> pure down
