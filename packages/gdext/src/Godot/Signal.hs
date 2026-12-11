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
--
-- A class of an extension declares signals of its own with 'signal', names them
-- in its 'Godot.Class.ClassSpec' with 'declare', and emits them with 'emit':
--
-- > died :: ObjectSignal PlayerClasses (Int64 -> GodotM ())
-- > died = signal "died" (arg "score" int noMore)
-- >
-- > emit self died 7
--
-- "Godot.Task" waits for signals in code which goes on afterwards, and
-- "Godot.Callable" makes callables from functions which return values.
module Godot.Signal
  ( -- * Signals
    ObjectSignal,
    signalName,
    unsafeSignal,

    -- * Signals of extension classes
    signal,
    declare,
    emit,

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

import Control.Monad (void)
import Godot.Builtin.S (signalEmit, signalNewObjectStringName)
import Godot.Cast (castTo)
import Godot.ClassTypes (asObject)
import Godot.Core
import Godot.Custom (instanceId)
import Godot.Member.Internal (SignalDeclaration (..), Signature (..))
import Godot.Signal.Internal
import Godot.Variant (Variant (..))
import Godot.VirtualMethod (EngineClass)

-- | The name in the engine, such as @timeout@
signalName :: ObjectSignal p f -> String
signalName (ObjectSignal name _ _ _) = name

-- | A signal by its name, for one which has no description, such as one of a
-- script or of another extension. The function gets the arguments as they are.
-- Nothing checks that there is such a signal.
unsafeSignal :: String -> ObjectSignal p ([Variant] -> GodotM ())
unsafeSignal name = ObjectSignal name [] id id

-- | A signal with the way to call a function with its arguments, and the
-- function which passes its arguments on. Nothing checks it against the engine.
unsafeTypedSignal :: String -> (f -> [Variant] -> GodotM ()) -> (([Variant] -> GodotM ()) -> f) -> ObjectSignal p f
unsafeTypedSignal name = ObjectSignal name []

-- | A signal of a class of an extension, with the names and the types of its
-- arguments. The annotation of the type fixes the class it belongs to.
signal :: String -> Signature () f -> ObjectSignal p f
signal name signature = ObjectSignal name (signatureArguments signature) call (signatureCollect signature ())
  where
    count = length (signatureArguments signature)
    call function given
      | length given /= count = wrongArguments name given
      | otherwise = do
          decoded <- signatureDecode signature function 0 given
          case decoded of
            Left index -> failure ("Unexpected type of argument " ++ show index ++ " of " ++ name)
            Right run -> void run

-- | The signal as one which a class registers.
declare :: ObjectSignal p f -> SignalDeclaration p
declare (ObjectSignal name arguments _ _) = SignalDeclaration name arguments

-- | Emits the signal on the object, with the arguments which follow:
--
-- > emit self died 7
emit :: Obj p -> ObjectSignal p f -> f
emit object (ObjectSignal name _ _ collect) = collect $ \given -> do
  -- Methods with any number of arguments are only generated for the built-in
  -- types, such as @Signal@.
  emitted <- signalNewObjectStringName (Just (asObject object)) name
  signalEmit emitted given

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

-- | Connects the function to the signal of the emitter, for the owner, whose end
-- takes the connection down.
connect :: Obj o -> ObjectSignal p f -> Obj p -> f -> GodotM Connection
connect = connectWith []

-- | Like 'connect', with options.
connectWith :: [ConnectOption] -> Obj o -> ObjectSignal p f -> Obj p -> f -> GodotM Connection
connectWith options owner (ObjectSignal name arguments call _) emitter function = do
  ownerId <- withContext $ \ctx -> instanceId ctx owner
  connectFunction options ownerId name arguments emitter (call function) (pure ())
