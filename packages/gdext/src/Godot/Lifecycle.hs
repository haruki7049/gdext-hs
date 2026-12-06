-- | When the state of an instance of an extension class is made, and who gets it.
-- The library keeps the state, so that a virtual method which needs it only runs
-- once it exists. "Godot.Class" registers classes which work this way.
module Godot.Lifecycle
  ( -- * The state
    Ref,
    getState,
    putState,
    modifyState,
    updateState,

    -- * Classes
    Lifecycle (..),

    -- * Virtual methods
    Virtual,
    virtual,
    beforeReady,
    unsafeVirtual,
    unsafeBeforeReady,

    -- * Instances
    Instance,
    createInstance,
    instanceState,
    lifecycleProperties,
    methodNames,
    dispatch,
  )
where

import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub)
import Data.Maybe (isNothing)
import Foreign.Ptr (Ptr)
import Godot.Core
import Godot.ValueType.Internal (Property)
import Godot.VirtualMethod

-- | The state of an instance. It can be read and changed at any time. Methods of
-- an instance may run inside of a call into the engine, so a state which was
-- read before such a call may be old after it: change it with 'modifyState' or
-- 'updateState' rather than writing back what was read.
newtype Ref s = Ref (IORef s)

getState :: Ref s -> GodotM s
getState (Ref cell) = liftIO (readIORef cell)

putState :: Ref s -> s -> GodotM ()
putState (Ref cell) state = liftIO (writeIORef cell state)

modifyState :: Ref s -> (s -> s) -> GodotM ()
modifyState ref f = updateState ref (\state -> (f state, ()))

-- | Changes the state and returns what the change yields.
updateState :: Ref s -> (s -> (s, a)) -> GodotM a
updateState (Ref cell) f =
  liftIO $ atomicModifyIORef' cell $ \state -> let (next, result) = f state in next `seq` (next, result)

-- | How the state of a new instance is made, given the engine object, which has
-- the parent class @p@.
data Lifecycle p s
  = -- | When the node is ready, in @_ready@, where its children can be made. For
    -- classes derived from @Node@. The state is made once, even if the node is
    -- ready again.
    AtReady (Obj p -> GodotM s)
  | -- | When the object is created. For classes which are not nodes, which are
    -- never ready.
    AtCreation (Obj p -> GodotM s)
  | -- | Like 'AtCreation', for a class with properties (see "Godot.Member"),
    -- which the engine sets right after it has created an object. A node keeps
    -- what it only finds in @_ready@ in @Maybe@ fields of the state.
    --
    -- The editor shows the properties and saves them without running the class,
    -- except that the engine makes an object to read their default values, so
    -- the function which makes the state runs in the editor too.
    AtCreationWith [Property s] (Obj p -> GodotM s)

-- | An implementation of a virtual method for a class derived from @p@.
data Virtual p s = Virtual
  { virtualName :: String,
    -- | Writes the result of a call which does not reach the implementation
    virtualDefault :: Ptr () -> IO (),
    virtualBody :: Body p s
  }

-- | A call, given the pointers to the arguments and the one for the result
type Call = Ptr (Ptr ()) -> Ptr () -> GodotM ()

data Body p s
  = OnState (Ref s -> Call)
  | OnObject (Obj p -> Call)

-- | Implements the method with a function which gets the state. It does not run
-- before the state has been made, and never if making it has failed. A @_ready@
-- of this kind runs after the state of 'AtReady' has been made.
virtual :: VirtualMethod p f -> (Ref s -> f) -> Virtual p s
virtual method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnState (virtualMethodCall method . implementation))

-- | Implements the method with a function which runs at any time, such as for
-- @_enter_tree@, which comes before @_ready@. It gets the engine object instead
-- of the state.
beforeReady :: VirtualMethod p f -> (Obj p -> f) -> Virtual p s
beforeReady method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnObject (virtualMethodCall method . implementation))

-- | Like 'virtual', for a method which has no description, such as one with
-- pointers. The function reads the arguments and writes the result itself, and
-- nothing checks the name or what it does with the pointers.
unsafeVirtual :: String -> (Ref s -> Ptr (Ptr ()) -> Ptr () -> GodotM ()) -> Virtual p s
unsafeVirtual name = Virtual name (\_ -> pure ()) . OnState

-- | Like 'unsafeVirtual', but runs at any time, as 'beforeReady' does.
unsafeBeforeReady :: String -> (Obj p -> Ptr (Ptr ()) -> Ptr () -> GodotM ()) -> Virtual p s
unsafeBeforeReady name = Virtual name (\_ -> pure ()) . OnObject

data Instance p s = Instance (Obj p) (IORef (Maybe (Ref s)))

createInstance :: Lifecycle p s -> Obj p -> GodotM (Instance p s)
createInstance lifecycle object = do
  first <- case lifecycle of
    AtReady _ -> pure Nothing
    AtCreation make -> made make
    AtCreationWith _ make -> made make
  Instance object <$> liftIO (newIORef first)
  where
    made make = make object >>= fmap (Just . Ref) . liftIO . newIORef

-- | The state, if it has been made
instanceState :: Instance p s -> IO (Maybe (Ref s))
instanceState (Instance _ cell) = readIORef cell

lifecycleProperties :: Lifecycle p s -> [Property s]
lifecycleProperties (AtCreationWith properties _) = properties
lifecycleProperties _ = []

-- | The virtual methods which a class with these has to offer to the engine.
methodNames :: Lifecycle p s -> [Virtual p s] -> [String]
methodNames lifecycle virtuals = nub (made ++ map virtualName virtuals)
  where
    made = case lifecycle of
      AtReady _ -> ["_ready"]
      _ -> []

-- | Runs the method with the name on the instance, given the pointers to the
-- arguments and the one for the result. If several implement it, they run in
-- their order, and the result of the last one counts.
dispatch :: Lifecycle p s -> [Virtual p s] -> String -> Instance p s -> Ptr (Ptr ()) -> Ptr () -> GodotM ()
dispatch lifecycle virtuals name (Instance object cell) arguments result = do
  let matching = [implementation | implementation <- virtuals, virtualName implementation == name]
  -- First, so that there is a result even if an implementation does not run or fails
  liftIO (mapM_ (`virtualDefault` result) matching)
  case lifecycle of
    AtReady make | name == "_ready" -> do
      existing <- liftIO (readIORef cell)
      when (isNothing existing) $ do
        state <- make object
        liftIO (newIORef state >>= writeIORef cell . Just . Ref)
    _ -> pure ()
  mapM_ (run . virtualBody) matching
  where
    run (OnState body) = liftIO (readIORef cell) >>= mapM_ (\state -> body state arguments result)
    run (OnObject body) = body object arguments result
