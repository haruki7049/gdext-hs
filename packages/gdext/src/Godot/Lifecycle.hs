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
    virtualWithSuper,
    beforeReadyWithSuper,
    unsafeVirtual,
    unsafeBeforeReady,
    beforeUnload,

    -- * Instances
    Instance,
    createInstance,
    instanceState,
    lifecycleProperties,
    methodNames,
    dispatch,

    -- * Instances of derived classes
    Parts,
    noParts,
    addPart,
    runParts,
    readyParts,
    unloadParts,
    partInstanceState,
  )
where

import Control.Monad (forM_, when)
import Data.Dynamic (toDyn)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Typeable (Typeable)
import Foreign.Ptr (Ptr)
import Godot.ClassRegistry (Part (..), Parts (..), partState, readyParts, runParts, unloadParts)
import Godot.Core
import Godot.Guard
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
    --
    -- When the editor reloads the extension, the state of a node which has been
    -- ready is made again, after its properties have been restored. The
    -- implementations of @_ready@ do not run again.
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

-- | What an implementation gets: the action which runs the implementation of
-- the method of the class it is derived from, and the state or the object.
data Body p s
  = OnState (GodotM () -> Ref s -> Call)
  | OnObject (GodotM () -> Obj p -> Call)
  | -- | Not a method of the engine, see 'beforeUnload'
    OnUnload (Ref s -> GodotM ())

-- | Implements the method with a function which gets the state. It does not run
-- before the state has been made, and never if making it has failed. A @_ready@
-- of this kind runs after the state of 'AtReady' has been made.
virtual :: VirtualMethod p f -> (Ref s -> f) -> Virtual p s
virtual method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnState (\_ -> virtualMethodCall method . implementation))

-- | Implements the method with a function which runs at any time, such as for
-- @_enter_tree@, which comes before @_ready@. It gets the engine object instead
-- of the state.
beforeReady :: VirtualMethod p f -> (Obj p -> f) -> Virtual p s
beforeReady method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnObject (\_ -> virtualMethodCall method . implementation))

-- | Like 'virtual', for a class derived from another class of the extension
-- which implements the method too. Only the implementation of the class of the
-- object runs, as the one of a script does, so the function gets the action
-- which runs the one of the class it is derived from, as @super@ does in a
-- script. The action passes the arguments of the call on, and does not return
-- the result of the method: the result of the function counts. If no class
-- which the class is derived from implements the method, the action does
-- nothing.
virtualWithSuper :: VirtualMethod p f -> (GodotM () -> Ref s -> f) -> Virtual p s
virtualWithSuper method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnState (\super -> virtualMethodCall method . implementation super))

-- | Like 'beforeReady', with the action of 'virtualWithSuper'.
beforeReadyWithSuper :: VirtualMethod p f -> (GodotM () -> Obj p -> f) -> Virtual p s
beforeReadyWithSuper method implementation =
  Virtual
    (virtualMethodName method)
    (virtualMethodDefault method)
    (OnObject (\super -> virtualMethodCall method . implementation super))

-- | Like 'virtual', for a method which has no description, such as one with
-- pointers. The function reads the arguments and writes the result itself, and
-- nothing checks the name or what it does with the pointers.
unsafeVirtual :: String -> (Ref s -> Ptr (Ptr ()) -> Ptr () -> GodotM ()) -> Virtual p s
unsafeVirtual name = Virtual name (\_ -> pure ()) . OnState . const

-- | Like 'unsafeVirtual', but runs at any time, as 'beforeReady' does.
unsafeBeforeReady :: String -> (Obj p -> Ptr (Ptr ()) -> Ptr () -> GodotM ()) -> Virtual p s
unsafeBeforeReady name = Virtual name (\_ -> pure ()) . OnObject . const

-- | Runs the function for every object which has a state, right before the
-- extension is unloaded: when the editor reloads it, and when the engine quits
-- for the objects which are still alive then. Put it in @virtuals@, although it
-- is not a method of the engine.
--
-- Stop here whatever may call back into the library, such as a listener of a C
-- library or a thread of your own, as the code of the callback is gone
-- afterwards. The editor has saved the stored properties by now, including the
-- metadata of the object, so a change of them here may be lost in a reload.
--
-- In a class derived from another class of the extension, the functions of
-- every class run, starting with the one of the class of the object, so there
-- is no action like the one of 'virtualWithSuper'. An exception is printed, and
-- the other functions still run.
beforeUnload :: (Ref s -> GodotM ()) -> Virtual p s
beforeUnload = Virtual "" (\_ -> pure ()) . OnUnload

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
methodNames lifecycle virtuals = nub (made ++ [virtualName method | method <- virtuals, isMethod (virtualBody method)])
  where
    isMethod (OnUnload _) = False
    isMethod _ = True
    made = case lifecycle of
      AtReady _ -> ["_ready"]
      _ -> []

-- | Runs the method with the name on the instance, given the pointers to the
-- arguments and the one for the result. If several implement it, they run in
-- their order, and the result of the last one counts.
dispatch :: Lifecycle p s -> [Virtual p s] -> String -> Instance p s -> Ptr (Ptr ()) -> Ptr () -> GodotM ()
dispatch lifecycle virtuals name made arguments result = do
  -- First, so that there is a result even if an implementation does not run or fails
  writeDefaults virtuals name result
  when (name == "_ready") (makeAtReady lifecycle made)
  runImplementations virtuals name made (pure ()) arguments result

writeDefaults :: [Virtual p s] -> String -> Ptr () -> GodotM ()
writeDefaults virtuals name result = liftIO (mapM_ (`virtualDefault` result) (matching virtuals name))

matching :: [Virtual p s] -> String -> [Virtual p s]
matching virtuals name = [implementation | implementation <- virtuals, virtualName implementation == name]

-- | Makes the state of 'AtReady' if it does not exist yet.
makeAtReady :: Lifecycle p s -> Instance p s -> GodotM ()
makeAtReady (AtReady make) (Instance object cell) = do
  existing <- liftIO (readIORef cell)
  when (isNothing existing) $ do
    state <- make object
    liftIO (newIORef state >>= writeIORef cell . Just . Ref)
makeAtReady _ _ = pure ()

runImplementations :: [Virtual p s] -> String -> Instance p s -> GodotM () -> Ptr (Ptr ()) -> Ptr () -> GodotM ()
runImplementations virtuals name (Instance object cell) super arguments result =
  mapM_ (run . virtualBody) (matching virtuals name)
  where
    run (OnState body) = liftIO (readIORef cell) >>= mapM_ (\state -> body super state arguments result)
    run (OnObject body) = body super object arguments result
    run (OnUnload _) = pure ()

-- | Runs the functions of 'beforeUnload', if the state has been made.
runUnload :: [Virtual p s] -> Instance p s -> GodotM ()
runUnload virtuals (Instance _ cell) =
  withRunInIO $ \inGodot -> do
    made <- readIORef cell
    forM_ made $ \state ->
      sequence_ [guarded "beforeUnload" () (inGodot (action state)) | Virtual _ _ (OnUnload action) <- virtuals]

-- | The instance of an object which has no parts yet.
noParts :: Ptr () -> Parts
noParts object = Parts object [] Map.empty

-- | Adds the part of the class with the name to the instance of an object of a
-- class which is derived from it, or of the class itself, after the parts of
-- the classes which it is derived from. It makes the state, if it is made when
-- the object is created.
addPart :: (Typeable s) => String -> Lifecycle p s -> [Virtual p s] -> Obj p -> Parts -> GodotM Parts
addPart name lifecycle virtuals object parts = do
  made@(Instance _ cell) <- createInstance lifecycle object
  part <- withRunInIO $ \inGodot ->
    pure
      Part
        { partImplements = not . null . matching virtuals,
          partReady = inGodot (makeAtReady lifecycle made),
          partRun = \method super arguments result -> inGodot $ do
            writeDefaults virtuals method result
            runImplementations virtuals method made (liftIO super) arguments result,
          partUnload = inGodot (runUnload virtuals made)
        }
  pure
    parts
      { partsInOrder = partsInOrder parts ++ [part],
        partsStates = Map.insert name (toDyn cell) (partsStates parts)
      }

-- | The state of the part of the class with the name, if it has been made.
partInstanceState :: (Typeable s) => String -> Parts -> IO (Maybe (Ref s))
partInstanceState name parts = case partState name parts of
  Just cell -> readIORef cell
  Nothing -> pure Nothing
