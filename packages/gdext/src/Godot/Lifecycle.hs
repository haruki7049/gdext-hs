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
    Virtual (..),

    -- * Instances
    Instance,
    createInstance,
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

-- | How the state of a new instance is made, given the engine object.
data Lifecycle s
  = -- | When the node is ready, in @_ready@, where its children can be made. For
    -- classes derived from @Node@. The state is made once, even if the node is
    -- ready again.
    AtReady (Object -> GodotM s)
  | -- | When the object is created. For classes which are not nodes, which are
    -- never ready.
    AtCreation (Object -> GodotM s)

-- | A virtual method of the parent class, such as @_process@. The second
-- argument of the functions are the pointers to the arguments.
data Virtual s
  = -- | Gets the state. It does not run before the state has been made, and
    -- never if making it has failed. A @_ready@ of this kind runs after the state
    -- of 'AtReady' has been made.
    Virtual String (Ref s -> Ptr (Ptr ()) -> GodotM ())
  | -- | Runs at any time, such as @_enter_tree@, which comes before @_ready@. It
    -- gets the engine object instead of the state.
    BeforeReady String (Object -> Ptr (Ptr ()) -> GodotM ())

virtualName :: Virtual s -> String
virtualName (Virtual name _) = name
virtualName (BeforeReady name _) = name

data Instance s = Instance Object (IORef (Maybe (Ref s)))

createInstance :: Lifecycle s -> Object -> GodotM (Instance s)
createInstance lifecycle object = do
  first <- case lifecycle of
    AtReady _ -> pure Nothing
    AtCreation make -> make object >>= fmap (Just . Ref) . liftIO . newIORef
  Instance object <$> liftIO (newIORef first)

-- | The virtual methods which a class with these has to offer to the engine.
methodNames :: Lifecycle s -> [Virtual s] -> [String]
methodNames lifecycle virtuals = nub (made ++ map virtualName virtuals)
  where
    made = case lifecycle of
      AtReady _ -> ["_ready"]
      AtCreation _ -> []

-- | Runs the method with the name on the instance.
dispatch :: Lifecycle s -> [Virtual s] -> String -> Instance s -> Ptr (Ptr ()) -> GodotM ()
dispatch lifecycle virtuals name (Instance object cell) arguments = do
  case lifecycle of
    AtReady make | name == "_ready" -> do
      existing <- liftIO (readIORef cell)
      when (isNothing existing) $ do
        state <- make object
        liftIO (newIORef state >>= writeIORef cell . Just . Ref)
    _ -> pure ()
  mapM_ call [virtual | virtual <- virtuals, virtualName virtual == name]
  where
    call (Virtual _ method) = liftIO (readIORef cell) >>= mapM_ (`method` arguments)
    call (BeforeReady _ method) = method object arguments
