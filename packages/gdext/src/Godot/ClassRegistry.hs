-- | The classes which this extension has registered, and the instances of their
-- objects, so that a class can be derived from another class of the extension.
--
-- An object of a class of the extension has one instance, which holds a part for
-- the class itself and one for each class of the extension it is derived from,
-- as an object of a script holds the variables of the scripts it extends. The
-- engine only knows the class of the object, so the instance answers for the
-- other classes too.
module Godot.ClassRegistry
  ( -- * Parts of instances
    Part (..),
    Parts (..),
    runParts,
    readyParts,
    unloadParts,
    partState,

    -- * Classes
    ClassEntry (..),
    Classes,
    newClasses,
    lookupClass,
    insertClass,
    deleteClass,

    -- * Objects
    insertObject,
    deleteObject,
    lookupObject,
    unloadObjects,
  )
where

import Control.Monad (forM_, when, (>=>))
import Data.Dynamic (Dynamic, fromDynamic)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Typeable (Typeable)
import Foreign.Ptr (Ptr)

-- | The part of an instance which belongs to one class: how it answers the
-- virtual methods of the engine.
data Part = Part
  { -- | Whether the class implements the virtual method with the name
    partImplements :: String -> Bool,
    -- | Makes the state of the class if it is made in @_ready@ and does not
    -- exist yet
    partReady :: IO (),
    -- | Runs the implementations of the class of the virtual method, given the
    -- action which runs the ones of the class it is derived from, and the
    -- pointers to the arguments and the one for the result
    partRun :: String -> IO () -> Ptr (Ptr ()) -> Ptr () -> IO (),
    -- | Runs what the class does before the extension is unloaded
    partUnload :: IO ()
  }

-- | The instance of an object: its parts, starting with the class which is
-- derived from the engine class, and their states by the names of their
-- classes.
data Parts = Parts
  { -- | The object
    partsObject :: Ptr (),
    partsInOrder :: [Part],
    partsStates :: Map.Map String Dynamic
  }

-- | Answers the virtual method with the name, as a script does: for @_ready@,
-- every part which makes its state then makes it, starting with the first one.
-- Then the implementations of the last part which has any run, and a call of
-- the implementation of the class it is derived from runs the ones of the
-- part before it which has any.
runParts :: Parts -> String -> Ptr (Ptr ()) -> Ptr () -> IO ()
runParts parts name arguments result = do
  when (name == "_ready") (readyParts parts)
  go (reverse (partsInOrder parts))
  where
    go [] = pure ()
    go (part : earlier)
      | partImplements part name = partRun part name (go earlier) arguments result
      | otherwise = go earlier

-- | Makes the states which are made in @_ready@ and do not exist yet, starting
-- with the one of the first part.
readyParts :: Parts -> IO ()
readyParts = mapM_ partReady . partsInOrder

-- | Runs what every part does before the extension is unloaded, starting with
-- the last one.
unloadParts :: Parts -> IO ()
unloadParts = mapM_ partUnload . reverse . partsInOrder

-- | The state of the class with the name, if the instance has a part for it
-- of the type.
partState :: (Typeable a) => String -> Parts -> Maybe a
partState name parts = Map.lookup name (partsStates parts) >>= fromDynamic

-- | A class which this extension has registered.
data ClassEntry = ClassEntry
  { -- | The engine class which its objects are made of
    entryBase :: String,
    -- | The virtual methods which it, or a class of the extension which it is
    -- derived from, answers
    entryVirtuals :: [String],
    -- | Makes the parts of the instance of an object, given the object which
    -- has been made of the engine class, starting with the first part
    entryParts :: Ptr () -> IO Parts
  }

-- | The classes by their names, and the instances of the objects of the
-- classes by the pointers of the objects.
data Classes = Classes (IORef (Map.Map String ClassEntry)) (IORef (Map.Map (Ptr ()) Parts))

newClasses :: IO Classes
newClasses = Classes <$> newIORef Map.empty <*> newIORef Map.empty

lookupClass :: Classes -> String -> IO (Maybe ClassEntry)
lookupClass (Classes classes _) name = Map.lookup name <$> readIORef classes

insertClass :: Classes -> String -> ClassEntry -> IO ()
insertClass (Classes classes _) name entry = atomicModifyIORef' classes (\m -> (Map.insert name entry m, ()))

deleteClass :: Classes -> String -> IO ()
deleteClass (Classes classes _) name = atomicModifyIORef' classes (\m -> (Map.delete name m, ()))

insertObject :: Classes -> Ptr () -> Parts -> IO ()
insertObject (Classes _ objects) pointer parts = atomicModifyIORef' objects (\m -> (Map.insert pointer parts m, ()))

deleteObject :: Classes -> Ptr () -> IO ()
deleteObject (Classes _ objects) pointer = atomicModifyIORef' objects (\m -> (Map.delete pointer m, ()))

lookupObject :: Classes -> Ptr () -> IO (Maybe Parts)
lookupObject (Classes _ objects) pointer = Map.lookup pointer <$> readIORef objects

-- | 'unloadParts' for every object. An object may be freed by what runs for
-- another one, so each is looked up again right before.
unloadObjects :: Classes -> IO ()
unloadObjects registry@(Classes _ objects) = do
  pointers <- Map.keys <$> readIORef objects
  forM_ pointers (lookupObject registry >=> mapM_ unloadParts)
