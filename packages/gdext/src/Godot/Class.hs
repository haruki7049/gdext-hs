{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Registration of an extension class whose instances carry a Haskell state,
-- which the library keeps (see "Godot.Lifecycle").
--
-- The parent class is a value of "Godot.ClassTags", and virtual methods are
-- implemented with their descriptions in @Godot.Virtuals.A@ to
-- @Godot.Virtuals.Z@, which also fix the types of the arguments and results.
-- Methods, properties and signals of the class itself are made with
-- "Godot.Member" and "Godot.Signal".
--
-- The class has a type of its own, which lists the classes it is derived from
-- and ends with a type for itself, so that its signals are not emitted on, or
-- connected to, other objects of the parent class:
--
-- > data SpinnerTag sub
-- >
-- > type SpinnerClasses = ObjectTag (NodeTag (CanvasItemTag (Node2DTag (SpinnerTag ()))))
-- >
-- > spinnerClass :: ExtensionClass SpinnerClasses
-- > spinnerClass = extensionClass "Spinner" node2DClass asNode2D
-- >
-- > spinnerSpec :: ClassSpec Spinner
-- > spinnerSpec =
-- >   ClassSpec
-- >     { thisClass = spinnerClass,
-- >       lifecycle = AtReady ready,
-- >       virtuals = [virtual nodeVirtualProcess process],
-- >       methods = [],
-- >       signals = []
-- >     }
-- >
-- > process :: Ref Spinner -> Double -> GodotM ()
--
-- A class without a type of its own has the one of its parent, with
-- @extensionClass \"Spinner\" node2DClass id@.
--
-- A class can be derived from another class of the extension, as a script
-- extends another script, once the other class has been registered:
--
-- > fastSpinnerClass :: ExtensionClass SpinnerClasses
-- > fastSpinnerClass = extensionClass "FastSpinner" (classOf spinnerClass) id
--
-- Its objects have the state of the other class too, which 'classState' finds.
-- The engine runs one implementation of a virtual method, the one of the class
-- of the object or of the nearest class which it is derived from, and
-- 'virtualWithSuper' runs the one of the class it is derived from, as @super@
-- does.
--
-- The editor can reload an extension whose @.gdextension@ file says
-- @reloadable = true@. The engine keeps the objects and the values of their
-- stored properties, while every Haskell state is made anew (see 'Lifecycle').
module Godot.Class
  ( ClassSpec (..),
    Lifecycle (..),
    Ref,
    getState,
    putState,
    modifyState,
    updateState,
    Virtual,
    virtual,
    beforeReady,
    virtualWithSuper,
    beforeReadyWithSuper,
    unsafeVirtual,
    unsafeBeforeReady,
    beforeUnload,
    EngineClass,
    unsafeEngineClass,
    ExtensionClass,
    extensionClass,
    classOf,
    VirtualMethod,
    Method,
    Property,
    SignalDeclaration,
    registerClass,
    classState,
    guarded,
  )
where

import Control.Exception (onException)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int32)
import Data.List (nub)
import Data.Typeable (Typeable)
import Data.Word (Word32, Word8)
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import Foreign.StablePtr
  ( castPtrToStablePtr,
    castStablePtrToPtr,
    deRefStablePtr,
    freeStablePtr,
    newStablePtr,
  )
import Foreign.Storable (peek)
import Godot.Cast (castTo)
import Godot.ClassRegistry
import Godot.ClassTags (nodeClass)
import Godot.Classes.E (engineIsEditorHint, engineSingleton)
import Godot.Classes.N (nodeIsNodeReady)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Godot.Lifecycle
import Godot.Member
import Godot.Native (registerClassInC)
import Godot.Object.Internal (Obj (..))
import Godot.Registration
import Godot.ValueType.Internal
import Godot.VirtualMethod

type CreateInstance = Ptr () -> Word8 -> IO (Ptr ())

type FreeInstance = Ptr () -> Ptr () -> IO ()

type RecreateInstance = Ptr () -> Ptr () -> IO (Ptr ())

type Notification = Ptr () -> Int32 -> Word8 -> IO ()

type CallVirtual = Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO ()

type GetVirtual = Ptr () -> Ptr () -> Word32 -> IO (FunPtr CallVirtual)

-- | A class of an extension. The virtual methods have to belong to the parent
-- class or to one which it is derived from.
data ClassSpec s = forall q. ClassSpec
  { -- | The name, the parent and the type of the class
    thisClass :: ExtensionClass q,
    -- | When and how the state of an instance is made, and the properties
    lifecycle :: Lifecycle q s,
    virtuals :: [Virtual q s],
    -- | The methods which scripts can call
    methods :: [Method s],
    -- | The signals of the class
    signals :: [SignalDeclaration q]
  }

foreign import ccall "wrapper"
  wrapCreateInstance :: CreateInstance -> IO (FunPtr CreateInstance)

foreign import ccall "wrapper"
  wrapFreeInstance :: FreeInstance -> IO (FunPtr FreeInstance)

foreign import ccall "wrapper"
  wrapRecreateInstance :: RecreateInstance -> IO (FunPtr RecreateInstance)

foreign import ccall "wrapper"
  wrapNotification :: Notification -> IO (FunPtr Notification)

foreign import ccall "wrapper"
  wrapCallVirtual :: CallVirtual -> IO (FunPtr CallVirtual)

foreign import ccall "wrapper"
  wrapGetVirtual :: GetVirtual -> IO (FunPtr GetVirtual)

-- | @NOTIFICATION_EXTENSION_RELOADED@ of @Object@, which an object gets once the
-- engine has reloaded the extension and restored the properties of the objects
notificationExtensionReloaded :: Int32
notificationExtensionReloaded = 2

-- | The getter and the setter of the property, and the action which registers
-- it once they are
propertyParts :: Property s -> (Method s, Method s, Context -> Ptr () -> IO ())
propertyParts (Property name t get set) =
  ( method getterName (returns t) (fmap get . getState),
    method setterName (arg "value" t noMore) (\ref value -> modifyState ref (set value)),
    \ctx classPointer -> registerProperty ctx classPointer name (typeInfo t) setterName getterName
  )
  where
    getterName = "get_" ++ name
    setterName = "set_" ++ name

-- | Registers the class and returns the action that unregisters it.
--
-- The parent can be a class of the extension which has been registered before
-- (with 'classOf'). An object of the class then has the state of the parent too,
-- which 'classState' finds, and its properties and methods. As in a script which
-- extends another one, the engine runs only one implementation of a virtual
-- method: the one of the class, or of the nearest class it is derived from
-- which has one (see 'virtualWithSuper'). The states are made starting with the
-- one of the class which is derived from the engine class, and every state which
-- is made in @_ready@ is made before an implementation of @_ready@ runs.
registerClass :: (Typeable s) => ClassSpec s -> GodotM (GodotM ())
registerClass (ClassSpec this life implementations ownMethods ownSignals) = withContext $ \ctx -> do
  let api = interface ctx
      registry = classes ctx
      registered = extensionClassName this
      parentName = extensionClassParent this
  name <- stringName ctx registered
  parent <- stringName ctx parentName
  inherited <- lookupClass registry parentName
  let -- The engine class which the objects are made of
      engineClass = maybe parentName entryBase inherited
      offered = nub (maybe [] entryVirtuals inherited ++ methodNames life implementations)
      partsOf pointer = do
        earlier <- maybe (pure (noParts pointer)) (`entryParts` pointer) inherited
        object <- requireObject ("new " ++ registered) (borrowedObject pointer)
        runGodot ctx (addPart registered life implementations (unsafeRetypeObject object) earlier)
  base <- stringName ctx engineClass

  -- The virtual methods which the engine asks for. It only asks the class of
  -- an object, so the class offers the ones of the classes it is derived from.
  overrides <- forM offered $ \overridden -> do
    methodName <- stringName ctx overridden
    callback <- wrapCallVirtual $ \instancePtr arguments result ->
      guarded overridden () $ do
        releasePendingValues ctx
        parts <- deRefStablePtr (castPtrToStablePtr instancePtr)
        runParts parts overridden arguments result
    pure (methodName, callback)

  -- The engine only creates the instance of the class of an object, so it has
  -- the parts of the classes which the class is derived from.
  create <- wrapCreateInstance $ \_classData notifyPostInitialize ->
    guarded "create_instance" nullPtr $ do
      pointer <- classdbConstructObject2 api base
      releasePendingValues ctx
      object <- requireObject ("new " ++ engineClass) (borrowedObject pointer)
      -- Nothing else frees the object if its state cannot be made, as the engine
      -- does not know it.
      parts <- partsOf pointer `onException` objectDestroy api pointer
      stable <- newStablePtr parts
      objectSetInstance api pointer name (castStablePtrToPtr stable)
      insertObject registry pointer parts
      unless (notifyPostInitialize == 0) $
        runGodot ctx $
          callMethod "Object" "notification" 4023243586 object [argInt 0, argBool False]
      pure pointer

  destroyInstance <- wrapFreeInstance $ \_classData instancePtr ->
    guarded "free_instance" () $ do
      let stable = castPtrToStablePtr instancePtr
      parts <- deRefStablePtr stable
      deleteObject registry (partsObject parts)
      freeStablePtr stable
      releaseWhileShuttingDown ctx

  -- When the editor reloads the extension, the engine keeps the objects and only
  -- asks for new instances. It attaches them to the objects itself, and then
  -- restores the properties.
  recreate <- wrapRecreateInstance $ \_classData pointer ->
    guarded "recreate_instance" nullPtr $ do
      releasePendingValues ctx
      parts <- partsOf pointer
      stable <- newStablePtr parts
      insertObject registry pointer parts
      pure (castStablePtrToPtr stable)

  -- The engine does not call @_ready@ again after a reload, so the states which
  -- are made there are made once the properties are restored. Only the editor
  -- reloads extensions, so that a game does not enter Haskell for every
  -- notification of every object.
  inEditor <- runGodot ctx (engineSingleton >>= engineIsEditorHint)
  notification <-
    if inEditor
      then wrapNotification $ \instancePtr what _reversed ->
        when (what == notificationExtensionReloaded) $
          guarded "notification" () $ do
            releasePendingValues ctx
            parts <- deRefStablePtr (castPtrToStablePtr instancePtr)
            object <- requireObject ("reloaded " ++ registered) (borrowedObject (partsObject parts))
            wasReady <- runGodot ctx (castTo nodeClass object >>= maybe (pure False) nodeIsNodeReady)
            when wasReady (readyParts parts)
      else pure nullFunPtr

  getVirtual <- wrapGetVirtual $ \_classData requested _hash ->
    guarded "get_virtual" nullFunPtr $ do
      -- Equal StringNames share their data, so the pointers can be compared.
      wanted <- peek (castPtr requested :: Ptr (Ptr ()))
      matches <- forM overrides $ \(methodName, callback) -> do
        candidate <- peek (castPtr methodName)
        pure [callback | candidate == wanted]
      pure $ case concat matches of
        callback : _ -> callback
        [] -> nullFunPtr

  registerClassInC
    (classdbRegisterExtensionClass5 api)
    (library ctx)
    name
    parent
    create
    destroyInstance
    recreate
    getVirtual
    notification
  insertClass registry registered (ClassEntry engineClass offered partsOf)

  releases <- newIORef []
  let stateOf instancePtr = deRefStablePtr (castPtrToStablePtr instancePtr) >>= partInstanceState registered
      add ownMethod = do
        release <- registerMethod ctx name registered stateOf ownMethod
        modifyIORef' releases (release :)
  mapM_ (registerSignal ctx name) ownSignals
  mapM_ add ownMethods
  forM_ (map propertyParts (lifecycleProperties life)) $ \(getter, setter, declare) -> do
    add getter
    add setter
    declare ctx name

  pure $ liftIO $ do
    deleteClass registry registered
    classdbUnregisterExtensionClass api (library ctx) name
    freeHaskellFunPtr create
    freeHaskellFunPtr destroyInstance
    freeHaskellFunPtr recreate
    freeHaskellFunPtr getVirtual
    when (notification /= nullFunPtr) (freeHaskellFunPtr notification)
    forM_ overrides (freeHaskellFunPtr . snd)
    readIORef releases >>= sequence_

-- | The state of the class which an object has, if the object is of the class
-- or of a class derived from it, and the state has been made. A class which is
-- derived from another class of the extension gets the state of the other
-- class this way, as a script gets the variables of the script it extends.
classState :: (Typeable s) => ClassSpec s -> Obj p -> GodotM (Maybe (Ref s))
classState (ClassSpec this _ _ _ _) (Obj pointer _) = withContext $ \ctx ->
  lookupObject (classes ctx) pointer
    >>= maybe (pure Nothing) (partInstanceState (extensionClassName this))
