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
    unsafeVirtual,
    unsafeBeforeReady,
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
    guarded,
  )
where

import Control.Monad (forM, forM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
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
import Godot.Core
import Godot.Guard
import Godot.Interface
import Godot.Lifecycle
import Godot.Member
import Godot.Registration
import Godot.ValueType.Internal
import Godot.VirtualMethod

type CreateInstance = Ptr () -> Word8 -> IO (Ptr ())

type FreeInstance = Ptr () -> Ptr () -> IO ()

type CallVirtual = Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO ()

type GetVirtual = Ptr () -> Ptr () -> Word32 -> IO (FunPtr CallVirtual)

-- | Fills @GDExtensionClassCreationInfo5@ and registers the class. It takes the
-- registration function of the interface, the library, the class name, the
-- parent class name and the callbacks. The struct is built in C, against the
-- generated header.
foreign import ccall safe "hs_gd_register_class"
  registerClassInC ::
    FunPtr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    FunPtr CreateInstance ->
    FunPtr FreeInstance ->
    FunPtr GetVirtual ->
    IO ()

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
  wrapCallVirtual :: CallVirtual -> IO (FunPtr CallVirtual)

foreign import ccall "wrapper"
  wrapGetVirtual :: GetVirtual -> IO (FunPtr GetVirtual)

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
registerClass :: ClassSpec s -> GodotM (GodotM ())
registerClass (ClassSpec this life implementations ownMethods ownSignals) = withContext $ \ctx -> do
  let api = interface ctx
      registered = extensionClassName this
      parentName = extensionClassParent this
  name <- stringName ctx registered
  parent <- stringName ctx parentName

  -- The virtual methods which the engine asks for
  overrides <- forM (methodNames life implementations) $ \overridden -> do
    methodName <- stringName ctx overridden
    callback <- wrapCallVirtual $ \instancePtr arguments result ->
      guarded overridden () $ do
        releasePendingValues ctx
        made <- deRefStablePtr (castPtrToStablePtr instancePtr)
        runGodot ctx (dispatch life implementations overridden made arguments result)
    pure (methodName, callback)

  create <- wrapCreateInstance $ \_classData notifyPostInitialize ->
    guarded "create_instance" nullPtr $ do
      pointer <- classdbConstructObject2 api parent
      releasePendingValues ctx
      object <- requireObject ("new " ++ parentName) (borrowedObject pointer)
      made <- runGodot ctx (createInstance life (unsafeRetypeObject object))
      stable <- newStablePtr made
      objectSetInstance api pointer name (castStablePtrToPtr stable)
      unless (notifyPostInitialize == 0) $
        runGodot ctx $
          callMethod "Object" "notification" 4023243586 object [argInt 0, argBool False]
      pure pointer

  destroyInstance <- wrapFreeInstance $ \_classData instancePtr ->
    guarded "free_instance" () $
      freeStablePtr (castPtrToStablePtr instancePtr)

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
    getVirtual

  releases <- newIORef []
  let stateOf instancePtr = deRefStablePtr (castPtrToStablePtr instancePtr) >>= instanceState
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
    classdbUnregisterExtensionClass api (library ctx) name
    freeHaskellFunPtr create
    freeHaskellFunPtr destroyInstance
    freeHaskellFunPtr getVirtual
    forM_ overrides (freeHaskellFunPtr . snd)
    readIORef releases >>= sequence_
