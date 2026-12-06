-- | Descriptions of the virtual methods of the engine, and the classes they
-- belong to. "Godot.ClassTags" and the modules @Godot.Virtuals.A@ to
-- @Godot.Virtuals.Z@ are generated from these. The functions here which make
-- one by hand are unsafe: nothing checks them against the engine.
module Godot.VirtualMethod
  ( -- * Classes
    EngineClass,
    engineClassName,
    unsafeEngineClass,

    -- * Classes of extensions
    ExtensionClass,
    extensionClass,
    extensionClassName,
    extensionClassParent,
    classOf,

    -- * Virtual methods
    VirtualMethod,
    virtualMethodName,
    virtualMethodDefault,
    virtualMethodCall,
    unsafeVirtualMethod,
  )
where

import Foreign.Ptr (Ptr)
import Godot.Core (GodotM)
import Godot.Object.Internal (Obj)

-- | A class of the engine which a class of an extension can derive from. The
-- parameter lists the class and those it is derived from, starting with
-- @Object@: for @Node2D@ it is
-- @ObjectTag (NodeTag (CanvasItemTag (Node2DTag ())))@.
newtype EngineClass p = EngineClass String

engineClassName :: EngineClass p -> String
engineClassName (EngineClass name) = name

-- | A class by its name, for which any virtual method is accepted if the
-- parameter is left open. Also for deriving from a class of an extension.
unsafeEngineClass :: String -> EngineClass p
unsafeEngineClass = EngineClass

-- | A class of an extension, whose objects have the list of classes @q@.
data ExtensionClass q = ExtensionClass
  { extensionClassName :: String,
    extensionClassParent :: String
  }

-- | The class with the name, derived from the parent. The function takes its
-- objects as ones of the parent, such as @asNode2D@ for 'node2DClass', which
-- makes the list of classes agree with the parent. Nothing checks that the list
-- ends with a type which is only used for this class.
extensionClass :: String -> EngineClass p -> (Obj q -> Obj p') -> ExtensionClass q
extensionClass name parent _ = ExtensionClass name (engineClassName parent)

-- | The class as a value, such as for 'Godot.Cast.castTo'.
classOf :: ExtensionClass q -> EngineClass q
classOf = EngineClass . extensionClassName

-- | A virtual method of the class @p@ and of those derived from it. @f@ is the
-- type of the functions which implement it, such as @Double -> GodotM ()@.
data VirtualMethod p f = VirtualMethod
  { -- | The name in the engine, such as @_process@
    virtualMethodName :: String,
    -- | Writes the result of a call which does not reach an implementation,
    -- given the pointer for the result
    virtualMethodDefault :: Ptr () -> IO (),
    -- | Calls the implementation with the arguments and writes its result,
    -- given the pointers to the arguments and the pointer for the result
    virtualMethodCall :: f -> Ptr (Ptr ()) -> Ptr () -> GodotM ()
  }

unsafeVirtualMethod ::
  String ->
  (Ptr () -> IO ()) ->
  (f -> Ptr (Ptr ()) -> Ptr () -> GodotM ()) ->
  VirtualMethod p f
unsafeVirtualMethod = VirtualMethod
