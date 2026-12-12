-- | Makes callables of the engine from Haskell functions which return values,
-- such as for @Array.sort_custom@. The signature is built as the one of a method
-- (see "Godot.Member"):
--
-- > less <- newCallable self (arg "a" int $ arg "b" int $ returns bool) (\a b -> pure (a < b))
-- > arraySortCustom numbers less
--
-- A callable belongs to an owner, usually the node which makes it: once that is
-- freed, the callable is no longer valid. The function is released once neither
-- the engine nor Haskell holds the callable, and when the extension is unloaded.
--
-- The function runs on the thread which calls the callable. A call with
-- arguments which are not of the types of the signature is refused. If the
-- function fails, the failure is reported and the result is @null@.
--
-- To connect a function to a signal, use "Godot.Signal".
module Godot.Callable (newCallable) where

import Foreign.C.Types (CInt)
import Foreign.Ptr (castPtr, nullPtr)
import Foreign.Storable (poke)
import Godot.Call (answerCall)
import Godot.Connections
import Godot.Core
import Godot.Custom
import Godot.Interface
import Godot.Member.Internal (Signature (signatureArguments))

-- | A callable for the owner which calls the function.
newCallable :: Obj o -> Signature k f -> f -> GodotM Callable
newCallable owner signature function = withContext $ \ctx -> do
  let live = connections ctx
  ownerId <- instanceId ctx owner
  key <- reserveKey live
  -- The engine does not check the owner of a custom callable itself.
  let alive = (/= nullPtr) <$> objectGetInstanceFromId (interface ctx) ownerId
      invoke given count result callError = do
        here <- alive
        if here
          then answerCall ctx "callable" signature ($ function) given count result callError
          else -- @GDEXTENSION_CALL_ERROR_INSTANCE_IS_NULL@
            poke (castPtr callError) (5 :: CInt)
  made <- makeCallbacks ctx
  insertEntry live key (Entry "callable" invoke (removeEntry live key) (pure ()) alive (length (signatureArguments signature)))
  newCustomCallable ctx made key ownerId
