-- | The members which a class of an extension registers, so that the engine, the
-- editor and scripts can call into it: methods and properties here, and signals
-- in "Godot.Signal".
--
-- A signature is built argument by argument, with the names which scripts see
-- and the types of "Godot.ValueType". The type of the function has to match it:
--
-- > takeDamageMethod :: Method Player
-- > takeDamageMethod = method "take_damage" (arg "amount" int $ returns int) takeDamage
-- >
-- > takeDamage :: Ref Player -> Int64 -> GodotM Int64
--
-- Properties belong to the way the state is made ('Godot.Lifecycle.AtCreationWith'),
-- as the engine sets them before a node is ready. Their values are kept in the
-- state:
--
-- > speedProperty :: Property Player
-- > speedProperty = property "speed" double speed (\v s -> s {speed = v}) `withHint` range 0 500
--
-- "Godot.Member.TH" writes out the methods from the types of their functions.
module Godot.Member
  ( -- * Signatures
    Signature,
    arg,
    returns,
    noMore,

    -- * Methods
    Method,
    method,

    -- * Properties
    Property,
    property,
    Hint,
    withHint,
    range,

    -- * Signals
    SignalDeclaration,
  )
where

import Data.Void (Void, absurd)
import Foreign.Ptr (Ptr)
import Godot.Core
import Godot.Lifecycle (Ref)
import Godot.Member.Internal
import Godot.ValueType.Internal
import Godot.Variant (Variant (..))

-- | An argument with its name, before the rest of the signature.
arg :: String -> Type a -> Signature k f -> Signature k (a -> f)
arg name t rest =
  Signature
    { signatureArguments = (name, typeInfo t) : signatureArguments rest,
      signatureResult = signatureResult rest,
      signatureZero = signatureZero rest,
      signatureDecode = \function index given -> case given of
        value : others ->
          typeDecode t value
            >>= maybe (pure (Left index)) (\x -> signatureDecode rest (function x) (index + 1) others)
        [] -> pure (Left index),
      signatureRead = \function index arguments ->
        typeRead t arguments index
          >>= maybe (pure (Left index)) (\x -> signatureRead rest (function x) (index + 1) arguments),
      signatureCollect = \kind send x ->
        signatureCollect rest kind (send . (typeEncode t x :))
    }

-- | The end of the signature of a function which returns a value.
returns :: Type r -> Signature Void (GodotM r)
returns t =
  Signature
    { signatureArguments = [],
      signatureResult = Just (typeInfo t),
      signatureZero = typeZero t,
      signatureDecode = \function _ _ -> done function,
      signatureRead = \function _ _ -> done function,
      signatureCollect = absurd
    }
  where
    done function = pure . Right $ do
      value <- function
      pure (Returned (typeEncode t value) (\result -> typeWrite t result value) (typeReleased t value))

-- | The end of the signature of a function without a result, and of the
-- arguments of a signal.
noMore :: Signature () (GodotM ())
noMore =
  Signature
    { signatureArguments = [],
      signatureResult = Nothing,
      signatureZero = nothing,
      signatureDecode = \function _ _ -> done function,
      signatureRead = \function _ _ -> done function,
      signatureCollect = \() send -> send []
    }
  where
    done function = pure (Right (Returned VariantNil nothing (pure ()) <$ function))
    nothing :: (Monad m) => Ptr () -> m ()
    nothing _ = pure ()

-- | A method with the name which scripts see. The function gets the state of the
-- instance and the arguments. Like a virtual method, it does not run before the
-- state has been made.
method :: String -> Signature k f -> (Ref s -> f) -> Method s
method = Method

-- | A property with its name, its type, and the functions which read it from the
-- state and put it there. The class gets the methods @get_@ and @set_@ followed
-- by the name for it.
property :: String -> Type a -> (s -> a) -> (a -> s -> s) -> Property s
property = Property

-- | Tells the editor more about the values of the property.
withHint :: Property s -> Hint -> Property s
withHint (Property name t get set) hint =
  Property name t {typeInfo = (typeInfo t) {infoHint = hint}} get set

-- | The editor offers numbers from the first to the second one. Scripts can set
-- others.
range :: Double -> Double -> Hint
range low high = Hint 1 (show low ++ "," ++ show high)
