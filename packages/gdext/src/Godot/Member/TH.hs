{-# LANGUAGE TemplateHaskell #-}

-- | Writes out methods from the types of their functions. This is only a shorter
-- way to write what "Godot.Member" offers:
--
-- > {-# LANGUAGE TemplateHaskell #-}
-- >
-- > takeDamageMethod :: Method Player
-- > takeDamageMethod = $(declareMethod "take_damage" ["amount"] 'takeDamage)
--
-- stands for
--
-- > takeDamageMethod = method "take_damage" (arg "amount" godotType $ returns godotType) takeDamage
--
-- The types of the arguments and of the result need instances of
-- 'Godot.ValueType.GodotType'.
module Godot.Member.TH (declareMethod) where

import Control.Monad (unless)
import Godot.Core (GodotM)
import Godot.Member
import Godot.ValueType (GodotType (..))
import Language.Haskell.TH

-- | The method with the name which scripts see, the names of its arguments, and
-- its function. The type of the function has to be written as
-- @Ref s -> a -> ... -> GodotM r@, and the function has to be defined above the
-- splice, as Template Haskell requires.
declareMethod :: String -> [String] -> Name -> Q Exp
declareMethod scriptName names function = do
  signature <- reify function >>= typeOf
  (arguments, result) <- case parts (unwrap signature) of
    (_ref : arguments, AppT (ConT monad) result) | monad == ''GodotM -> pure (arguments, result)
    _ -> complain ("needs a type of the form Ref s -> ... -> GodotM r, not " ++ pprint signature)
  unless (length arguments == length names) $
    complain ("has " ++ show (length arguments) ++ " arguments, and " ++ show (length names) ++ " names were given")
  end <-
    if result == TupleT 0
      then [|noMore|]
      else [|returns godotType|]
  built <- foldr argument (pure end) names
  [|method scriptName $(pure built) $(varE function)|]
  where
    argument name rest = [|arg name godotType $rest|]

    typeOf (VarI _ found _) = pure found
    typeOf _ = complain "is not a function"

    unwrap (ForallT _ _ inner) = unwrap inner
    unwrap other = other

    -- The types of the arguments and of the result
    parts (AppT (AppT ArrowT argumentType) rest) =
      let (others, result) = parts rest in (argumentType : others, result)
    parts (AppT (AppT (AppT MulArrowT _) argumentType) rest) =
      let (others, result) = parts rest in (argumentType : others, result)
    parts other = ([], other)

    complain what = fail ("declareMethod: " ++ nameBase function ++ " " ++ what)
