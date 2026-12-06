{-# LANGUAGE ForeignFunctionInterface #-}

-- | Registers the methods, properties and signals of an extension class.
module Godot.Registration
  ( registerMethod,
    registerProperty,
    registerSignal,
  )
where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless)
import Data.Int (Int32, Int64)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fromBool, toBool)
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, plusPtr)
import Foreign.Storable (peek, peekElemOff, poke, pokeByteOff)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Godot.Lifecycle (Ref)
import Godot.Member.Internal
import qualified Godot.Support as S
import Godot.ValueType.Internal
import Godot.Variant (Variant, peekVariant)

type Call = Ptr () -> Ptr () -> Ptr (Ptr ()) -> Int64 -> Ptr () -> Ptr () -> IO ()

type PtrCall = Ptr () -> Ptr () -> Ptr (Ptr ()) -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapCall :: Call -> IO (FunPtr Call)

foreign import ccall "wrapper"
  wrapPtrCall :: PtrCall -> IO (FunPtr PtrCall)

foreign import ccall unsafe "hs_gd_property_info_size"
  propertyInfoSize :: CInt

foreign import ccall unsafe "hs_gd_fill_property_info"
  fillPropertyInfo :: Ptr () -> CInt -> Ptr () -> Ptr () -> Word32 -> Ptr () -> Word32 -> IO ()

foreign import ccall safe "hs_gd_register_method"
  registerMethodInC ::
    FunPtr () ->
    Ptr () ->
    Ptr () ->
    Ptr () ->
    FunPtr Call ->
    FunPtr PtrCall ->
    Word8 ->
    Ptr () ->
    Word32 ->
    IO ()

-- | Runs the action with an array of @GDExtensionPropertyInfo@ for the names and
-- the types, which lives until the action returns.
withPropertyInfos :: Context -> [(String, Info)] -> (Ptr () -> IO r) -> IO r
withPropertyInfos ctx entries action =
  allocaBytes (size * max 1 (length entries)) $ \array -> go array (zip [0 ..] entries)
  where
    size = fromIntegral propertyInfoSize
    go array [] = action array
    go array ((index, (name, Info number cls (Hint hint text) usage)) : rest) = do
      namePointer <- stringName ctx name
      classPointer <- stringName ctx cls
      withArg (argString ctx text) $ \string -> do
        fillPropertyInfo (array `plusPtr` (index * size)) number namePointer classPointer hint string usage
        go array rest

-- | Registers the method with the class, given the way to find the state of an
-- instance. Yields the action which frees the callbacks, once the class is
-- unregistered.
registerMethod ::
  Context ->
  Ptr () ->
  String ->
  (Ptr () -> IO (Maybe (Ref s))) ->
  Method s ->
  IO (IO ())
registerMethod ctx classPointer cls stateOf (Method name signature function) = do
  let api = interface ctx
      label = cls ++ "." ++ name
      arguments = signatureArguments signature
      count = length arguments
      -- A result which is declared as any @Object@ may be @RefCounted@. Of a
      -- validated call of a script, the engine takes no reference for a result
      -- which is written as an object, so it would be freed under the caller.
      -- Such a result is declared and written as a Variant, which holds one.
      asVariant = case signatureResult signature of
        Just info -> infoType info == 24 && infoClass info == "Object"
        Nothing -> False
      returned
        | asVariant = Info 0 "" noHint usageNilIsVariant
        | otherwise = fromMaybe (Info 0 "" noHint 0) (signatureResult signature)

      -- Runs the action with the state, if it has been made
      onState instancePointer action = do
        found <- stateOf instancePointer
        case found of
          Just ref -> action ref
          Nothing -> fail "The state of the instance has not been made"

  call <- wrapCall $ \_userdata instancePointer given givenCount result callError -> do
    -- @GDExtensionCallError@ holds the code, the argument and what was expected.
    let report :: Int32 -> Int -> Int -> IO ()
        report code index expected = do
          poke (castPtr callError) code
          pokeByteOff callError 4 (fromIntegral index :: Int32)
          pokeByteOff callError 8 (fromIntegral expected :: Int32)
    report 0 0 0
    releasePendingValues ctx
    guarded label () $
      if fromIntegral givenCount < count
        then report 4 0 count
        else
          if fromIntegral givenCount > count
            then report 3 0 count
            else do
              let refuse index = report 2 index (fromIntegral (infoType (snd (arguments !! index))))
              values <- forM (zip [0 ..] arguments) $ \(index, (_, info)) ->
                peekElemOff given index >>= converted ctx (infoType info) >>= maybe (pure (Left index)) (pure . Right)
              case sequence values of
                Left index -> refuse index
                Right accepted -> onState instancePointer $ \ref -> runGodot ctx $ do
                  decoded <- signatureDecode signature (function ref) 0 accepted
                  case decoded of
                    Left index -> liftIO (refuse index)
                    Right run -> do
                      Returned value _ <- run
                      liftIO $ forM_ (signatureResult signature) $ \_ -> S.returnVariant ctx result value

  ptrCall <- wrapPtrCall $ \_userdata instancePointer given result -> do
    releasePendingValues ctx
    guarded label () $ do
      unless asVariant $ signatureZero signature result
      onState instancePointer $ \ref -> runGodot ctx $ do
        decoded <- signatureRead signature (function ref) 0 given
        case decoded of
          Left index -> fail ("Unexpected value of the argument " ++ fst (arguments !! index))
          Right run -> do
            Returned value write <- run
            if asVariant
              then liftIO (S.returnVariant ctx result value)
              else write result

  methodName <- stringName ctx name
  withPropertyInfos ctx (("", returned) : arguments) $ \infos ->
    registerMethodInC
      (classdbRegisterExtensionClassMethod api)
      (library ctx)
      classPointer
      methodName
      call
      ptrCall
      (fromBool (isJust (signatureResult signature)))
      infos
      (fromIntegral count)

  pure (freeHaskellFunPtr call >> freeHaskellFunPtr ptrCall)

-- | The Variant at the pointer as one of the wanted type, converted as the
-- engine converts arguments, or nothing if it cannot be.
converted :: Context -> CInt -> Ptr () -> IO (Maybe Variant)
converted ctx wanted pointer = do
  let api = interface ctx
  actual <- variantTypeOf ctx pointer
  -- Any type is wanted, or there is no object.
  if wanted == 0 || actual == wanted || (wanted == 24 && actual == 0)
    then Just <$> peekVariant ctx pointer
    else do
      possible <- toBool <$> variantCanConvertStrict api actual wanted
      if not possible
        then pure Nothing
        else allocaBytes 24 $ \result ->
          allocaBytes 12 $ \callError ->
            allocaBytes 8 $ \arguments -> do
              poke arguments pointer
              bracket
                (variantConstruct api wanted result arguments 1 callError)
                (\_ -> variantDestroy api result)
                $ \_ -> do
                  code <- peek (castPtr callError) :: IO Int32
                  if code == 0 then Just <$> peekVariant ctx result else pure Nothing

-- | Registers the property, whose getter and setter have to be registered
-- already.
registerProperty :: Context -> Ptr () -> String -> Info -> String -> String -> IO ()
registerProperty ctx classPointer name info setterName getterName = do
  setter <- stringName ctx setterName
  getter <- stringName ctx getterName
  withPropertyInfos ctx [(name, info)] $ \infos ->
    classdbRegisterExtensionClassProperty (interface ctx) (library ctx) classPointer infos setter getter

registerSignal :: Context -> Ptr () -> SignalDeclaration p -> IO ()
registerSignal ctx classPointer (SignalDeclaration name arguments) = do
  signalPointer <- stringName ctx name
  withPropertyInfos ctx arguments $ \infos ->
    classdbRegisterExtensionClassSignal
      (interface ctx)
      (library ctx)
      classPointer
      signalPointer
      infos
      (fromIntegral (length arguments))
