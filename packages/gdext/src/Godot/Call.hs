-- | Answers the calls of the engine which pass Variants, such as those of the
-- methods of extension classes and of custom callables.
module Godot.Call (answerCall, converted) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_)
import Data.Int (Int32)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (toBool)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekElemOff, poke, pokeByteOff)
import Godot.Core
import Godot.Guard
import Godot.Interface
import Godot.Member.Internal
import qualified Godot.Support as S
import Godot.ValueType.Internal
import Godot.Variant (Variant, peekVariant)

-- | Calls the function with the arguments of the signature, and writes its
-- result or why the call is refused. The action gives the function to the one
-- which it is given. The pointers are those of the arguments, of the result,
-- which is an initialized Variant, and of the @GDExtensionCallError@.
answerCall ::
  Context ->
  -- | What is called, to report its failures
  String ->
  Signature k f ->
  ((f -> IO ()) -> IO ()) ->
  Ptr (Ptr ()) ->
  Int ->
  Ptr () ->
  Ptr () ->
  IO ()
answerCall ctx label signature withFunction given givenCount result callError = do
  report 0 0 0
  releasePendingValues ctx
  guarded label () $
    if givenCount < count
      then report 4 0 count
      else
        if givenCount > count
          then report 3 0 count
          else do
            values <- forM (zip [0 ..] arguments) $ \(index, (_, info)) ->
              peekElemOff given index >>= converted ctx (infoType info) >>= maybe (pure (Left index)) (pure . Right)
            case sequence values of
              Left index -> refuse index
              Right accepted -> withFunction $ \function -> runGodot ctx $ do
                decoded <- signatureDecode signature function 0 accepted
                case decoded of
                  Left index -> liftIO (refuse index)
                  Right run -> do
                    Returned value _ released <- run
                    liftIO $ forM_ (signatureResult signature) $ \_ -> S.returnVariant ctx result value
                    released
  where
    arguments = signatureArguments signature
    count = length arguments

    -- @GDExtensionCallError@ holds the code, the argument and what was expected.
    report :: Int32 -> Int -> Int -> IO ()
    report code index expected = do
      poke (castPtr callError) code
      pokeByteOff callError 4 (fromIntegral index :: Int32)
      pokeByteOff callError 8 (fromIntegral expected :: Int32)

    refuse index = report 2 index (fromIntegral (infoType (snd (arguments !! index))))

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
