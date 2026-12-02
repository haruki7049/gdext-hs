-- | Fills a @PackedByteArray@ with many bytes at once.
--
-- The functions which the bindings generate move one byte per call, which is far
-- too slow for the pixels of a window. So this module writes to the memory of the
-- elements directly. That relies on the layout of the array in Godot 4.5: the
-- second word of the @PackedByteArray@ points to its elements. 'checkLayout'
-- tests the assumption, so that another version of Godot fails loudly instead of
-- writing somewhere else.
module Compositor.Pixels
  ( newByteArray,
    checkLayout,
  )
where

import Control.Monad (forM, unless)
import Data.Word (Word8)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, pokeByteOff)
import Godot.Builtin.P (packedByteArrayGetIndexed, packedByteArrayNew, packedByteArrayResize)
import Godot.Core (Context, Opaque (..), PackedByteArray)
import Godot.Handle (withHandle)

-- | A new array of the given size. The action fills it, given the pointer to the
-- first element, before anything else refers to the array.
newByteArray :: Context -> Int -> (Ptr Word8 -> IO a) -> IO (PackedByteArray, a)
newByteArray ctx size fill = do
  array <- packedByteArrayNew ctx
  failure <- packedByteArrayResize ctx array (fromIntegral size)
  unless (failure == 0) $ ioError (userError "PackedByteArray.resize failed")
  result <- withHandle (opaqueHandle array) $ \handle -> do
    elements <- peek (castPtr handle `plusPtr` 8 :: Ptr (Ptr Word8))
    fill elements
  pure (array, result)

-- | Writes a pattern through 'newByteArray' and reads it back through the engine.
checkLayout :: Context -> IO ()
checkLayout ctx = do
  let expected = [7, 11, 13, 17, 19, 23, 29, 31] :: [Word8]
  (array, ()) <- newByteArray ctx (length expected) $ \elements ->
    mapM_ (uncurry (pokeByteOff elements)) (zip [0 ..] expected)
  seen <- forM [0 .. length expected - 1] $ \index ->
    packedByteArrayGetIndexed ctx array (fromIntegral index)
  unless (map fromIntegral seen == expected) $
    ioError
      ( userError
          ( "The layout of PackedByteArray is not the expected one (wrote "
              ++ show expected
              ++ ", the engine reads "
              ++ show seen
              ++ ")"
          )
      )
