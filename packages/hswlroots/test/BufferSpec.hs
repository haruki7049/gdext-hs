module BufferSpec (spec) where

import Control.Monad (forM_)
import Data.Bits (shiftR, (.&.))
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, plusPtr)
import Test.Hspec
import Wlroots.Buffer

foreign import ccall unsafe "test_buffer_create"
  testBufferCreate :: Int -> Int -> Word32 -> IO (Ptr Buffer)

foreign import ccall unsafe "test_buffer_set"
  testBufferSet :: Ptr Buffer -> Int -> Int -> Word32 -> IO ()

foreign import ccall unsafe "test_buffer_free"
  testBufferFree :: Ptr Buffer -> IO ()

foreign import ccall unsafe "test_buffer_destroyed_count"
  testBufferDestroyedCount :: IO Int

-- | The FourCC codes of the formats
argb8888, xrgb8888 :: Word32
argb8888 = 0x34325241
xrgb8888 = 0x34325258

-- | A pixel whose four bytes are all the same, and tell where it is.
pixelAt :: Int -> Int -> Word32
pixelAt x y = (0x40 + fromIntegral (y * 16 + x)) * 0x01010101

-- | The bytes of a pixel in little-endian order: B, G, R, A.
bytesOf :: Word32 -> [Word8]
bytesOf pixel = [fromIntegral ((pixel `shiftR` shift) .&. 0xff) | shift <- [0, 8, 16, 24]]

-- | A buffer of 4 by 3 pixels, with the pixel at every place.
withBuffer :: Word32 -> (Int -> Int -> Word32) -> (Ptr Buffer -> IO a) -> IO a
withBuffer format pixel action = do
  buffer <- testBufferCreate 4 3 format
  forM_ [0 .. 2] $ \y -> forM_ [0 .. 3] $ \x -> testBufferSet buffer x y (pixel x y)
  result <- action buffer
  testBufferFree buffer
  pure result

-- | Copies the box into a destination of zeros, with rows of 20 bytes, and
-- tells whether it worked and what the rows hold afterwards.
copyBox :: Ptr Buffer -> Box -> IO (Bool, [[Word8]])
copyBox buffer box =
  allocaArray (stride * 3) $ \destination -> do
    pokeArray destination (replicate (stride * 3) 0)
    copied <- bufferCopyBgra buffer destination stride box
    rows <- mapM (\index -> peekArray stride (destination `plusPtr` (index * stride))) [0 .. 2]
    pure (copied, rows)
  where
    stride = 20

-- | A row of 20 bytes: the pixels, then the padding of 4 bytes.
row :: [Word32] -> [Word8]
row pixels = concatMap bytesOf pixels ++ replicate 4 0

spec :: Spec
spec = describe "Wlroots.Buffer" $ do
  it "has nothing to say about a buffer which is not a DMA-BUF" $
    withBuffer argb8888 pixelAt $ \buffer ->
      bufferDmabuf buffer `shouldReturn` Nothing

  it "keeps a locked buffer alive until it is unlocked" $ do
    destroyedBefore <- testBufferDestroyedCount
    buffer <- testBufferCreate 4 3 argb8888
    bufferLock buffer
    -- The producer lets go of it, but the lock holds it
    testBufferFree buffer
    testBufferDestroyedCount `shouldReturn` destroyedBefore
    bufferUnlock buffer
    testBufferDestroyedCount `shouldReturn` (destroyedBefore + 1)

  it "tells the size of a buffer" $
    withBuffer argb8888 pixelAt $ \buffer ->
      bufferSize buffer `shouldReturn` (4, 3)

  it "copies every byte of an ARGB8888 buffer, and leaves the padding alone" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 0 0 4 3)
      result `shouldBe` (True, [row [pixelAt x y | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "makes the pixels of an XRGB8888 buffer opaque" $
    withBuffer xrgb8888 (\x y -> pixelAt x y .&. 0x00ffffff) $ \buffer -> do
      result <- copyBox buffer (Box 0 0 4 3)
      result
        `shouldBe` (True, [row [pixelAt x y .&. 0x00ffffff + 0xff000000 | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "copies only the box, to the same place" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 1 1 2 1)
      result
        `shouldBe` ( True,
                     [ row [0, 0, 0, 0],
                       row [0, pixelAt 1 1, pixelAt 2 1, 0],
                       row [0, 0, 0, 0]
                     ]
                   )

  it "clips a box which reaches out of the buffer" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 2 1 10 10)
      result
        `shouldBe` ( True,
                     [ row [0, 0, 0, 0],
                       row [0, 0, pixelAt 2 1, pixelAt 3 1],
                       row [0, 0, pixelAt 2 2, pixelAt 3 2]
                     ]
                   )

  it "refuses a format it does not know" $
    withBuffer 0x12345678 (\_ _ -> 0) $ \buffer -> do
      (copied, _) <- copyBox buffer (Box 0 0 4 3)
      copied `shouldBe` False
