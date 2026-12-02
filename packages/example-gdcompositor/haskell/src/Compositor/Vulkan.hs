{-# LANGUAGE ForeignFunctionInterface #-}

-- | The Vulkan images which the compositor makes on the device of Godot. They
-- are in memory the CPU can reach, and Godot samples them as textures.
module Compositor.Vulkan
  ( initVulkan,
    renderNode,
    waitIdle,
    Image (..),
    newHostImage,
    importDmabuf,
    destroyImage,
    probeDmabuf,
  )
where

import Data.Word (Word32, Word64, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

-- | An image, with the memory behind it.
data Image = Image
  { imageHandle :: Word64,
    imageMemory :: Word64,
    -- | The first pixel, for an image which the CPU writes
    imagePixels :: Ptr Word8,
    -- | Bytes from one row to the next
    imagePitch :: Int,
    -- | The width of the image in pixels, which may exceed the width of what it
    -- shows
    imageWidth :: Int
  }

foreign import ccall unsafe "gdvk_init"
  c_init :: Ptr () -> Ptr () -> Ptr () -> IO CInt

-- | Takes over the device of Godot, given the handles of its instance, physical
-- device and device. Returns the reason if it fails.
initVulkan :: Ptr () -> Ptr () -> Ptr () -> IO (Maybe Int)
initVulkan instance_ physical device = do
  code <- c_init instance_ physical device
  pure (if code == 0 then Nothing else Just (fromIntegral code))

-- | The number of the DRM device which the GPU is on, 0 if it is not on one.
foreign import ccall unsafe "gdvk_render_node"
  renderNode :: IO Word64

-- | Waits for the GPU to finish what it has been given.
foreign import ccall safe "gdvk_wait_idle"
  waitIdle :: IO ()

foreign import ccall unsafe "gdvk_host_image"
  c_hostImage :: Word32 -> Word32 -> Ptr Word64 -> Ptr Word64 -> Ptr (Ptr Word8) -> Ptr Word32 -> IO CInt

-- | An image of the given size, with the memory mapped for good. Left is the
-- reason it could not be made.
newHostImage :: Int -> Int -> IO (Either Int Image)
newHostImage width height =
  alloca $ \image -> alloca $ \memory -> alloca $ \pixels -> alloca $ \pitch -> do
    code <- c_hostImage (fromIntegral width) (fromIntegral height) image memory pixels pitch
    if code /= 0
      then pure (Left (fromIntegral code))
      else do
        i <- peek image
        m <- peek memory
        p <- peek pixels
        r <- peek pitch
        pure (Right (Image i m p (fromIntegral r) width))

foreign import ccall unsafe "gdvk_import_dmabuf"
  c_importDmabuf :: CInt -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word32 -> IO CInt

-- | Imports a DMA-BUF of the linear layout, given its file descriptor, the size,
-- the stride in bytes and the offset. The descriptor is duplicated.
importDmabuf :: Int -> Int -> Int -> Int -> Int -> IO (Either Int Image)
importDmabuf fd width height stride offset =
  alloca $ \image -> alloca $ \memory -> alloca $ \allocated -> do
    code <-
      c_importDmabuf
        (fromIntegral fd)
        (fromIntegral width)
        (fromIntegral height)
        (fromIntegral stride)
        (fromIntegral offset)
        image
        memory
        allocated
    if code /= 0
      then pure (Left (fromIntegral code))
      else do
        i <- peek image
        m <- peek memory
        a <- peek allocated
        pure (Right (Image i m nullPtr stride (fromIntegral a)))

foreign import ccall unsafe "gdvk_destroy"
  c_destroy :: Word64 -> Word64 -> IO ()

-- | Frees the image. The GPU must be done with it.
destroyImage :: Image -> IO ()
destroyImage image = c_destroy (imageHandle image) (imageMemory image)

foreign import ccall unsafe "gdvk_probe_dmabuf"
  c_probeDmabuf :: IO CInt

-- | Whether this GPU takes a DMA-BUF as an image: a buffer is exported on the
-- device of Godot and imported again. Left is the reason if it does not.
probeDmabuf :: IO (Either Int ())
probeDmabuf = do
  code <- c_probeDmabuf
  pure (if code == 0 then Right () else Left (fromIntegral code))
