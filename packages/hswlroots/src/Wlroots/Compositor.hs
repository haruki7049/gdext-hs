{-# LANGUAGE ForeignFunctionInterface #-}

-- | The compositor global and the surfaces of the clients.
module Wlroots.Compositor
  ( Compositor,
    compositorCreate,
    subcompositorCreate,
    dataDeviceManagerCreate,

    -- * Surfaces
    Surface,
    surfaceCommit,
    surfaceMap,
    surfaceUnmap,
    surfaceDestroy,
    surfaceMapped,
    surfaceSendFrameDone,
    surfaceTextureSize,
    surfaceReadRgba,
  )
where

import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Wlroots.Render (Renderer)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_compositor@
data Compositor

-- | @struct wlr_surface@
data Surface

-- | Creates the @wl_compositor@ global. With a renderer, the buffers of the
-- surfaces are made into textures on commit.
foreign import ccall unsafe "wlr_compositor_create"
  compositorCreate :: Ptr Display -> Word32 -> Ptr Renderer -> IO (Ptr Compositor)

-- | Creates the @wl_subcompositor@ global, for the clients which use subsurfaces.
foreign import ccall unsafe "wlr_subcompositor_create"
  subcompositorCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wl_data_device_manager@ global, which many clients expect.
foreign import ccall unsafe "wlr_data_device_manager_create"
  dataDeviceManagerCreate :: Ptr Display -> IO (Ptr ())

-- | Emitted when a commit has been applied.
foreign import ccall unsafe "hswlr_surface_commit"
  surfaceCommit :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface is ready to be displayed.
foreign import ccall unsafe "hswlr_surface_map"
  surfaceMap :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface must no longer be displayed.
foreign import ccall unsafe "hswlr_surface_unmap"
  surfaceUnmap :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface is destroyed.
foreign import ccall unsafe "hswlr_surface_destroy"
  surfaceDestroy :: Ptr Surface -> IO (Ptr Signal)

foreign import ccall unsafe "hswlr_surface_mapped"
  c_surfaceMapped :: Ptr Surface -> IO CInt

surfaceMapped :: Ptr Surface -> IO Bool
surfaceMapped surface = (/= 0) <$> c_surfaceMapped surface

-- | Tells the client that it may draw the next frame.
foreign import ccall unsafe "hswlr_surface_send_frame_done"
  surfaceSendFrameDone :: Ptr Surface -> IO ()

foreign import ccall unsafe "hswlr_surface_texture_size"
  c_surfaceTextureSize :: Ptr Surface -> Ptr Word32 -> Ptr Word32 -> IO CInt

-- | The size in pixels of the committed buffer, if there is one.
surfaceTextureSize :: Ptr Surface -> IO (Maybe (Int, Int))
surfaceTextureSize surface =
  alloca $ \width -> alloca $ \height -> do
    found <- c_surfaceTextureSize surface width height
    if found == 0
      then pure Nothing
      else do
        w <- peek width
        h <- peek height
        pure (Just (fromIntegral w, fromIntegral h))

foreign import ccall unsafe "hswlr_surface_read_rgba"
  c_surfaceReadRgba :: Ptr Surface -> Ptr Word8 -> Word32 -> IO CInt

-- | Copies the pixels of the committed buffer as the bytes R, G, B, A, row after
-- row, with the given stride in bytes. The memory has to hold the height of
-- 'surfaceTextureSize' rows.
surfaceReadRgba :: Ptr Surface -> Ptr Word8 -> Int -> IO Bool
surfaceReadRgba surface destination stride =
  (/= 0) <$> c_surfaceReadRgba surface destination (fromIntegral stride)
