{-# LANGUAGE ForeignFunctionInterface #-}

-- | The buffers of the clients, for a compositor which has no renderer. The
-- program reads the pixels of a shared memory buffer itself, or takes the file
-- descriptor of a DMA-BUF to import it into the memory of its GPU.
module Wlroots.Buffer
  ( -- * Buffers
    Buffer,
    surfaceBuffer,
    bufferLock,
    bufferUnlock,
    bufferSize,
    bufferDestroy,

    -- * Shared memory
    Shm,
    shmCreate,
    Box (..),
    surfaceDamage,
    surfaceOpaque,
    bufferCopyBgra,

    -- * DMA-BUF
    LinuxDmabuf,
    linuxDmabufCreate,
    Dmabuf (..),
    Plane (..),
    bufferDmabuf,
    dmabufReady,
    dmabufCopyBgra,
  )
where

import Control.Monad (void)
import Data.Int (Int64)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_buffer@
data Buffer

-- | @struct wlr_shm@
data Shm

-- | @struct wlr_linux_dmabuf_v1@
data LinuxDmabuf

-- | A box of pixels: the position, then the width and the height.
data Box = Box
  { boxX :: Int,
    boxY :: Int,
    boxWidth :: Int,
    boxHeight :: Int
  }
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_surface_buffer"
  c_surfaceBuffer :: Ptr Surface -> IO (Ptr Buffer)

-- | The buffer which the surface shows, if there is one. wlroots lets go of it
-- as soon as the listeners of the commit have run, so it can only be used inside
-- of them, unless it is locked with 'bufferLock'.
surfaceBuffer :: Ptr Surface -> IO (Maybe (Ptr Buffer))
surfaceBuffer surface = do
  buffer <- c_surfaceBuffer surface
  pure (if buffer == nullPtr then Nothing else Just buffer)

foreign import ccall unsafe "wlr_buffer_lock"
  c_bufferLock :: Ptr Buffer -> IO (Ptr Buffer)

-- | Keeps the buffer alive, and unreleased to the client, until it is unlocked.
bufferLock :: Ptr Buffer -> IO ()
bufferLock buffer = void (c_bufferLock buffer)

-- | Lets go of a lock. The buffer is released once nothing holds it.
foreign import ccall unsafe "wlr_buffer_unlock"
  bufferUnlock :: Ptr Buffer -> IO ()

foreign import ccall unsafe "hswlr_buffer_size"
  c_bufferSize :: Ptr Buffer -> Ptr CInt -> Ptr CInt -> IO ()

-- | The width and the height in pixels.
bufferSize :: Ptr Buffer -> IO (Int, Int)
bufferSize buffer =
  alloca $ \width -> alloca $ \height -> do
    c_bufferSize buffer width height
    w <- fromIntegral <$> peek width
    h <- fromIntegral <$> peek height
    pure (w, h)

-- | Emitted when the buffer is destroyed.
foreign import ccall unsafe "hswlr_buffer_destroy"
  bufferDestroy :: Ptr Buffer -> IO (Ptr Signal)

-- | Creates the @wl_shm@ global, which offers ARGB8888 and XRGB8888.
foreign import ccall unsafe "hswlr_shm_create"
  shmCreate :: Ptr Display -> IO (Ptr Shm)

foreign import ccall unsafe "hswlr_surface_damage"
  c_surfaceDamage :: Ptr Surface -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

-- | The box around what the last commit has damaged, in pixels of the buffer.
-- Nothing if it has damaged nothing. A commit which changes the size of the
-- buffer damages all of it.
surfaceDamage :: Ptr Surface -> IO (Maybe Box)
surfaceDamage surface =
  alloca $ \x -> alloca $ \y -> alloca $ \width -> alloca $ \height -> do
    found <- c_surfaceDamage surface x y width height
    if found == 0
      then pure Nothing
      else do
        values <- mapM (fmap fromIntegral . peek) [x, y, width, height]
        case values of
          [bx, by, bw, bh] -> pure (Just (Box bx by bw bh))
          _ -> pure Nothing

foreign import ccall unsafe "hswlr_surface_opaque"
  c_surfaceOpaque :: Ptr Surface -> IO CInt

-- | Whether every pixel of the surface is opaque, so that it hides what is
-- behind it.
surfaceOpaque :: Ptr Surface -> IO Bool
surfaceOpaque surface = (/= 0) <$> c_surfaceOpaque surface

foreign import ccall unsafe "hswlr_buffer_copy_bgra"
  c_bufferCopyBgra :: Ptr Buffer -> Ptr Word8 -> Word32 -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | Copies the box of the pixels of a shared memory buffer to the same place in
-- the destination, as the bytes B, G, R, A of every pixel. The destination
-- holds rows of the given stride in bytes. A buffer without alpha comes out
-- opaque. Returns False if the buffer cannot be read, for instance because it
-- is not in shared memory.
bufferCopyBgra :: Ptr Buffer -> Ptr Word8 -> Int -> Box -> IO Bool
bufferCopyBgra buffer destination stride (Box x y width height) =
  (/= 0)
    <$> c_bufferCopyBgra
      buffer
      destination
      (fromIntegral stride)
      (fromIntegral x)
      (fromIntegral y)
      (fromIntegral width)
      (fromIntegral height)

foreign import ccall unsafe "hswlr_linux_dmabuf_create"
  c_linuxDmabufCreate :: Ptr Display -> Word64 -> IO (Ptr LinuxDmabuf)

-- | Creates the @linux-dmabuf-v1@ global. It offers ARGB8888 and XRGB8888 in the
-- linear layout, to be allocated on the DRM device with the given number (the
-- @dev_t@ of its render node).
linuxDmabufCreate :: Ptr Display -> Word64 -> IO (Ptr LinuxDmabuf)
linuxDmabufCreate = c_linuxDmabufCreate

-- | One plane of a DMA-BUF.
data Plane = Plane
  { planeFd :: Int,
    planeOffset :: Int,
    planeStride :: Int
  }
  deriving (Eq, Show)

-- | The attributes of a DMA-BUF buffer.
data Dmabuf = Dmabuf
  { dmabufWidth :: Int,
    dmabufHeight :: Int,
    -- | The FourCC code of the format
    dmabufFormat :: Word32,
    dmabufModifier :: Word64,
    dmabufPlanes :: [Plane]
  }
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_buffer_dmabuf"
  c_bufferDmabuf :: Ptr Buffer -> Ptr Int64 -> IO CInt

-- | The attributes of the buffer, if it is a DMA-BUF. The file descriptors
-- belong to the buffer: duplicate one to keep it, since it is closed when the
-- buffer is destroyed.
bufferDmabuf :: Ptr Buffer -> IO (Maybe Dmabuf)
bufferDmabuf buffer =
  allocaArray 17 $ \out -> do
    found <- c_bufferDmabuf buffer out
    if found == 0
      then pure Nothing
      else do
        values <- peekArray 17 out
        pure $ case values of
          width : height : format : modifier : count : planes ->
            Just
              Dmabuf
                { dmabufWidth = fromIntegral width,
                  dmabufHeight = fromIntegral height,
                  dmabufFormat = fromIntegral format,
                  dmabufModifier = fromIntegral modifier,
                  dmabufPlanes = take (fromIntegral count) (triples planes)
                }
          _ -> Nothing
  where
    triples (fd : offset : stride : rest) =
      Plane (fromIntegral fd) (fromIntegral offset) (fromIntegral stride) : triples rest
    triples _ = []

foreign import ccall unsafe "hswlr_dmabuf_ready"
  c_dmabufReady :: CInt -> IO CInt

-- | Whether whoever draws on the DMA-BUF has finished, so that its contents are
-- the frame the client meant to show. A client which draws with a GPU commits
-- before the GPU is done, and the kernel keeps the fence of the drawing with the
-- buffer. A buffer which cannot say, as on a kernel without that, counts as done.
dmabufReady :: Dmabuf -> IO Bool
dmabufReady attributes = case dmabufPlanes attributes of
  Plane fd _ _ : _ -> (/= 0) <$> c_dmabufReady (fromIntegral fd)
  [] -> pure True

foreign import ccall safe "hswlr_dmabuf_copy_bgra"
  c_dmabufCopyBgra ::
    CInt -> Word32 -> Word32 -> Word32 -> CInt -> CInt -> Ptr Word8 -> Word32 -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | Copies the box of the pixels of a linear DMA-BUF to the same place in the
-- destination, like 'bufferCopyBgra' does for shared memory. It maps the buffer, so
-- it works on any GPU whose memory the CPU can reach, and the access waits for
-- whoever is still drawing on it. Returns False if the buffer cannot be mapped or
-- has a format which is not ARGB8888 or XRGB8888.
dmabufCopyBgra :: Dmabuf -> Ptr Word8 -> Int -> Box -> IO Bool
dmabufCopyBgra attributes destination stride (Box x y width height) =
  case dmabufPlanes attributes of
    [Plane fd offset rowBytes] ->
      (/= 0)
        <$> c_dmabufCopyBgra
          (fromIntegral fd)
          (dmabufFormat attributes)
          (fromIntegral offset)
          (fromIntegral rowBytes)
          (fromIntegral (dmabufWidth attributes))
          (fromIntegral (dmabufHeight attributes))
          destination
          (fromIntegral stride)
          (fromIntegral x)
          (fromIntegral y)
          (fromIntegral width)
          (fromIntegral height)
    _ -> pure False
