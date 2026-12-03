{-# LANGUAGE TupleSections #-}

-- | Shows the pixels of a window to Godot without making any object of the engine
-- for a frame.
--
-- A window has a ring of images which live in memory the CPU can write. A commit
-- of the client is copied into the next image, and that image becomes the texture
-- of the window. Only the box which the client has damaged is copied, so a window
-- of which a corner changes costs a corner. The images are shared with Godot as
-- they are: Godot never copies them, and Haskell never allocates anything of
-- the size of a frame.
module Compositor.Present
  ( -- * The frames
    Presenter,
    newPresenter,
    advanceFrame,
    drainGraveyard,

    -- * The images of a window
    Ring,
    ringSize,
    newRing,
    destroyRing,
    addDamage,
    writeRing,

    -- * DMA-BUFs
    Imported (..),
    importBuffer,
    freeImported,
    unlockLater,
  )
where

import Compositor.Vulkan
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (partition)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr)
import Godot.Classes.R
  ( renderingDeviceFreeRid,
    renderingDeviceTextureCreateFromExtension,
  )
import Godot.Core (GodotM, Object, RID (..))
import System.IO (hPutStrLn, stderr)
import Wlroots.Buffer
  ( Box (..),
    Buffer,
    Dmabuf (..),
    Plane (..),
    bufferUnlock,
  )

-- | What is needed to hand images to Godot.
data Presenter = Presenter
  { -- | The @RenderingDevice@ of Godot
    device :: Object,
    frame :: IORef Int,
    -- | Things to free, with the frame from which they may be freed
    graveyard :: IORef [(Int, GodotM ())]
  }

newPresenter :: Object -> IO Presenter
newPresenter rd = Presenter rd <$> newIORef 0 <*> newIORef []

-- | The frames which Godot may still be drawing with an image, after it has been
-- given up. Godot keeps two frames in flight, and frees its own textures with a
-- delay as well. Freeing an image which the GPU still uses can crash, so this is
-- generous.
imageFrames :: Int
imageFrames = 8

-- | The frames after which the GPU is done with a buffer which a newer one has
-- replaced: Godot keeps two frames in flight, and the buffer was last read by the
-- frame before the one which switched. A client has only a few buffers, so
-- holding one longer than needed slows the client down: with three buffers and a
-- hold of eight frames, a client could draw at one third of the rate of Godot.
bufferFrames :: Int
bufferFrames = 2

-- | Call it once per frame: frees what has been given up long enough ago.
advanceFrame :: Presenter -> GodotM ()
advanceFrame presenter = do
  due <- liftIO $ do
    now <- atomicModifyIORef' (frame presenter) (\n -> (n + 1, n + 1))
    atomicModifyIORef' (graveyard presenter) $ \entries ->
      let (ready, later) = partition ((<= now) . fst) entries in (later, map snd ready)
  sequence_ due

-- | Runs the action after the given number of frames.
bury :: Presenter -> Int -> GodotM () -> IO ()
bury presenter frames action = do
  now <- readIORef (frame presenter)
  modifyIORef' (graveyard presenter) ((now + frames, action) :)

-- | Frees everything which was given up, whatever the frame. Waits for the GPU
-- first.
drainGraveyard :: Presenter -> GodotM ()
drainGraveyard presenter = do
  entries <- liftIO $ do
    waitIdle
    atomicModifyIORef' (graveyard presenter) ([],)
  mapM_ snd entries

-- Rings -----------------------------------------------------------------------

-- | An image, and the texture which Godot has made of it.
data Slot = Slot
  { slotImage :: Image,
    slotTexture :: RID
  }

-- | What an image lacks to show the latest frame of the client.
data Pending = Clean | Dirty Box

data Ring = Ring
  { ringWidth :: Int,
    ringHeight :: Int,
    ringSlots :: [Slot],
    -- | The slot which is written next
    ringNext :: IORef Int,
    ringPending :: IORef [Pending]
  }

-- | The width and the height in pixels of the images.
ringSize :: Ring -> (Int, Int)
ringSize ring = (ringWidth ring, ringHeight ring)

-- | The number of images. A window is written once per frame, so the image which
-- is written was shown three frames ago, and Godot, which keeps two frames in
-- flight, is done with it. Two images would not do: the one before the shown one
-- may still be read.
ringLength :: Int
ringLength = 3

-- | A texture of Godot made of the image, which it samples. The numbers are
-- @TEXTURE_TYPE_2D@, @DATA_FORMAT_B8G8R8A8_UNORM@, @TEXTURE_SAMPLES_1@, and
-- @TEXTURE_USAGE_SAMPLING_BIT@ with @TEXTURE_USAGE_CAN_COPY_FROM_BIT@.
makeTexture :: Presenter -> Image -> Int -> GodotM (Maybe RID)
makeTexture presenter image height = do
  rid <-
    renderingDeviceTextureCreateFromExtension
      (device presenter)
      1
      43
      0
      129
      (fromIntegral (imageHandle image))
      (fromIntegral (imageWidth image))
      (fromIntegral height)
      1
      1
      1
  pure (if rid == RID 0 then Nothing else Just rid)

makeSlot :: Presenter -> Int -> Int -> GodotM (Maybe Slot)
makeSlot presenter width height = do
  made <- liftIO (newHostImage width height)
  case made of
    Left code -> liftIO $ do
      complain ("an image of " ++ show width ++ "x" ++ show height ++ " could not be made (code " ++ show code ++ ")")
      pure Nothing
    Right image -> do
      texture <- makeTexture presenter image height
      case texture of
        Nothing -> liftIO $ do
          complain "Godot would not make a texture of an image"
          destroyImage image
          pure Nothing
        Just rid -> pure (Just (Slot image rid))

complain :: String -> IO ()
complain reason = hPutStrLn stderr ("[gdcompositor] " ++ reason)

-- | The images for a window of the given size, all of them lacking everything.
-- Nothing if there is not memory for them.
newRing :: Presenter -> Int -> Int -> GodotM (Maybe Ring)
newRing presenter width height = go ringLength []
  where
    go 0 slots = do
      next <- liftIO (newIORef 0)
      pending <- liftIO (newIORef (replicate ringLength (Dirty (Box 0 0 width height))))
      pure (Just (Ring width height (reverse slots) next pending))
    go n slots = do
      made <- makeSlot presenter width height
      case made of
        Just slot -> go (n - 1 :: Int) (slot : slots)
        Nothing -> do
          liftIO (forM_ slots (giveUp presenter))
          pure Nothing

giveUp :: Presenter -> Slot -> IO ()
giveUp presenter slot = do
  freeTexture presenter (slotTexture slot)
  bury presenter imageFrames (liftIO (destroyImage (slotImage slot)))

-- | Gives the images up. Godot may be drawing with them for a few frames more.
destroyRing :: Presenter -> Ring -> IO ()
destroyRing presenter ring = forM_ (ringSlots ring) (giveUp presenter)

-- | The box which holds both.
union :: Box -> Box -> Box
union (Box x1 y1 w1 h1) (Box x2 y2 w2 h2) = Box left top (right - left) (bottom - top)
  where
    left = min x1 x2
    top = min y1 y2
    right = max (x1 + w1) (x2 + w2)
    bottom = max (y1 + h1) (y2 + h2)

-- | Notes that the client has changed the box. Every image lacks it now.
addDamage :: Ring -> Box -> IO ()
addDamage ring box = modifyIORef' (ringPending ring) (map add)
  where
    add Clean = Dirty box
    add (Dirty old) = Dirty (old `union` box)

-- | Brings the next image up to date, given how to copy a box of the latest frame
-- (to a destination with a stride in bytes), and returns its texture to show.
-- Nothing if the frame has changed nothing, or the copy failed.
writeRing :: Ring -> (Ptr Word8 -> Int -> Box -> IO Bool) -> IO (Maybe RID)
writeRing ring copy = do
  index <- readIORef (ringNext ring)
  pending <- readIORef (ringPending ring)
  case pending !! index of
    Clean -> pure Nothing
    Dirty box -> do
      let slot = ringSlots ring !! index
          image = slotImage slot
      copied <- copy (imagePixels image) (imagePitch image) box
      if not copied
        then pure Nothing
        else do
          writeIORef (ringPending ring) (zipWith (\i p -> if i == index then Clean else p) [0 ..] pending)
          writeIORef (ringNext ring) ((index + 1) `mod` ringLength)
          pure (Just (slotTexture slot))

-- DMA-BUFs --------------------------------------------------------------------

-- | A DMA-BUF of a client which has been made an image of the GPU. Nothing is
-- copied: the client and Godot use the same memory.
data Imported = Imported
  { importedImage :: Image,
    -- | The texture of Godot made of the image
    importedTexture :: RID,
    -- | Whether the format has no alpha, so that the unused byte must be ignored
    importedOpaque :: Bool
  }

-- | The FourCC codes of ARGB8888 and XRGB8888
argb8888, xrgb8888 :: Word32
argb8888 = 0x34325241
xrgb8888 = 0x34325258

-- | Imports the DMA-BUF. Only the linear layout in one plane is shown, which is
-- what the compositor offers to the clients. For a format without alpha the
-- caller has to show the image opaque, whatever its unused byte holds.
importBuffer :: Presenter -> Dmabuf -> GodotM (Either String Imported)
importBuffer presenter attributes =
  case dmabufPlanes attributes of
    [Plane fd offset stride]
      | dmabufModifier attributes == 0 && dmabufFormat attributes `elem` [argb8888, xrgb8888] -> do
          imported <- liftIO (importDmabuf fd (dmabufWidth attributes) (dmabufHeight attributes) stride offset)
          case imported of
            Left code -> pure (Left ("the DMA-BUF could not be imported (code " ++ show code ++ ")"))
            Right image -> do
              texture <- makeTexture presenter image (dmabufHeight attributes)
              case texture of
                Nothing -> do
                  liftIO (destroyImage image)
                  pure (Left "Godot would not make a texture of the DMA-BUF")
                Just rid -> pure (Right (Imported image rid (dmabufFormat attributes == xrgb8888)))
    _ -> pure (Left "only linear DMA-BUFs of one plane are shown")

-- | Gives the image up. Godot may be drawing with it for a few frames more.
freeImported :: Presenter -> Imported -> IO ()
freeImported presenter imported = do
  freeTexture presenter (importedTexture imported)
  bury presenter imageFrames (liftIO (destroyImage (importedImage imported)))

-- | Lets go of the lock on a buffer once the frames which may still read it are
-- over.
unlockLater :: Presenter -> Ptr Buffer -> IO ()
unlockLater presenter buffer = bury presenter bufferFrames (liftIO (bufferUnlock buffer))

-- | Frees a texture of Godot after the frames which may still use it. Godot makes
-- views of a texture of its own accord, and frees them when the texture which
-- stands for it is changed; freeing the texture first would free the views too,
-- and Godot would then free them a second time, with an error.
freeTexture :: Presenter -> RID -> IO ()
freeTexture presenter rid =
  bury presenter textureFrames (renderingDeviceFreeRid (device presenter) rid)

-- | The frames to wait before a texture is freed, which is enough for Godot to have
-- let go of it.
textureFrames :: Int
textureFrames = 3
