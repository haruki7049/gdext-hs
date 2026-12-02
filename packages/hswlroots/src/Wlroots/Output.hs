{-# LANGUAGE ForeignFunctionInterface #-}

-- | Outputs, which give the clients a @wl_output@. Many clients refuse to start
-- without one, because they want to know how large the screen is. Nothing is
-- drawn on an output here: a compositor which shows its windows in something else,
-- such as a game, only reports the size of that.
module Wlroots.Output
  ( Backend,
    headlessBackendCreate,
    backendStart,
    backendDestroy,
    Output,
    outputCreate,
    outputResize,
  )
where

import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
import Wlroots.Wayland (Display)

-- | @struct wlr_backend@, which makes the outputs. The headless one has none of
-- its own.
data Backend

-- | @struct wlr_output@
data Output

foreign import ccall unsafe "hswlr_headless_backend_create"
  headlessBackendCreate :: Ptr Display -> IO (Ptr Backend)

foreign import ccall unsafe "wlr_backend_start"
  c_backendStart :: Ptr Backend -> IO CBool

backendStart :: Ptr Backend -> IO Bool
backendStart backend = (/= 0) <$> c_backendStart backend

-- | Destroys the backend and its outputs. Do it before destroying the display.
foreign import ccall safe "wlr_backend_destroy"
  backendDestroy :: Ptr Backend -> IO ()

foreign import ccall unsafe "hswlr_output_create"
  c_outputCreate :: Ptr Backend -> Ptr Display -> CInt -> CInt -> IO (Ptr Output)

-- | Makes an output of the given size, in pixels, which the clients see as a
-- @wl_output@. Nothing if it cannot be made.
outputCreate :: Ptr Backend -> Ptr Display -> Int -> Int -> IO (Maybe (Ptr Output))
outputCreate backend display width height = do
  output <- c_outputCreate backend display (fromIntegral width) (fromIntegral height)
  pure (if output == nullPtr then Nothing else Just output)

foreign import ccall unsafe "hswlr_output_resize"
  c_outputResize :: Ptr Output -> CInt -> CInt -> IO CInt

-- | Tells the clients that the output has another size.
outputResize :: Ptr Output -> Int -> Int -> IO Bool
outputResize output width height =
  (/= 0) <$> c_outputResize output (fromIntegral width) (fromIntegral height)
