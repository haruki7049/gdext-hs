{-# LANGUAGE ForeignFunctionInterface #-}

-- | The renderer of wlroots. A compositor which never draws on an output only
-- needs one to make textures out of the buffers of its clients.
module Wlroots.Render
  ( Renderer,
    pixmanRendererCreate,
    rendererInitWlDisplay,
    rendererDestroy,
  )
where

import Foreign.C.Types (CBool (..))
import Foreign.Ptr (Ptr)
import Wlroots.Wayland (Display)

-- | @struct wlr_renderer@
data Renderer

-- | A renderer which draws with the CPU, so that no GPU is needed.
foreign import ccall unsafe "hswlr_pixman_renderer_create"
  pixmanRendererCreate :: IO (Ptr Renderer)

foreign import ccall unsafe "wlr_renderer_init_wl_display"
  c_rendererInitWlDisplay :: Ptr Renderer -> Ptr Display -> IO CBool

-- | Makes the globals which the renderer supports, such as @wl_shm@, available
-- to the clients of the display.
rendererInitWlDisplay :: Ptr Renderer -> Ptr Display -> IO Bool
rendererInitWlDisplay renderer display = (/= 0) <$> c_rendererInitWlDisplay renderer display

-- | Destroy it after the display.
foreign import ccall safe "wlr_renderer_destroy"
  rendererDestroy :: Ptr Renderer -> IO ()
