{-# LANGUAGE ForeignFunctionInterface #-}

-- | The @xdg_shell@ protocol, through which clients get their windows.
module Wlroots.XdgShell
  ( XdgShell,
    xdgShellCreate,
    xdgShellNewToplevel,

    -- * Toplevels
    Toplevel,
    toplevelSurface,
    toplevelDestroy,
    toplevelSetTitle,
    toplevelTitle,
    toplevelInitialCommit,
    toplevelSetSize,
    toplevelSetActivated,
    toplevelSendClose,
  )
where

import Control.Monad (void)
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_xdg_shell@
data XdgShell

-- | @struct wlr_xdg_toplevel@
data Toplevel

foreign import ccall unsafe "wlr_xdg_shell_create"
  xdgShellCreate :: Ptr Display -> Word32 -> IO (Ptr XdgShell)

-- | Emitted with a 'Toplevel' when a client creates a window.
foreign import ccall unsafe "hswlr_xdg_shell_new_toplevel"
  xdgShellNewToplevel :: Ptr XdgShell -> IO (Ptr Signal)

foreign import ccall unsafe "hswlr_xdg_toplevel_surface"
  toplevelSurface :: Ptr Toplevel -> IO (Ptr Surface)

-- | Emitted when the window is destroyed. Remove every listener on it, and on its
-- surface, by then.
foreign import ccall unsafe "hswlr_xdg_toplevel_destroy"
  toplevelDestroy :: Ptr Toplevel -> IO (Ptr Signal)

-- | Emitted when the client sets the title.
foreign import ccall unsafe "hswlr_xdg_toplevel_set_title"
  toplevelSetTitle :: Ptr Toplevel -> IO (Ptr Signal)

foreign import ccall unsafe "hswlr_xdg_toplevel_title"
  c_toplevelTitle :: Ptr Toplevel -> IO CString

toplevelTitle :: Ptr Toplevel -> IO (Maybe String)
toplevelTitle toplevel = do
  title <- c_toplevelTitle toplevel
  if title == nullPtr then pure Nothing else Just <$> peekCString title

foreign import ccall unsafe "hswlr_xdg_toplevel_initial_commit"
  c_toplevelInitialCommit :: Ptr Toplevel -> IO CInt

-- | Whether the commit being handled is the first one of the window, which the
-- compositor has to answer with 'toplevelSetSize'.
toplevelInitialCommit :: Ptr Toplevel -> IO Bool
toplevelInitialCommit toplevel = (/= 0) <$> c_toplevelInitialCommit toplevel

foreign import ccall unsafe "wlr_xdg_toplevel_set_size"
  c_toplevelSetSize :: Ptr Toplevel -> Word32 -> Word32 -> IO Word32

-- | Asks for the size, in surface coordinates. 0 by 0 leaves it to the client.
toplevelSetSize :: Ptr Toplevel -> Int -> Int -> IO ()
toplevelSetSize toplevel width height =
  void (c_toplevelSetSize toplevel (fromIntegral width) (fromIntegral height))

foreign import ccall unsafe "wlr_xdg_toplevel_set_activated"
  c_toplevelSetActivated :: Ptr Toplevel -> CBool -> IO Word32

-- | Tells the client whether its window has the focus.
toplevelSetActivated :: Ptr Toplevel -> Bool -> IO ()
toplevelSetActivated toplevel activated =
  void (c_toplevelSetActivated toplevel (if activated then 1 else 0))

-- | Asks the client to close the window.
foreign import ccall unsafe "wlr_xdg_toplevel_send_close"
  toplevelSendClose :: Ptr Toplevel -> IO ()
