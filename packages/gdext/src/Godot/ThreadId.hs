{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Identifies the calling OS thread.
module Godot.ThreadId (currentThread) where

import Foreign.C.Types (CUIntPtr (..))

#if defined(mingw32_HOST_OS)
import Data.Word (Word32)

#if defined(i386_HOST_ARCH)
foreign import stdcall unsafe "GetCurrentThreadId"
  getCurrentThreadId :: IO Word32
#else
foreign import ccall unsafe "GetCurrentThreadId"
  getCurrentThreadId :: IO Word32
#endif

-- | The identifier of the calling OS thread.
currentThread :: IO CUIntPtr
currentThread = fromIntegral <$> getCurrentThreadId
#else
-- | The identifier of the calling OS thread. @pthread_t@ is an integer or a
-- pointer depending on the platform, and either is returned as a word of the
-- size of a pointer.
foreign import ccall unsafe "pthread_self"
  currentThread :: IO CUIntPtr
#endif
