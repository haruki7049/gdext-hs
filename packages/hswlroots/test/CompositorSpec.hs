module CompositorSpec (spec) where

import Control.Exception (bracket)
import Foreign.Ptr (nullPtr)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import Test.Hspec
import Wlroots.Compositor
import Wlroots.Render
import Wlroots.Seat
import Wlroots.Wayland
import Wlroots.XdgShell

-- | The sockets of the display are made in @XDG_RUNTIME_DIR@.
withRuntimeDir :: IO a -> IO a
withRuntimeDir action = do
  temporary <- getTemporaryDirectory
  pid <- getProcessID
  let directory = temporary </> ("hswlroots-test-" ++ show pid)
  bracket
    (createDirectoryIfMissing True directory >> setEnv "XDG_RUNTIME_DIR" directory)
    (\_ -> removeDirectoryRecursive directory)
    (const action)

spec :: Spec
spec = describe "a compositor without outputs" $
  it "starts, listens, dispatches and stops" $
    withRuntimeDir $ do
      display <- displayCreate
      display `shouldNotBe` nullPtr
      renderer <- pixmanRendererCreate
      renderer `shouldNotBe` nullPtr
      rendererInitWlDisplay renderer display `shouldReturn` True
      compositorCreate display 6 renderer >>= (`shouldNotBe` nullPtr)
      subcompositorCreate display >>= (`shouldNotBe` nullPtr)
      dataDeviceManagerCreate display >>= (`shouldNotBe` nullPtr)
      shell <- xdgShellCreate display 6
      shell `shouldNotBe` nullPtr
      _ <- xdgShellNewToplevel shell
      seat <- seatCreate display "seat0"
      seatSetCapabilities seat [HasPointer, HasKeyboard]
      keyboard <- keyboardCreate seat
      keyboard `shouldNotBe` nullPtr
      -- KEY_A, pressed and released
      keyboardKey keyboard 0 30 True
      keyboardKey keyboard 1 30 False
      socket <- displayAddSocketAuto display
      socket `shouldSatisfy` maybe False (not . null)
      loop <- displayGetEventLoop display
      eventLoopDispatch loop 0 `shouldReturn` 0
      displayFlushClients display
      keyboardDestroy keyboard
      displayDestroy display
      rendererDestroy renderer
