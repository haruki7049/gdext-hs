{-# LANGUAGE ScopedTypeVariables #-}

-- | The @GdCompositor@ node: a Wayland compositor inside of the game. The windows
-- of the clients are shown as sprites, and the mouse and the keyboard of the
-- game are handed to the window under them.
--
-- wlroots does the protocol; this module only connects it to Godot. The
-- compositor has no decorations, and its only output draws nothing, being there
-- to tell the clients the size of the game: a window shows what the client
-- draws, at the place where it was mapped.
module Compositor
  ( gdCompositor,
  )
where

import Compositor.Keymap (evdevButton, evdevKey)
import Compositor.Present
import Compositor.Visibility (Rect (..), seen)
import Compositor.Vulkan (initVulkan, probeDmabuf, renderNode)
import Control.Monad (forM, forM_, unless, when)
import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (find, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Classes.C (canvasItemGetViewportRect, canvasItemSetMaterial, canvasItemSetZIndex)
import Godot.Classes.I
  ( inputEventIsEcho,
    inputEventIsPressed,
    inputEventKeyGetPhysicalKeycode,
    inputEventMouseButtonGetButtonIndex,
    inputEventMouseGetPosition,
  )
import Godot.Classes.N
  ( node2DGetPosition,
    node2DSetPosition,
    nodeAddChild,
    nodeQueueFree,
  )
import Godot.Classes.O (objectIsClass)
import Godot.Classes.R
  ( renderingDeviceGetDriverResource,
    renderingServerGetRenderingDevice,
    renderingServerSingleton,
  )
import Godot.Classes.S
  ( newShader,
    newShaderMaterial,
    newSprite2D,
    shaderMaterialSetShader,
    shaderSetCode,
    sprite2DSetCentered,
    sprite2DSetRegionEnabled,
    sprite2DSetRegionRect,
    sprite2DSetTexture,
  )
import Godot.Classes.T (newTexture2DRD, texture2DRDSetTextureRdRid)
import Godot.Core (Context, Object (..), RID (..), Rect2 (..), Vector2 (..), borrowedObject)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import System.Environment (lookupEnv)
import Wlroots.Buffer
import Wlroots.Compositor
import Wlroots.Output
import Wlroots.Seat
import Wlroots.Wayland
import Wlroots.XdgShell

-- State -----------------------------------------------------------------------

-- | What shows a window: the texture of its sprite, the size in pixels of what it
-- shows, and, for a client which draws in shared memory, the images behind it.
-- A client which hands over DMA-BUFs has no ring: its memory is the image.
data View = View
  { viewTexture :: Object,
    viewSize :: (Int, Int),
    viewRing :: Maybe Ring
  }

-- | A window of a client.
data Window = Window
  { windowId :: Int,
    windowToplevel :: Ptr Toplevel,
    windowSurface :: Ptr Surface,
    -- | The sprite which shows the window, while it is mapped
    windowSprite :: IORef (Maybe Object),
    windowView :: IORef (Maybe View),
    -- | The latest buffer of the client, held until it has been copied. wlroots
    -- lets go of it by itself right after the commit.
    windowBuffer :: IORef (Maybe (Ptr Buffer)),
    -- | The DMA-BUF which the GPU reads now, kept locked until a newer one takes its
    -- place and the frames which may still read it are over
    windowShown :: IORef (Maybe (Ptr Buffer)),
    -- | The DMA-BUFs of the client which have been made images, by buffer. A client
    -- hands over the same few buffers again and again.
    windowImports :: IORef [(Ptr Buffer, Imported, Listener)],
    -- | Whether the sprite has the material which makes it opaque
    windowOpaque :: IORef Bool,
    -- | The frames to wait before copying a DMA-BUF again, because copying the memory
    -- of a GPU through the CPU is slow and must not hold up the game
    windowCooldown :: IORef Int,
    -- | Whether the client has committed something which is not shown yet
    windowDirty :: IORef Bool,
    windowListeners :: IORef [Listener]
  }

-- | The compositor of one node.
data World = World
  { context :: Context,
    parent :: Object,
    presenter :: Presenter,
    display :: Ptr Display,
    loop :: Ptr EventLoop,
    seat :: Ptr Seat,
    keyboard :: Ptr Keyboard,
    shellListener :: IORef (Maybe Listener),
    -- | The material which makes a sprite opaque, made when it is first needed
    opaqueMaterial :: IORef (Maybe Object),
    -- | The windows in the order they are stacked, the front one last
    windows :: IORef [Window],
    nextId :: IORef Int,
    -- | The window with the keyboard focus
    focused :: IORef (Maybe Int),
    -- | The window with the pointer
    hovered :: IORef (Maybe Int),
    -- | Milliseconds since the node was ready
    clock :: IORef Word32,
    -- | Whether the GPU of Godot has taken the DMA-BUFs so far. When it has not,
    -- they are copied through the CPU.
    importWorks :: IORef Bool,
    -- | Whether DMA-BUFs are always copied (GDCOMPOSITOR_DMABUF=copy), which is a
    -- way to find out whether the import is at fault
    copyOnly :: Bool,
    -- | Makes the output which tells the clients how large the screen is
    backend :: Ptr Backend,
    output :: Maybe (Ptr Output),
    -- | The size which the clients have been told
    outputSize :: IORef (Int, Int)
  }

data Node = Node
  { self :: Object,
    world :: IORef (Maybe World)
  }

-- | The class registered as @GdCompositor@, derived from @Node2D@.
gdCompositor :: Context -> ClassSpec Node
gdCompositor ctx =
  ClassSpec
    { className = "GdCompositor",
      parentName = "Node2D",
      newInstance = \object -> Node object <$> newIORef Nothing,
      virtuals =
        [ Virtual "_ready" $ \node _ -> ready ctx node,
          Virtual "_process" $ \node arguments -> do
            delta <- peekDouble arguments
            process node delta,
          Virtual "_input" $ \node arguments -> input ctx node arguments,
          Virtual "_exit_tree" $ \node _ -> stop node
        ]
    }

say :: Context -> String -> IO ()
say ctx text = gdPrint ctx (VariantString text) []

-- Life cycle ------------------------------------------------------------------

ready :: Context -> Node -> IO ()
ready ctx node = do
  created <- start ctx (self node)
  writeIORef (world node) (Just created)

-- | The device of the GPU which Godot renders with. The images of the windows are
-- made on it, so the renderer has to be one which uses it (Forward+ or Mobile).
presenterOf :: Context -> IO Presenter
presenterOf ctx = do
  server <- renderingServerSingleton ctx
  device <- renderingServerGetRenderingDevice ctx server
  case device of
    Object pointer _
      | pointer == nullPtr ->
          ioError (userError "The compositor needs a Vulkan renderer (Forward+ or Mobile): Godot has no RenderingDevice")
    _ -> pure ()
  let handle index = intPtrToPtr . fromIntegral <$> renderingDeviceGetDriverResource ctx device index (RID 0) 0
  -- DRIVER_RESOURCE_VULKAN_DEVICE, _PHYSICAL_DEVICE and _INSTANCE
  vkDevice <- handle 0
  vkPhysical <- handle 1
  vkInstance <- handle 2
  failure <- initVulkan vkInstance vkPhysical vkDevice
  forM_ failure $ \code ->
    ioError (userError ("Vulkan could not be set up (code " ++ show code ++ ")"))
  newPresenter ctx device

start :: Context -> Object -> IO World
start ctx object = do
  presenterValue <- presenterOf ctx
  displayPtr <- displayCreate
  -- Without a renderer the compositor keeps the buffers of the clients as they
  -- are, and the program reads them itself.
  _ <- compositorCreate displayPtr 6 nullPtr
  _ <- shmCreate displayPtr
  -- Clients which draw with the GPU hand over their buffers as they are, if this
  -- GPU takes them. If it does not, they draw in shared memory instead.
  probe <- probeDmabuf
  node <- renderNode
  dmabuf <- case probe of
    Right () | node /= 0 -> linuxDmabufCreate displayPtr node
    _ -> pure nullPtr
  when (dmabuf == nullPtr) $
    say ctx $ case probe of
      Left code -> "[gdcompositor] This GPU does not take DMA-BUFs (code " ++ show code ++ "); clients draw in shared memory"
      Right () -> "[gdcompositor] There is no DRM render node, so DMA-BUFs are not offered; clients draw in shared memory"
  _ <- subcompositorCreate displayPtr
  _ <- dataDeviceManagerCreate displayPtr
  shell <- xdgShellCreate displayPtr 6
  seatPtr <- seatCreate displayPtr "seat0"
  seatSetCapabilities seatPtr [HasPointer, HasKeyboard]
  keyboardPtr <- keyboardCreate seatPtr
  socket <- displayAddSocketAuto displayPtr
  loopPtr <- displayGetEventLoop displayPtr
  -- Many clients refuse to start without an output, which tells them how large the
  -- screen is. It is as large as the game, and nothing is drawn on it.
  Rect2 _ (Vector2 screenWidth screenHeight) <- canvasItemGetViewportRect ctx object
  let size = (max 1 (round screenWidth), max 1 (round screenHeight))
  backendPtr <- headlessBackendCreate displayPtr
  _ <- backendStart backendPtr
  madeOutput <- uncurry (outputCreate backendPtr displayPtr) size
  when (isNothing madeOutput) $
    say ctx "[gdcompositor] Could not make an output; clients which need one will not start"
  sizeRef <- newIORef size
  mode <- lookupEnv "GDCOMPOSITOR_DMABUF"
  when (mode == Just "copy") $
    say ctx "[gdcompositor] GDCOMPOSITOR_DMABUF=copy: DMA-BUFs are copied through the CPU, not imported"
  created <-
    World ctx object presenterValue displayPtr loopPtr seatPtr keyboardPtr
      <$> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef []
      <*> newIORef 0
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef 0
      <*> newIORef (isRight probe)
      <*> pure (mode == Just "copy")
      <*> pure backendPtr
      <*> pure madeOutput
      <*> pure sizeRef
  signal <- xdgShellNewToplevel shell
  listener <- listen signal (newToplevel created)
  writeIORef (shellListener created) (Just listener)
  case socket of
    Just name -> say ctx ("[gdcompositor] Listening on " ++ name ++ ". Start a client with WAYLAND_DISPLAY=" ++ name)
    Nothing -> say ctx "[gdcompositor] Could not open a Wayland socket (is XDG_RUNTIME_DIR set?)"
  pure created

-- | Stops listening before anything is destroyed, so that nothing calls back into
-- the scene while it is being freed.
stop :: Node -> IO ()
stop node = do
  current <- readIORef (world node)
  forM_ current $ \w -> do
    writeIORef (world node) Nothing
    readIORef (shellListener w) >>= mapM_ unlisten
    ws <- readIORef (windows w)
    forM_ ws $ \window -> do
      readIORef (windowListeners window) >>= mapM_ unlisten
      dropView w window
    -- The images and the locks on the buffers go once the GPU is done with them,
    -- while the buffers still have their clients
    drainGraveyard (presenter w)
    keyboardDestroy (keyboard w)
    backendDestroy (backend w)
    displayDestroyClients (display w)
    displayDestroy (display w)

process :: Node -> Double -> IO ()
process node delta = do
  current <- readIORef (world node)
  forM_ current $ \w -> do
    modifyIORef' (clock w) (+ round (delta * 1000))
    syncOutput w
    _ <- eventLoopDispatch (loop w) 0
    ws <- readIORef (windows w)
    visible <- visibleWindows w ws
    forM_ ws $ \window -> do
      mapped <- surfaceMapped (windowSurface window)
      -- A window which cannot be seen gets neither its pixels nor a frame, so its
      -- client stops drawing until it can be seen again
      when (mapped && windowId window `elem` visible) $ do
        upload w window
        -- Lets the client draw its next frame
        surfaceSendFrameDone (windowSurface window)
    -- Frees what is due first, so that the clients hear of the buffers which are
    -- released now in the same flush
    advanceFrame (presenter w)
    displayFlushClients (display w)

-- Windows ---------------------------------------------------------------------

newToplevel :: World -> Ptr Toplevel -> IO ()
newToplevel w toplevel = do
  surface <- toplevelSurface toplevel
  identifier <- readIORef (nextId w)
  writeIORef (nextId w) (identifier + 1)
  window <-
    Window identifier toplevel surface
      <$> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef []
      <*> newIORef False
      <*> newIORef 0
      <*> newIORef False
      <*> newIORef []
  commits <- surfaceCommit surface >>= \signal -> listen signal (\(_ :: Ptr ()) -> onCommit window)
  maps <- surfaceMap surface >>= \signal -> listen signal (\(_ :: Ptr ()) -> onMap w window)
  unmaps <- surfaceUnmap surface >>= \signal -> listen signal (\(_ :: Ptr ()) -> onUnmap w window)
  destroys <- toplevelDestroy toplevel >>= \signal -> listen signal (\(_ :: Ptr ()) -> onDestroy w window)
  writeIORef (windowListeners window) [commits, maps, unmaps, destroys]
  modifyIORef' (windows w) (++ [window])

onCommit :: Window -> IO ()
onCommit window = do
  initial <- toplevelInitialCommit (windowToplevel window)
  -- The first commit has to be answered with a configure event. 0 by 0 lets the
  -- client choose its size.
  if initial
    then toplevelSetSize (windowToplevel window) 0 0
    else do
      -- The images lack what the client has changed
      damage <- surfaceDamage (windowSurface window)
      view <- readIORef (windowView window)
      forM_ ((,) <$> damage <*> (view >>= viewRing)) $ \(box, ring) -> addDamage ring box
      -- Hold the buffer, which wlroots lets go of after this commit
      current <- surfaceBuffer (windowSurface window)
      forM_ current bufferLock
      releaseBuffer window
      writeIORef (windowBuffer window) current
      writeIORef (windowDirty window) True

onMap :: World -> Window -> IO ()
onMap w window = do
  let ctx = context w
  sprite <- newSprite2D ctx
  sprite2DSetCentered ctx sprite False
  -- Windows start at a place which depends on how many are shown already, not on
  -- how many exist: clients which start together would all get the same place,
  -- and the ones behind the first would be hidden entirely
  others <- readIORef (windows w)
  shown <- filterM' (\other -> isJust <$> readIORef (windowSprite other)) others
  let offset = fromIntegral (40 + 36 * (length shown `mod` 8)) :: Float
  node2DSetPosition ctx sprite (Vector2 offset offset)
  nodeAddChild ctx (parent w) sprite False 0
  writeIORef (windowSprite window) (Just sprite)
  writeIORef (windowDirty window) True
  focusWindow w window

-- | The surface is no longer shown. The window may be mapped again.
onUnmap :: World -> Window -> IO ()
onUnmap w window = do
  readIORef (windowSprite window) >>= mapM_ (nodeQueueFree (context w))
  writeIORef (windowSprite window) Nothing
  dropView w window
  hover <- readIORef (hovered w)
  when (hover == Just (windowId window)) $ do
    pointerClearFocus (seat w)
    writeIORef (hovered w) Nothing
  focus <- readIORef (focused w)
  when (focus == Just (windowId window)) $ do
    writeIORef (focused w) Nothing
    keyboardClearFocus (seat w)
    -- The window below gets the focus
    others <- filter ((/= windowId window) . windowId) <$> readIORef (windows w)
    shown <- filterM' (\other -> isJust <$> readIORef (windowSprite other)) others
    case reverse shown of
      next : _ -> focusWindow w next
      [] -> pure ()

onDestroy :: World -> Window -> IO ()
onDestroy w window = do
  onUnmap w window
  readIORef (windowListeners window) >>= mapM_ unlisten
  writeIORef (windowListeners window) []
  modifyIORef' (windows w) (filter ((/= windowId window) . windowId))

filterM' :: (a -> IO Bool) -> [a] -> IO [a]
filterM' predicate items = map fst . filter snd . zip items <$> mapM predicate items

-- | Gives the focus to the window and brings it to the front.
focusWindow :: World -> Window -> IO ()
focusWindow w window = do
  previous <- readIORef (focused w)
  unless (previous == Just (windowId window)) $ do
    ws <- readIORef (windows w)
    forM_ (find ((== previous) . Just . windowId) ws) $ \old ->
      toplevelSetActivated (windowToplevel old) False
    toplevelSetActivated (windowToplevel window) True
    keyboardEnter (keyboard w) (windowSurface window)
    writeIORef (focused w) (Just (windowId window))
  -- The window goes last, which is the front
  modifyIORef' (windows w) $ \ws ->
    let (others, same) = partition ((/= windowId window) . windowId) ws in others ++ same
  ordered <- readIORef (windows w)
  forM_ (zip [0 ..] ordered) $ \(level, other) ->
    readIORef (windowSprite other) >>= mapM_ (\sprite -> canvasItemSetZIndex (context w) sprite level)

-- | Gives up what the window shows: its images, the DMA-BUFs it has made images,
-- and the buffers it holds. The texture of its sprite stays, to be used again.
dropView :: World -> Window -> IO ()
dropView w window = do
  view <- readIORef (windowView window)
  -- The texture of the sprite lets go of the images first, so that Godot has no
  -- views of them left to free when they are freed
  forM_ view $ \shown -> texture2DRDSetTextureRdRid (context w) (viewTexture shown) (RID 0)
  forM_ (view >>= viewRing) (destroyRing (presenter w))
  writeIORef (windowView window) Nothing
  imports <- readIORef (windowImports window)
  forM_ imports $ \(_, imported, listener) -> do
    unlisten listener
    freeImported (presenter w) imported
  writeIORef (windowImports window) []
  releaseBuffer window
  releaseShown w window
  writeIORef (windowOpaque window) False

-- | Lets go of the buffer which the window holds, so that the client may draw on
-- it again.
releaseBuffer :: Window -> IO ()
releaseBuffer window = do
  held <- readIORef (windowBuffer window)
  forM_ held bufferUnlock
  writeIORef (windowBuffer window) Nothing

-- | Lets go of the DMA-BUF which the GPU reads, once Godot cannot be reading it
-- any more.
releaseShown :: World -> Window -> IO ()
releaseShown w window = do
  shown <- readIORef (windowShown window)
  forM_ shown (unlockLater (presenter w))
  writeIORef (windowShown window) Nothing

-- | Shows what the client has committed.
upload :: World -> Window -> IO ()
upload w window = do
  dirty <- readIORef (windowDirty window)
  sprite <- readIORef (windowSprite window)
  buffer <- readIORef (windowBuffer window)
  case (dirty, sprite, buffer) of
    (True, Just shown, Just current) -> do
      attributes <- bufferDmabuf current
      done <- case attributes of
        Just dmabuf -> presentDmabuf w window shown current dmabuf
        Nothing -> presentShared w window shown current (bufferCopyBgra current) >> pure True
      -- A frame which cannot be shown yet is tried again with the next one
      when done $ writeIORef (windowDirty window) False
    _ -> pure ()

-- | The texture of the sprite of the window, made when it first shows something.
textureOf :: World -> Window -> Object -> IO Object
textureOf w window sprite = do
  view <- readIORef (windowView window)
  case view of
    Just current -> pure (viewTexture current)
    Nothing -> do
      created <- newTexture2DRD (context w)
      sprite2DSetTexture (context w) sprite created
      pure created

-- | Makes the sprite show the first pixels of its texture, as many as the
-- window has. The texture of a DMA-BUF may be wider than that.
showRegion :: World -> Object -> (Int, Int) -> IO ()
showRegion w sprite (width, height) = do
  sprite2DSetRegionEnabled (context w) sprite True
  sprite2DSetRegionRect
    (context w)
    sprite
    (Rect2 (Vector2 0 0) (Vector2 (fromIntegral width) (fromIntegral height)))

-- | Shows a buffer whose pixels the CPU copies, given the copy: its damaged box
-- goes into the next image of the ring. That is a buffer in shared memory, or a
-- DMA-BUF which is not imported.
presentShared :: World -> Window -> Object -> Ptr Buffer -> (Ptr Word8 -> Int -> Box -> IO Bool) -> IO ()
presentShared w window sprite current copy = do
  size@(width, height) <- bufferSize current
  old <- readIORef (windowView window)
  ring <- case old >>= viewRing of
    Just existing | ringSize existing == size -> pure (Just existing)
    stale -> do
      forM_ stale (destroyRing (presenter w))
      newRing (presenter w) width height
  texture <- textureOf w window sprite
  writeIORef (windowView window) (Just (View texture size ring))
  when (fmap viewSize old /= Just size || isNothing (old >>= viewRing)) $
    showRegion w sprite size
  -- Pixels in shared memory are copied with an alpha of their own
  setOpaque w window sprite False
  forM_ ring $ \images -> do
    rid <- writeRing images copy
    forM_ rid (texture2DRDSetTextureRdRid (context w) texture)
  -- The pixels are in the image, so the client may have its buffer back
  releaseBuffer window
  releaseShown w window

-- | Shows a DMA-BUF: the GPU reads the memory of the client, which is kept
-- locked while it does. If the GPU of Godot cannot take the buffer, or the import
-- is switched off, the pixels are copied through the CPU instead. Returns False
-- when the client has not finished drawing, so that the frame has to wait.
presentDmabuf :: World -> Window -> Object -> Ptr Buffer -> Dmabuf -> IO Bool
presentDmabuf w window sprite current attributes = do
  working <- readIORef (importWorks w)
  -- A client which draws with a GPU commits before the GPU is done. Showing the
  -- buffer then would show a frame which is half drawn.
  finished <- dmabufReady attributes
  if not finished
    then pure False
    else
      if copyOnly w || not working
        then copyDmabuf
        else importAndShow
  where
    -- Memory of a GPU is read slowly by the CPU, as slowly as a few megabytes per
    -- second, which would hold up the whole game. So a window which is slow to copy
    -- is copied less often, to cost a quarter of a frame at most.
    copyDmabuf = do
      waiting <- readIORef (windowCooldown window)
      if waiting > 0
        then writeIORef (windowCooldown window) (waiting - 1) >> pure False
        else do
          began <- getMonotonicTimeNSec
          presentShared w window sprite current (dmabufCopyBgra attributes)
          end <- getMonotonicTimeNSec
          let milliseconds = fromIntegral (end - began) / 1000000 :: Double
          writeIORef (windowCooldown window) (max 0 (ceiling (milliseconds / 4) - 1))
          pure True
    importAndShow = do
      imports <- readIORef (windowImports window)
      imported <- case [imported | (buffer, imported, _) <- imports, buffer == current] of
        known : _ -> pure (Just known)
        [] -> do
          made <- importBuffer (presenter w) attributes
          case made of
            Left reason -> do
              say (context w) ("[gdcompositor] " ++ reason ++ "; DMA-BUFs are copied through the CPU from now on")
              writeIORef (importWorks w) False
              pure Nothing
            Right fresh -> do
              signal <- bufferDestroy current
              listener <- listen signal (\(_ :: Ptr ()) -> forgetImport w window current)
              modifyIORef' (windowImports window) ((current, fresh, listener) :)
              pure (Just fresh)
      maybe copyDmabuf showImported imported
    showImported image = do
      old <- readIORef (windowView window)
      -- The images in shared memory are not needed any more
      forM_ (old >>= viewRing) (destroyRing (presenter w))
      texture <- textureOf w window sprite
      let size = (dmabufWidth attributes, dmabufHeight attributes)
      writeIORef (windowView window) (Just (View texture size Nothing))
      when (fmap viewSize old /= Just size || isJust (old >>= viewRing)) $
        showRegion w sprite size
      texture2DRDSetTextureRdRid (context w) texture (importedTexture image)
      setOpaque w window sprite (importedOpaque image)
      -- The buffer is what the GPU reads now. The one before it may go once the
      -- frames which could still read it are over, unless it is the same.
      previous <- readIORef (windowShown window)
      forM_ previous $ \old' ->
        if old' == current
          then bufferUnlock old'
          else unlockLater (presenter w) old'
      writeIORef (windowShown window) (Just current)
      -- The lock which the window held passed to windowShown
      writeIORef (windowBuffer window) Nothing
      pure True

-- | The buffer has been destroyed, so the image which was made of it is not
-- needed any more.
forgetImport :: World -> Window -> Ptr Buffer -> IO ()
forgetImport w window buffer = do
  entries <- readIORef (windowImports window)
  let (gone, kept) = partition (\(candidate, _, _) -> candidate == buffer) entries
  writeIORef (windowImports window) kept
  forM_ gone $ \(_, imported, listener) -> do
    unlisten listener
    freeImported (presenter w) imported

-- Input -----------------------------------------------------------------------

-- | The window under the position, the front one first, and the position in the
-- window.
windowAt :: World -> Vector2 -> IO (Maybe (Window, Double, Double))
windowAt w (Vector2 x y) = do
  ordered <- reverse <$> readIORef (windows w)
  go ordered
  where
    go [] = pure Nothing
    go (window : rest) = do
      sprite <- readIORef (windowSprite window)
      view <- readIORef (windowView window)
      case (sprite, view) of
        (Just shown, Just current) -> do
          Vector2 left top <- node2DGetPosition (context w) shown
          let localX = realToFrac (x - left) :: Double
              localY = realToFrac (y - top) :: Double
              (width, height) = viewSize current
          if localX >= 0 && localY >= 0 && localX < fromIntegral width && localY < fromIntegral height
            then pure (Just (window, localX, localY))
            else go rest
        _ -> go rest

input :: Context -> Node -> Ptr (Ptr ()) -> IO ()
input ctx node arguments = do
  current <- readIORef (world node)
  forM_ current $ \w -> do
    -- The argument points to the pointer to the event
    first <- peekElemOff arguments 0
    event <- borrowedObject <$> peek (castPtr first :: Ptr (Ptr ()))
    motion <- objectIsClass ctx event "InputEventMouseMotion"
    button <- objectIsClass ctx event "InputEventMouseButton"
    key <- objectIsClass ctx event "InputEventKey"
    time <- readIORef (clock w)
    if motion
      then inputEventMouseGetPosition ctx event >>= pointerMoved w time
      else
        if button
          then do
            position <- inputEventMouseGetPosition ctx event
            index <- inputEventMouseButtonGetButtonIndex ctx event
            pressed <- inputEventIsPressed ctx event
            pointerButton w time position index pressed
          else when key $ do
            code <- inputEventKeyGetPhysicalKeycode ctx event
            pressed <- inputEventIsPressed ctx event
            echo <- inputEventIsEcho ctx event
            -- The client repeats keys by itself
            unless echo $ keyPressed w time code pressed
    -- What the clients are to hear of this goes out now, not with the next frame
    displayFlushClients (display w)

-- | The pointer has moved to the position, in the coordinates of the game.
pointerMoved :: World -> Word32 -> Vector2 -> IO ()
pointerMoved w time position = do
  found <- windowAt w position
  previous <- readIORef (hovered w)
  case found of
    Just (window, x, y) -> do
      if previous == Just (windowId window)
        then pointerNotifyMotion (seat w) time x y
        else do
          pointerNotifyEnter (seat w) (windowSurface window) x y
          writeIORef (hovered w) (Just (windowId window))
      pointerNotifyFrame (seat w)
    Nothing -> when (isJust previous) $ do
      pointerClearFocus (seat w)
      writeIORef (hovered w) Nothing

pointerButton :: World -> Word32 -> Vector2 -> Int64 -> Bool -> IO ()
pointerButton w time position index pressed = do
  pointerMoved w time position
  found <- windowAt w position
  -- A click gives the window the focus
  when pressed $ forM_ found $ \(window, _, _) -> focusWindow w window
  hover <- readIORef (hovered w)
  when (isJust hover) $
    case index of
      -- The wheel: up, down, left and right. One step is 15 units.
      4 -> scroll True (-15) (-1)
      5 -> scroll True 15 1
      6 -> scroll False (-15) (-1)
      7 -> scroll False 15 1
      _ -> forM_ (evdevButton index) $ \code -> do
        pointerNotifyButton (seat w) time code pressed
        pointerNotifyFrame (seat w)
  where
    scroll vertical value steps = when pressed $ do
      pointerNotifyAxis (seat w) time vertical value steps
      pointerNotifyFrame (seat w)

keyPressed :: World -> Word32 -> Int64 -> Bool -> IO ()
keyPressed w time code pressed = do
  focus <- readIORef (focused w)
  when (isJust focus) $
    forM_ (evdevKey code) $
      \linuxCode -> keyboardKey (keyboard w) time linuxCode pressed

-- Visibility ------------------------------------------------------------------

-- | The size in pixels of what the window shows, if it is known.
windowSize :: Window -> IO (Maybe (Int, Int))
windowSize window = do
  view <- readIORef (windowView window)
  case view of
    Just shown -> pure (Just (viewSize shown))
    Nothing -> readIORef (windowBuffer window) >>= mapM bufferSize

-- | Where the window is, in the coordinates of the game.
windowPlace :: World -> Window -> IO (Maybe Rect)
windowPlace w window = do
  sprite <- readIORef (windowSprite window)
  size <- windowSize window
  case (sprite, size) of
    (Just shown, Just (width, height)) -> do
      Vector2 x y <- node2DGetPosition (context w) shown
      pure (Just (Rect (realToFrac x) (realToFrac y) (fromIntegral width) (fromIntegral height)))
    _ -> pure Nothing

-- | The numbers of the windows which can be seen, given all of them in the order
-- they are stacked.
visibleWindows :: World -> [Window] -> IO [Int]
visibleWindows w ws = do
  Rect2 (Vector2 x y) (Vector2 width height) <- canvasItemGetViewportRect (context w) (parent w)
  entries <-
    forM ws $ \window ->
      (,) <$> windowPlace w window <*> surfaceOpaque (windowSurface window)
  let screen = Rect (realToFrac x) (realToFrac y) (realToFrac width) (realToFrac height)
  pure [windowId window | (window, True) <- zip ws (seen screen entries)]

-- Materials -------------------------------------------------------------------

-- | Makes the sprite ignore the alpha of its texture, or not. A DMA-BUF of a
-- format without alpha has an unused byte where the alpha would be, and nothing
-- says what is in it.
setOpaque :: World -> Window -> Object -> Bool -> IO ()
setOpaque w window sprite wanted = do
  current <- readIORef (windowOpaque window)
  when (current /= wanted) $ do
    material <- if wanted then Just <$> opaqueMaterialOf w else pure Nothing
    canvasItemSetMaterial (context w) sprite (fromMaybe (borrowedObject nullPtr) material)
    writeIORef (windowOpaque window) wanted

opaqueMaterialOf :: World -> IO Object
opaqueMaterialOf w = do
  made <- readIORef (opaqueMaterial w)
  case made of
    Just material -> pure material
    Nothing -> do
      let ctx = context w
      shader <- newShader ctx
      shaderSetCode ctx shader "shader_type canvas_item;\nvoid fragment() { COLOR = vec4(texture(TEXTURE, UV).rgb, 1.0); }\n"
      material <- newShaderMaterial ctx
      shaderMaterialSetShader ctx material shader
      writeIORef (opaqueMaterial w) (Just material)
      pure material

-- Output ----------------------------------------------------------------------

-- | Tells the clients when the game has been given another size.
syncOutput :: World -> IO ()
syncOutput w = forM_ (output w) $ \made -> do
  Rect2 _ (Vector2 width height) <- canvasItemGetViewportRect (context w) (parent w)
  let size = (max 1 (round width), max 1 (round height))
  known <- readIORef (outputSize w)
  when (size /= known) $ do
    changed <- uncurry (outputResize made) size
    when changed $ writeIORef (outputSize w) size
