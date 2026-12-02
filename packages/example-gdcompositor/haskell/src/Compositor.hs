{-# LANGUAGE ScopedTypeVariables #-}

-- | The @GdCompositor@ node: a Wayland compositor inside of the game. The windows
-- of the clients are shown as sprites, and the mouse and the keyboard of the
-- game are handed to the window under them.
--
-- wlroots does the protocol; this module only connects it to Godot. The
-- compositor has no outputs and no decorations: a window shows what the client
-- draws, at the place where it was mapped.
module Compositor
  ( gdCompositor,
  )
where

import Compositor.Keymap (evdevButton, evdevKey)
import Compositor.Present
import Compositor.Visibility (Rect (..), seen)
import Compositor.Vulkan (initVulkan)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (find, partition)
import Data.Maybe (isJust)
import Data.Word (Word32)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Classes.C (canvasItemGetViewportRect, canvasItemSetZIndex)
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
import Godot.Classes.S (newSprite2D, sprite2DSetCentered, sprite2DSetTexture)
import Godot.Classes.T (newTexture2DRD, texture2DRDSetTextureRdRid)
import Godot.Core (Context, Object (..), RID (..), Rect2 (..), Vector2 (..), borrowedObject)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import Wlroots.Buffer
import Wlroots.Compositor
import Wlroots.Seat
import Wlroots.Wayland
import Wlroots.XdgShell

-- State -----------------------------------------------------------------------

-- | What shows a window: the texture of its sprite, and the images behind it.
data View = View
  { viewTexture :: Object,
    viewRing :: Ring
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
    -- | The windows in the order they are stacked, the front one last
    windows :: IORef [Window],
    nextId :: IORef Int,
    -- | The window with the keyboard focus
    focused :: IORef (Maybe Int),
    -- | The window with the pointer
    hovered :: IORef (Maybe Int),
    -- | Milliseconds since the node was ready
    clock :: IORef Word32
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
  _ <- subcompositorCreate displayPtr
  _ <- dataDeviceManagerCreate displayPtr
  shell <- xdgShellCreate displayPtr 6
  seatPtr <- seatCreate displayPtr "seat0"
  seatSetCapabilities seatPtr [HasPointer, HasKeyboard]
  keyboardPtr <- keyboardCreate seatPtr
  socket <- displayAddSocketAuto displayPtr
  loopPtr <- displayGetEventLoop displayPtr
  created <-
    World ctx object presenterValue displayPtr loopPtr seatPtr keyboardPtr
      <$> newIORef Nothing
      <*> newIORef []
      <*> newIORef 0
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef 0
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
    keyboardDestroy (keyboard w)
    displayDestroyClients (display w)
    displayDestroy (display w)
    -- The images may go once the GPU is done with them
    drainGraveyard (presenter w)

process :: Node -> Double -> IO ()
process node delta = do
  current <- readIORef (world node)
  forM_ current $ \w -> do
    modifyIORef' (clock w) (+ round (delta * 1000))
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
    displayFlushClients (display w)
    advanceFrame (presenter w)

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
      forM_ ((,) <$> damage <*> view) $ \(box, shown) -> addDamage (viewRing shown) box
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
  -- Windows start at a place which depends on how many there were before
  count <- length <$> readIORef (windows w)
  let offset = fromIntegral (40 + 36 * ((count - 1) `mod` 8)) :: Float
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

-- | Gives up the images of the window, and the buffer it holds. The texture of
-- its sprite stays, to be used again.
dropView :: World -> Window -> IO ()
dropView w window = do
  view <- readIORef (windowView window)
  forM_ view $ \shown -> destroyRing (presenter w) (viewRing shown)
  writeIORef (windowView window) Nothing
  releaseBuffer window

-- | Lets go of the buffer which the window holds, so that the client may draw on
-- it again.
releaseBuffer :: Window -> IO ()
releaseBuffer window = do
  held <- readIORef (windowBuffer window)
  forM_ held bufferUnlock
  writeIORef (windowBuffer window) Nothing

-- | Shows what the client has committed.
upload :: World -> Window -> IO ()
upload w window = do
  let ctx = context w
  dirty <- readIORef (windowDirty window)
  sprite <- readIORef (windowSprite window)
  buffer <- readIORef (windowBuffer window)
  case (dirty, sprite, buffer) of
    (True, Just shown, Just current) -> do
      size <- bufferSize current
      shownView <- viewOf shown size
      forM_ shownView $ \view -> do
        texture <- writeRing (viewRing view) current
        forM_ texture (texture2DRDSetTextureRdRid ctx (viewTexture view))
      -- The pixels are in the image, so the client may have its buffer back
      releaseBuffer window
      writeIORef (windowDirty window) False
    _ -> pure ()
  where
    -- The view of the window, made again if the client has changed its size
    viewOf shown (width, height) = do
      old <- readIORef (windowView window)
      case old of
        Just view | ringSize (viewRing view) == (width, height) -> pure old
        _ -> do
          forM_ old $ \view -> destroyRing (presenter w) (viewRing view)
          writeIORef (windowView window) Nothing
          ring <- newRing (presenter w) width height
          case ring of
            Nothing -> pure Nothing
            Just fresh -> do
              texture <- case old of
                Just view -> pure (viewTexture view)
                Nothing -> do
                  created <- newTexture2DRD (context w)
                  sprite2DSetTexture (context w) shown created
                  pure created
              let view = View texture fresh
              writeIORef (windowView window) (Just view)
              pure (Just view)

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
              (width, height) = ringSize (viewRing current)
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
    Just shown -> pure (Just (ringSize (viewRing shown)))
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
