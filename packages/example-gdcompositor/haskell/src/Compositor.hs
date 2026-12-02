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
import Compositor.Pixels (checkLayout, newByteArray)
import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (find, partition)
import Data.Maybe (isJust)
import Data.Word (Word32)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekElemOff)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Classes.C (canvasItemSetZIndex)
import Godot.Classes.I
  ( imageCreateFromData,
    imageTextureCreateFromImage,
    imageTextureUpdate,
    inputEventIsEcho,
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
import Godot.Classes.S (newSprite2D, sprite2DSetCentered, sprite2DSetTexture)
import Godot.Core (Context, Object, Vector2 (..), borrowedObject)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import System.Mem (performMinorGC)
import Wlroots.Compositor
import Wlroots.Render
import Wlroots.Seat
import Wlroots.Wayland
import Wlroots.XdgShell

-- State -----------------------------------------------------------------------

-- | The texture of a window, and the size of the buffer it was made from.
data Texture = Texture
  { textureObject :: Object,
    textureWidth :: Int,
    textureHeight :: Int
  }

-- | A window of a client.
data Window = Window
  { windowId :: Int,
    windowToplevel :: Ptr Toplevel,
    windowSurface :: Ptr Surface,
    -- | The sprite which shows the window, while it is mapped
    windowSprite :: IORef (Maybe Object),
    windowTexture :: IORef (Maybe Texture),
    -- | Whether the client has committed something which is not shown yet
    windowDirty :: IORef Bool,
    windowListeners :: IORef [Listener]
  }

-- | The compositor of one node.
data World = World
  { context :: Context,
    parent :: Object,
    display :: Ptr Display,
    loop :: Ptr EventLoop,
    renderer :: Ptr Renderer,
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
  checkLayout ctx
  created <- start ctx (self node)
  writeIORef (world node) (Just created)

start :: Context -> Object -> IO World
start ctx object = do
  displayPtr <- displayCreate
  rendererPtr <- pixmanRendererCreate
  _ <- rendererInitWlDisplay rendererPtr displayPtr
  _ <- compositorCreate displayPtr 6 rendererPtr
  _ <- subcompositorCreate displayPtr
  _ <- dataDeviceManagerCreate displayPtr
  shell <- xdgShellCreate displayPtr 6
  seatPtr <- seatCreate displayPtr "seat0"
  seatSetCapabilities seatPtr [HasPointer, HasKeyboard]
  keyboardPtr <- keyboardCreate seatPtr
  socket <- displayAddSocketAuto displayPtr
  loopPtr <- displayGetEventLoop displayPtr
  created <-
    World ctx object displayPtr loopPtr rendererPtr seatPtr keyboardPtr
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
    readIORef (windows w) >>= mapM_ (\window -> readIORef (windowListeners window) >>= mapM_ unlisten)
    keyboardDestroy (keyboard w)
    displayDestroyClients (display w)
    displayDestroy (display w)
    rendererDestroy (renderer w)

process :: Node -> Double -> IO ()
process node delta = do
  current <- readIORef (world node)
  forM_ current $ \w -> do
    modifyIORef' (clock w) (+ round (delta * 1000))
    _ <- eventLoopDispatch (loop w) 0
    ws <- readIORef (windows w)
    forM_ ws $ \window -> do
      mapped <- surfaceMapped (windowSurface window)
      when mapped $ do
        upload w window
        -- Lets the client draw its next frame
        surfaceSendFrameDone (windowSurface window)
    displayFlushClients (display w)
    -- The pixels of every frame are held by values of the engine, which are only
    -- released once the garbage collector has found that Haskell no longer
    -- refers to them. The collector cannot see their size, so left alone it runs
    -- too rarely, and the memory of the dead frames piles up (some 3.7 GB at
    -- 1920x1080). A minor collection is cheap, because little lives in the heap.
    performMinorGC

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
    else writeIORef (windowDirty window) True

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
  writeIORef (windowTexture window) Nothing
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

-- | Shows what the client has committed.
upload :: World -> Window -> IO ()
upload w window = do
  let ctx = context w
  dirty <- readIORef (windowDirty window)
  sprite <- readIORef (windowSprite window)
  size <- surfaceTextureSize (windowSurface window)
  case (dirty, sprite, size) of
    (True, Just shown, Just (width, height)) -> do
      (pixels, copied) <-
        newByteArray ctx (width * height * 4) $ \elements ->
          surfaceReadRgba (windowSurface window) elements (width * 4)
      when copied $ do
        -- FORMAT_RGBA8
        image <- imageCreateFromData ctx (fromIntegral width) (fromIntegral height) False 5 pixels
        current <- readIORef (windowTexture window)
        case current of
          Just texture
            | textureWidth texture == width && textureHeight texture == height ->
                imageTextureUpdate ctx (textureObject texture) image
          _ -> do
            object <- imageTextureCreateFromImage ctx image
            sprite2DSetTexture ctx shown object
            writeIORef (windowTexture window) (Just (Texture object width height))
      writeIORef (windowDirty window) False
    _ -> pure ()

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
      texture <- readIORef (windowTexture window)
      case (sprite, texture) of
        (Just shown, Just t) -> do
          Vector2 left top <- node2DGetPosition (context w) shown
          let localX = realToFrac (x - left) :: Double
              localY = realToFrac (y - top) :: Double
          if localX >= 0 && localY >= 0 && localX < fromIntegral (textureWidth t) && localY < fromIntegral (textureHeight t)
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
