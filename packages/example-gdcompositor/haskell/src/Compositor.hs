{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The @GdCompositor@ node: a Wayland compositor inside of the game. The windows
-- of the clients are shown as sprites, and the mouse and the keyboard of the
-- game are handed to the window under them.
--
-- wlroots does the protocol; this module only connects it to Godot. The
-- compositor has no decorations, and its only output draws nothing, being there
-- to tell the clients the size of the game: a window shows what the client
-- draws, at the place where it was mapped.
--
-- Everything which changes is one value, 'State'. The listeners of wlroots may
-- run inside of a call to it, so no copy of the state is written back: it is
-- changed in place, one window at a time, and read again after such calls.
module Compositor
  ( gdCompositor,
  )
where

import Compositor.Keymap (evdevButton, evdevKey)
import Compositor.Present
import Compositor.Stack
import Compositor.Visibility (Rect (..), seen)
import Compositor.Vulkan (initVulkan, probeDmabuf, renderNode)
import Control.Monad (forM, forM_, join, unless, when)
import Data.Either (isRight)
import Data.Int (Int64)
import Data.List (find, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, intPtrToPtr, nullPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, updateState, virtual)
import Godot.ClassTags (node2DClass)
import Godot.ClassTypes
  ( CanvasItemTag,
    InputEvent,
    Node2DTag,
    NodeTag,
    ShaderMaterial,
    Sprite2D,
    Texture2DRD,
    asMaterial,
    asNode2D,
    asTexture2D,
  )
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
import Godot.Core (GodotM, MonadIO (..), Obj, ObjectTag, RID (..), Rect2 (..), Vector2 (..))
import Godot.Enums.K (Key)
import Godot.Enums.M (MouseButton)
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.R (RenderingDeviceDriverResource (..))
import Godot.Kinds.I (InputEventKind (..), inputEventKind)
import Godot.Member (arg, noMore)
import Godot.Signal (ObjectSignal, declare, emit)
import qualified Godot.Signal as Signal
import Godot.Utility (gdPrint)
import Godot.ValueType (int)
import Godot.Variant (Variant (VariantString))
import Godot.Virtuals.N (nodeVirtualExitTree, nodeVirtualInput, nodeVirtualProcess)
import System.Environment (lookupEnv)
import UnliftIO.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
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
  { viewTexture :: Texture2DRD,
    viewSize :: (Int, Int),
    viewRing :: Maybe Ring
  }

type WindowId = Int

-- | A window of a client.
data Window = Window
  { windowId :: WindowId,
    windowToplevel :: Ptr Toplevel,
    windowSurface :: Ptr Surface,
    -- | The sprite which shows the window, while it is mapped
    windowSprite :: Maybe Sprite2D,
    windowView :: Maybe View,
    -- | The latest buffer of the client, held until it has been copied. wlroots
    -- lets go of it by itself right after the commit.
    windowBuffer :: Maybe (Ptr Buffer),
    -- | The DMA-BUF which the GPU reads now, kept locked until a newer one takes its
    -- place and the frames which may still read it are over
    windowShown :: Maybe (Ptr Buffer),
    -- | The DMA-BUFs of the client which have been made images, by buffer. A client
    -- hands over the same few buffers again and again.
    windowImports :: [(Ptr Buffer, Imported, Listener)],
    -- | Whether the sprite has the material which makes it opaque
    windowOpaque :: Bool,
    -- | The frames to wait before copying a DMA-BUF again, because copying the memory
    -- of a GPU through the CPU is slow and must not hold up the game
    windowCooldown :: Int,
    -- | Whether the client has committed something which is not shown yet
    windowDirty :: Bool,
    windowListeners :: [Listener]
  }

-- | A window which has not been shown yet.
newWindow :: WindowId -> Ptr Toplevel -> Ptr Surface -> [Listener] -> Window
newWindow identifier toplevel surface =
  Window identifier toplevel surface Nothing Nothing Nothing Nothing [] False 0 False

-- | What changes while the compositor runs.
data State = State
  { shellListener :: Maybe Listener,
    -- | The material which makes a sprite opaque, made when it is first needed
    opaqueMaterial :: Maybe ShaderMaterial,
    -- | The windows in the order they are stacked, the front one last
    windows :: [Window],
    nextId :: WindowId,
    -- | The window with the keyboard focus
    focused :: Maybe WindowId,
    -- | The window with the pointer
    hovered :: Maybe WindowId,
    -- | Milliseconds since the node was ready
    clock :: Word32,
    -- | Whether the GPU of Godot has taken the DMA-BUFs so far. When it has not,
    -- they are copied through the CPU.
    importWorks :: Bool,
    -- | The size which the clients have been told
    outputSize :: (Int, Int)
  }

-- | The compositor of one node.
data World = World
  { parent :: Self,
    presenter :: Presenter,
    display :: Ptr Display,
    loop :: Ptr EventLoop,
    seat :: Ptr Seat,
    keyboard :: Ptr Keyboard,
    -- | Whether DMA-BUFs are always copied (GDCOMPOSITOR_DMABUF=copy), which is a
    -- way to find out whether the import is at fault
    copyOnly :: Bool,
    -- | Makes the output which tells the clients how large the screen is
    backend :: Ptr Backend,
    output :: Maybe (Ptr Output),
    state :: IORef State
  }

-- | The state of one @GdCompositor@ node: its compositor, until the node leaves
-- the tree.
data Phase
  = Running World
  | Stopped

readState :: (MonadIO m) => World -> m State
readState = readIORef . state

modifyState :: (MonadIO m) => World -> (State -> State) -> m ()
modifyState w = modifyIORef' (state w)

findWindow :: WindowId -> [Window] -> Maybe Window
findWindow identifier = find ((== identifier) . windowId)

-- | Runs the action with the window as it is now, if it still exists.
withWindow :: (MonadIO m) => World -> WindowId -> (Window -> m ()) -> m ()
withWindow w identifier action = readState w >>= mapM_ action . findWindow identifier . windows

modifyWindow :: (MonadIO m) => World -> WindowId -> (Window -> Window) -> m ()
modifyWindow w identifier f = modifyState w $ \s ->
  s {windows = [if windowId window == identifier then f window else window | window <- windows s]}

-- | Changes the window and returns what the change yields from the window as it
-- was. Nothing if the window is gone.
takeFromWindow :: (MonadIO m) => World -> WindowId -> (Window -> (Window, a)) -> m (Maybe a)
takeFromWindow w identifier f = atomicModifyIORef' (state w) $ \s ->
  case findWindow identifier (windows s) of
    Nothing -> (s, Nothing)
    Just window ->
      let (changed, result) = f window
       in (s {windows = [if windowId other == identifier then changed else other | other <- windows s]}, Just result)

-- Class -----------------------------------------------------------------------

-- | The type of the @GdCompositor@ node, which ends the list of the classes it
-- is derived from, so that its signals cannot be emitted on other nodes.
data GdCompositorTag sub

type Self = Obj (ObjectTag (NodeTag (CanvasItemTag (Node2DTag (GdCompositorTag ())))))

type CompositorSignal sub f = ObjectSignal (ObjectTag (NodeTag (CanvasItemTag (Node2DTag (GdCompositorTag sub))))) f

-- | Emitted when a window is shown, with its number.
windowOpened :: CompositorSignal sub (Int64 -> GodotM ())
windowOpened = Signal.signal "window_opened" (arg "window" int noMore)

-- | Emitted when the client of a window destroys it, with its number.
windowClosed :: CompositorSignal sub (Int64 -> GodotM ())
windowClosed = Signal.signal "window_closed" (arg "window" int noMore)

-- | The class registered as @GdCompositor@, derived from @Node2D@.
gdCompositor :: ClassSpec Phase
gdCompositor =
  ClassSpec
    { thisClass = extensionClass "GdCompositor" node2DClass asNode2D,
      lifecycle = AtReady (fmap Running . start),
      virtuals =
        [ virtual nodeVirtualProcess $ \ref delta -> running ref (process delta),
          virtual nodeVirtualInput $ \ref event -> running ref (forM_ event . flip input),
          virtual nodeVirtualExitTree $ \ref -> updateState ref (Stopped,) >>= whileRunning stop
        ],
      methods = [],
      signals = [declare windowOpened, declare windowClosed]
    }

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []

-- Life cycle ------------------------------------------------------------------

-- | Runs the action while the compositor runs.
running :: Ref Phase -> (World -> GodotM ()) -> GodotM ()
running ref action = getState ref >>= whileRunning action

whileRunning :: (World -> GodotM ()) -> Phase -> GodotM ()
whileRunning action current = case current of
  Running w -> action w
  Stopped -> pure ()

-- | The device of the GPU which Godot renders with. The images of the windows are
-- made on it, so the renderer has to be one which uses it (Forward+ or Mobile).
presenterOf :: GodotM Presenter
presenterOf = do
  server <- renderingServerSingleton
  found <- renderingServerGetRenderingDevice server
  device <- case found of
    Just available -> pure available
    Nothing -> fail "The compositor needs a Vulkan renderer (Forward+ or Mobile): Godot has no RenderingDevice"
  let handle index = intPtrToPtr . fromIntegral <$> renderingDeviceGetDriverResource device index (RID 0) 0
  vkDevice <- handle RenderingDeviceDriverResourceVulkanDevice
  vkPhysical <- handle RenderingDeviceDriverResourceVulkanPhysicalDevice
  vkInstance <- handle RenderingDeviceDriverResourceVulkanInstance
  failure <- initVulkan vkInstance vkPhysical vkDevice
  forM_ failure $ \code ->
    fail ("Vulkan could not be set up (code " ++ show code ++ ")")
  newPresenter device

-- | The globals of the DMA-BUFs, if the GPU takes them. Clients which draw with
-- the GPU hand over their buffers as they are then. If it does not, they draw in
-- shared memory instead. Returns whether it does.
offerDmabuf :: Ptr Display -> GodotM Bool
offerDmabuf displayPtr = do
  probe <- probeDmabuf
  node <- renderNode
  offered <- case probe of
    Right () | node /= 0 -> (/= nullPtr) <$> linuxDmabufCreate displayPtr node
    _ -> pure False
  unless offered $ say ("[gdcompositor] " ++ reason probe ++ "; clients draw in shared memory")
  pure (isRight probe)
  where
    reason = either (\code -> "This GPU does not take DMA-BUFs (code " ++ show code ++ ")") (const "There is no DRM render node, so DMA-BUFs are not offered")

start :: Self -> GodotM World
start object = do
  presenterValue <- presenterOf
  displayPtr <- displayCreate
  -- Without a renderer the compositor keeps the buffers of the clients as they
  -- are, and the program reads them itself.
  _ <- compositorCreate displayPtr 6 nullPtr
  _ <- shmCreate displayPtr
  takesDmabuf <- offerDmabuf displayPtr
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
  size <- viewportSize object
  backendPtr <- headlessBackendCreate displayPtr
  _ <- backendStart backendPtr
  madeOutput <- uncurry (outputCreate backendPtr displayPtr) size
  when (isNothing madeOutput) $
    say "[gdcompositor] Could not make an output; clients which need one will not start"
  mode <- liftIO (lookupEnv "GDCOMPOSITOR_DMABUF")
  when (mode == Just "copy") $
    say "[gdcompositor] GDCOMPOSITOR_DMABUF=copy: DMA-BUFs are copied through the CPU, not imported"
  stateRef <- newIORef (State Nothing Nothing [] 0 Nothing Nothing 0 takesDmabuf size)
  let created = World object presenterValue displayPtr loopPtr seatPtr keyboardPtr (mode == Just "copy") backendPtr madeOutput stateRef
  signal <- xdgShellNewToplevel shell
  listener <- listen signal (newToplevel created)
  modifyState created (\s -> s {shellListener = Just listener})
  say $ case socket of
    Just name -> "[gdcompositor] Listening on " ++ name ++ ". Start a client with WAYLAND_DISPLAY=" ++ name
    Nothing -> "[gdcompositor] Could not open a Wayland socket (is XDG_RUNTIME_DIR set?)"
  pure created

-- | Stops listening before anything is destroyed, so that nothing calls back into
-- the scene while it is being freed.
stop :: World -> GodotM ()
stop w = do
  s <- readState w
  mapM_ unlisten (shellListener s)
  forM_ (windows s) $ \window -> do
    mapM_ unlisten (windowListeners window)
    dropView w (windowId window)
  -- The images and the locks on the buffers go once the GPU is done with them,
  -- while the buffers still have their clients
  drainGraveyard (presenter w)
  keyboardDestroy (keyboard w)
  backendDestroy (backend w)
  displayDestroyClients (display w)
  displayDestroy (display w)

process :: Double -> World -> GodotM ()
process delta w = do
  modifyState w (\s -> s {clock = clock s + round (delta * 1000)})
  syncOutput w
  _ <- eventLoopDispatch (loop w) 0
  ws <- windows <$> readState w
  visible <- visibleWindows w ws
  forM_ visible $ \identifier -> withWindow w identifier $ \window -> do
    mapped <- surfaceMapped (windowSurface window)
    -- A window which cannot be seen gets neither its pixels nor a frame, so its
    -- client stops drawing until it can be seen again
    when mapped $ do
      upload w identifier
      -- Lets the client draw its next frame
      surfaceSendFrameDone (windowSurface window)
  -- Frees what is due first, so that the clients hear of the buffers which are
  -- released now in the same flush
  advanceFrame (presenter w)
  displayFlushClients (display w)

-- Windows ---------------------------------------------------------------------

newToplevel :: World -> Ptr Toplevel -> GodotM ()
newToplevel w toplevel = do
  surface <- toplevelSurface toplevel
  identifier <- atomicModifyIORef' (state w) (\s -> (s {nextId = nextId s + 1}, nextId s))
  let on source action = source >>= \signal -> listen signal (\(_ :: Ptr ()) -> action)
  listeners <-
    sequence
      [ on (surfaceCommit surface) (onCommit w identifier),
        on (surfaceMap surface) (onMap w identifier),
        on (surfaceUnmap surface) (onUnmap w identifier),
        on (toplevelDestroy toplevel) (onDestroy w identifier)
      ]
  modifyState w (\s -> s {windows = windows s ++ [newWindow identifier toplevel surface listeners]})

onCommit :: World -> WindowId -> GodotM ()
onCommit w identifier = withWindow w identifier $ \window -> do
  initial <- toplevelInitialCommit (windowToplevel window)
  -- The first commit has to be answered with a configure event. 0 by 0 lets the
  -- client choose its size.
  if initial
    then toplevelSetSize (windowToplevel window) 0 0
    else do
      -- The images lack what the client has changed
      changed <- surfaceDamage (windowSurface window)
      forM_ changed $ \box ->
        modifyWindow w identifier $ \x ->
          x {windowView = fmap (\v -> v {viewRing = addDamage box <$> viewRing v}) (windowView x)}
      -- Hold the buffer, which wlroots lets go of after this commit
      current <- surfaceBuffer (windowSurface window)
      mapM_ bufferLock current
      releaseBuffer w identifier
      modifyWindow w identifier (\x -> x {windowBuffer = current, windowDirty = True})

onMap :: World -> WindowId -> GodotM ()
onMap w identifier = do
  sprite <- newSprite2D
  sprite2DSetCentered sprite False
  shown <- length . filter (isJust . windowSprite) . windows <$> readState w
  let offset = placement shown
  node2DSetPosition sprite (Vector2 offset offset)
  nodeAddChild (parent w) (Just sprite) False NodeInternalModeDisabled
  modifyWindow w identifier (\x -> x {windowSprite = Just sprite, windowDirty = True})
  focusWindow w identifier
  emit (parent w) windowOpened (fromIntegral identifier)

-- | The surface is no longer shown. The window may be mapped again.
onUnmap :: World -> WindowId -> GodotM ()
onUnmap w identifier = do
  sprite <- takeFromWindow w identifier (\x -> (x {windowSprite = Nothing}, windowSprite x))
  mapM_ (mapM_ nodeQueueFree) sprite
  dropView w identifier
  s <- readState w
  when (hovered s == Just identifier) $ do
    modifyState w (\x -> x {hovered = Nothing})
    pointerClearFocus (seat w)
  when (focused s == Just identifier) $ do
    modifyState w (\x -> x {focused = Nothing})
    keyboardClearFocus (seat w)
    -- The window below gets the focus
    below <- topmost (\x -> windowId x /= identifier && isJust (windowSprite x)) . windows <$> readState w
    mapM_ (focusWindow w . windowId) below

onDestroy :: World -> WindowId -> GodotM ()
onDestroy w identifier = do
  onUnmap w identifier
  emit (parent w) windowClosed (fromIntegral identifier)
  withWindow w identifier (mapM_ unlisten . windowListeners)
  modifyState w (\s -> s {windows = filter ((/= identifier) . windowId) (windows s)})

-- | Gives the focus to the window and brings it to the front.
focusWindow :: World -> WindowId -> GodotM ()
focusWindow w identifier = do
  s <- readState w
  unless (focused s == Just identifier) $
    forM_ (findWindow identifier (windows s)) $ \window -> do
      forM_ (focused s >>= (`findWindow` windows s)) $ \old ->
        toplevelSetActivated (windowToplevel old) False
      toplevelSetActivated (windowToplevel window) True
      keyboardEnter (keyboard w) (windowSurface window)
      modifyState w (\x -> x {focused = Just identifier})
  modifyState w (\x -> x {windows = raise ((== identifier) . windowId) (windows x)})
  ordered <- windows <$> readState w
  forM_ (zip [0 ..] ordered) $ \(level, other) ->
    mapM_ (`canvasItemSetZIndex` level) (windowSprite other)

-- | Gives up what the window shows: its images, the DMA-BUFs it has made images,
-- and the buffers it holds. The texture of its sprite stays, to be used again.
dropView :: World -> WindowId -> GodotM ()
dropView w identifier = do
  dropped <- takeFromWindow w identifier $ \x ->
    (x {windowView = Nothing, windowImports = [], windowOpaque = False}, (windowView x, windowImports x))
  forM_ dropped $ \(view, imports) -> do
    -- The texture of the sprite lets go of the images first, so that Godot has no
    -- views of them left to free when they are freed
    forM_ view $ \shown -> texture2DRDSetTextureRdRid (viewTexture shown) (RID 0)
    mapM_ (destroyRing (presenter w)) (view >>= viewRing)
    forgetImports w imports
  releaseBuffer w identifier
  releaseShown w identifier

forgetImports :: (MonadIO m) => World -> [(Ptr Buffer, Imported, Listener)] -> m ()
forgetImports w imports = forM_ imports $ \(_, imported, listener) -> do
  unlisten listener
  freeImported (presenter w) imported

-- | Lets go of the buffer which the window holds, so that the client may draw on
-- it again.
releaseBuffer :: (MonadIO m) => World -> WindowId -> m ()
releaseBuffer w identifier = do
  held <- takeFromWindow w identifier (\x -> (x {windowBuffer = Nothing}, windowBuffer x))
  mapM_ (mapM_ bufferUnlock) held

-- | Lets go of the DMA-BUF which the GPU reads, once Godot cannot be reading it
-- any more.
releaseShown :: (MonadIO m) => World -> WindowId -> m ()
releaseShown w identifier = do
  shown <- takeFromWindow w identifier (\x -> (x {windowShown = Nothing}, windowShown x))
  mapM_ (mapM_ (unlockLater (presenter w))) shown

-- | Shows what the client has committed.
upload :: World -> WindowId -> GodotM ()
upload w identifier = withWindow w identifier $ \window ->
  case (windowDirty window, windowSprite window, windowBuffer window) of
    (True, Just sprite, Just current) -> do
      attributes <- bufferDmabuf current
      done <- case attributes of
        Just dmabuf -> presentDmabuf w identifier sprite current dmabuf
        Nothing -> presentShared w identifier sprite current (bufferCopyBgra current) >> pure True
      -- A frame which cannot be shown yet is tried again with the next one
      when done $ modifyWindow w identifier (\x -> x {windowDirty = False})
    _ -> pure ()

-- | What the window shows now, if anything.
viewOf :: (MonadIO m) => World -> WindowId -> m (Maybe View)
viewOf w identifier = do
  s <- readState w
  pure (findWindow identifier (windows s) >>= windowView)

-- | The texture of the view, or a new one for the sprite, made when it first
-- shows something.
textureOf :: Maybe View -> Sprite2D -> GodotM Texture2DRD
textureOf view sprite = case view of
  Just current -> pure (viewTexture current)
  Nothing -> do
    created <- newTexture2DRD
    sprite2DSetTexture sprite (Just (asTexture2D created))
    pure created

-- | Makes the sprite show the first pixels of its texture, as many as the
-- window has. The texture of a DMA-BUF may be wider than that.
showRegion :: Sprite2D -> (Int, Int) -> GodotM ()
showRegion sprite (width, height) = do
  sprite2DSetRegionEnabled sprite True
  sprite2DSetRegionRect
    sprite
    (Rect2 (Vector2 0 0) (Vector2 (fromIntegral width) (fromIntegral height)))

-- | Shows a buffer whose pixels the CPU copies, given the copy: its damaged box
-- goes into the next image of the ring. That is a buffer in shared memory, or a
-- DMA-BUF which is not imported.
presentShared :: World -> WindowId -> Sprite2D -> Ptr Buffer -> (Ptr Word8 -> Int -> Box -> GodotM Bool) -> GodotM ()
presentShared w identifier sprite current copy = do
  size@(width, height) <- bufferSize current
  old <- viewOf w identifier
  ring <- case old >>= viewRing of
    Just existing | ringSize existing == size -> pure (Just existing)
    stale -> do
      mapM_ (destroyRing (presenter w)) stale
      newRing (presenter w) width height
  texture <- textureOf old sprite
  when (fmap viewSize old /= Just size || isNothing (old >>= viewRing)) $
    showRegion sprite size
  -- Pixels in shared memory are copied with an alpha of their own
  setOpaque w identifier sprite False
  written <- maybe (pure Nothing) (`writeRing` copy) ring
  forM_ written $ \(_, rid) -> texture2DRDSetTextureRdRid texture rid
  modifyWindow w identifier (\x -> x {windowView = Just (View texture size (maybe ring (Just . fst) written))})
  -- The pixels are in the image, so the client may have its buffer back
  releaseBuffer w identifier
  releaseShown w identifier

-- | Shows a DMA-BUF: the GPU reads the memory of the client, which is kept
-- locked while it does. If the GPU of Godot cannot take the buffer, or the import
-- is switched off, the pixels are copied through the CPU instead. Returns False
-- when the client has not finished drawing, so that the frame has to wait.
presentDmabuf :: World -> WindowId -> Sprite2D -> Ptr Buffer -> Dmabuf -> GodotM Bool
presentDmabuf w identifier sprite current attributes = do
  working <- importWorks <$> readState w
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
    -- is copied less often.
    copyDmabuf = do
      waiting <- takeFromWindow w identifier (\x -> (x {windowCooldown = max 0 (windowCooldown x - 1)}, windowCooldown x))
      if fromMaybe 0 waiting > 0
        then pure False
        else do
          began <- liftIO getMonotonicTimeNSec
          presentShared w identifier sprite current (dmabufCopyBgra attributes)
          end <- liftIO getMonotonicTimeNSec
          modifyWindow w identifier (\x -> x {windowCooldown = cooldownAfter (fromIntegral (end - began) / 1000000)})
          pure True
    importAndShow = do
      known <- maybe [] windowImports . findWindow identifier . windows <$> readState w
      imported <- case [imported | (buffer, imported, _) <- known, buffer == current] of
        found : _ -> pure (Just found)
        [] -> importBuffer (presenter w) attributes >>= either refused kept
      maybe copyDmabuf showImported imported
    refused reason = do
      say ("[gdcompositor] " ++ reason ++ "; DMA-BUFs are copied through the CPU from now on")
      modifyState w (\s -> s {importWorks = False})
      pure Nothing
    kept fresh = do
      signal <- bufferDestroy current
      listener <- listen signal (\(_ :: Ptr ()) -> forgetImport w identifier current)
      modifyWindow w identifier (\x -> x {windowImports = (current, fresh, listener) : windowImports x})
      pure (Just fresh)
    showImported image = do
      old <- viewOf w identifier
      -- The images in shared memory are not needed any more
      mapM_ (destroyRing (presenter w)) (old >>= viewRing)
      texture <- textureOf old sprite
      let size = (dmabufWidth attributes, dmabufHeight attributes)
      when (fmap viewSize old /= Just size || isJust (old >>= viewRing)) $
        showRegion sprite size
      texture2DRDSetTextureRdRid texture (importedTexture image)
      setOpaque w identifier sprite (importedOpaque image)
      -- The buffer is what the GPU reads now, and the lock which the window held
      -- passes to it. The one before it may go once the frames which could still
      -- read it are over, unless it is the same.
      previous <- takeFromWindow w identifier $ \x ->
        (x {windowView = Just (View texture size Nothing), windowShown = Just current, windowBuffer = Nothing}, windowShown x)
      forM_ (join previous) $ \before ->
        if before == current
          then bufferUnlock before
          else unlockLater (presenter w) before
      pure True

-- | The buffer has been destroyed, so the image which was made of it is not
-- needed any more.
forgetImport :: World -> WindowId -> Ptr Buffer -> GodotM ()
forgetImport w identifier buffer = do
  gone <- takeFromWindow w identifier $ \x ->
    let (destroyed, kept) = partition (\(candidate, _, _) -> candidate == buffer) (windowImports x)
     in (x {windowImports = kept}, destroyed)
  mapM_ (forgetImports w) gone

-- Input -----------------------------------------------------------------------

-- | The window under the position, the front one first, and the position in the
-- window.
windowAt :: World -> Vector2 -> GodotM (Maybe (Window, Double, Double))
windowAt w (Vector2 x y) = readState w >>= go . reverse . windows
  where
    go [] = pure Nothing
    go (window : rest) = case (windowSprite window, windowView window) of
      (Just sprite, Just view) -> do
        Vector2 left top <- node2DGetPosition sprite
        case inside (x, y) (left, top) (viewSize view) of
          Just (localX, localY) -> pure (Just (window, localX, localY))
          Nothing -> go rest
      _ -> go rest

input :: InputEvent -> World -> GodotM ()
input event w = do
  kind <- inputEventKind event
  time <- clock <$> readState w
  case kind of
    InputEventKindInputEventMouseMotion motion ->
      inputEventMouseGetPosition motion >>= pointerMoved w time
    InputEventKindInputEventMouseButton button -> do
      position <- inputEventMouseGetPosition button
      index <- inputEventMouseButtonGetButtonIndex button
      pressed <- inputEventIsPressed button
      pointerButton w time position index pressed
    InputEventKindInputEventKey key -> do
      code <- inputEventKeyGetPhysicalKeycode key
      pressed <- inputEventIsPressed key
      echo <- inputEventIsEcho key
      -- The client repeats keys by itself
      unless echo $ keyPressed w time code pressed
    _ -> pure ()
  -- What the clients are to hear of this goes out now, not with the next frame
  displayFlushClients (display w)

-- | The pointer has moved to the position, in the coordinates of the game.
pointerMoved :: World -> Word32 -> Vector2 -> GodotM ()
pointerMoved w time position = do
  found <- windowAt w position
  before <- hovered <$> readState w
  let now = fmap (\(window, _, _) -> windowId window) found
  modifyState w (\s -> s {hovered = now})
  case (pointerStep before now, found) of
    (Entered, Just (window, x, y)) -> do
      pointerNotifyEnter (seat w) (windowSurface window) x y
      pointerNotifyFrame (seat w)
    (Moved, Just (_, x, y)) -> do
      pointerNotifyMotion (seat w) time x y
      pointerNotifyFrame (seat w)
    (Left', _) -> pointerClearFocus (seat w)
    _ -> pure ()

pointerButton :: World -> Word32 -> Vector2 -> MouseButton -> Bool -> GodotM ()
pointerButton w time position index pressed = do
  pointerMoved w time position
  found <- windowAt w position
  -- A click gives the window the focus
  when pressed $ forM_ found $ \(window, _, _) -> focusWindow w (windowId window)
  over <- hovered <$> readState w
  when (isJust over) $
    case wheel index of
      Just (Scroll vertical value steps) -> when pressed $ do
        pointerNotifyAxis (seat w) time vertical value steps
        pointerNotifyFrame (seat w)
      Nothing -> forM_ (evdevButton index) $ \code -> do
        pointerNotifyButton (seat w) time code pressed
        pointerNotifyFrame (seat w)

keyPressed :: World -> Word32 -> Key -> Bool -> GodotM ()
keyPressed w time code pressed = do
  focus <- focused <$> readState w
  when (isJust focus) $
    forM_ (evdevKey code) $
      \linuxCode -> keyboardKey (keyboard w) time linuxCode pressed

-- Visibility ------------------------------------------------------------------

-- | The size in pixels of what the window shows, if it is known.
windowSize :: (MonadIO m) => Window -> m (Maybe (Int, Int))
windowSize window = case windowView window of
  Just view -> pure (Just (viewSize view))
  Nothing -> mapM bufferSize (windowBuffer window)

-- | Where the window is, in the coordinates of the game.
windowPlace :: Window -> GodotM (Maybe Rect)
windowPlace window = do
  size <- windowSize window
  case (windowSprite window, size) of
    (Just sprite, Just (width, height)) -> do
      Vector2 x y <- node2DGetPosition sprite
      pure (Just (Rect (realToFrac x) (realToFrac y) (fromIntegral width) (fromIntegral height)))
    _ -> pure Nothing

-- | The numbers of the windows which can be seen, given all of them in the order
-- they are stacked.
visibleWindows :: World -> [Window] -> GodotM [WindowId]
visibleWindows w ws = do
  Rect2 (Vector2 x y) (Vector2 width height) <- canvasItemGetViewportRect (parent w)
  entries <-
    forM ws $ \window ->
      (,) <$> windowPlace window <*> surfaceOpaque (windowSurface window)
  let screen = Rect (realToFrac x) (realToFrac y) (realToFrac width) (realToFrac height)
  pure [windowId window | (window, True) <- zip ws (seen screen entries)]

-- Materials -------------------------------------------------------------------

-- | Makes the sprite ignore the alpha of its texture, or not. A DMA-BUF of a
-- format without alpha has an unused byte where the alpha would be, and nothing
-- says what is in it.
setOpaque :: World -> WindowId -> Sprite2D -> Bool -> GodotM ()
setOpaque w identifier sprite wanted = do
  previous <- takeFromWindow w identifier (\x -> (x {windowOpaque = wanted}, windowOpaque x))
  when (previous == Just (not wanted)) $ do
    material <- if wanted then Just <$> opaqueMaterialOf w else pure Nothing
    canvasItemSetMaterial sprite (asMaterial <$> material)

opaqueMaterialOf :: World -> GodotM ShaderMaterial
opaqueMaterialOf w = do
  made <- opaqueMaterial <$> readState w
  case made of
    Just material -> pure material
    Nothing -> do
      shader <- newShader
      shaderSetCode shader "shader_type canvas_item;\nvoid fragment() { COLOR = vec4(texture(TEXTURE, UV).rgb, 1.0); }\n"
      material <- newShaderMaterial
      shaderMaterialSetShader material (Just shader)
      modifyState w (\s -> s {opaqueMaterial = Just material})
      pure material

-- Output ----------------------------------------------------------------------

-- | The size in pixels of the game which the node is in.
viewportSize :: Obj (ObjectTag (NodeTag (CanvasItemTag a))) -> GodotM (Int, Int)
viewportSize object = do
  Rect2 _ (Vector2 width height) <- canvasItemGetViewportRect object
  pure (screenSize width height)

-- | Tells the clients when the game has been given another size.
syncOutput :: World -> GodotM ()
syncOutput w = forM_ (output w) $ \made -> do
  size <- viewportSize (parent w)
  known <- outputSize <$> readState w
  when (size /= known) $ do
    changed <- uncurry (outputResize made) size
    when changed $ modifyState w (\s -> s {outputSize = size})
