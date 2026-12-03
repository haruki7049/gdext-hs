-- | The @Tetris@ node: the whole game, drawn by the node itself with its labels
-- as children. The rules are in the modules below "Tetris"; this module reads
-- the events of the engine, passes the time on, and draws what "Tetris.View"
-- describes.
module Tetris
  ( tetris,
  )
where

import Control.Monad (forM, forM_, join, when, zipWithM_)
import Control.Monad.IO.Class (liftIO)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekElemOff)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Classes.C
  ( canvasItemDrawRect,
    canvasItemQueueRedraw,
    controlAddThemeColorOverride,
    controlAddThemeFontSizeOverride,
    controlSetPosition,
    controlSetSize,
  )
import Godot.Classes.D
  ( displayServerSingleton,
    displayServerWindowSetTitle,
  )
import Godot.Classes.I
  ( inputEventIsEcho,
    inputEventIsPressed,
    inputEventJoypadButtonGetButtonIndex,
    inputEventJoypadButtonSetButtonIndex,
    inputEventJoypadButtonSetPressed,
    inputEventJoypadMotionGetAxis,
    inputEventJoypadMotionGetAxisValue,
    inputEventJoypadMotionSetAxis,
    inputEventJoypadMotionSetAxisValue,
    inputEventKeyGetPhysicalKeycode,
    inputEventKeySetPhysicalKeycode,
    inputEventKeySetPressed,
    inputParseInputEvent,
    inputSingleton,
    newInputEventJoypadButton,
    newInputEventJoypadMotion,
    newInputEventKey,
  )
import Godot.Classes.L (labelSetHorizontalAlignment, labelSetText, newLabel)
import Godot.Classes.N (nodeAddChild, nodeGetTree)
import Godot.Classes.O (objectIsClass)
import Godot.Classes.R (renderingServerSetDefaultClearColor, renderingServerSingleton)
import Godot.Classes.S (sceneTreeQuit)
import Godot.Core (Color (..), GodotM, Object, Rect2 (..), Vector2 (..), borrowedObject)
import Godot.Utility (gdPrint, gdRandi, gdRandomize)
import Godot.Variant (Variant (VariantString))
import System.Environment (lookupEnv)
import Tetris.Input (Raw (..))
import Tetris.Session
import Tetris.View
import UnliftIO.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)

-- | State of one @Tetris@ node.
data Node = Node
  { self :: Object,
    running :: IORef (Maybe Running)
  }

-- | What @_ready@ builds.
data Running = Running
  { labelNodes :: [Object],
    session :: Session
  }

-- | Changes the session, once @_ready@ has built it, and returns what the change
-- yields. Nothing of the state is held across calls into the engine, which may
-- call back into the node, as sending an event does.
change :: Node -> (Session -> (Session, a)) -> GodotM (Maybe a)
change node f = atomicModifyIORef' (running node) apply
  where
    apply Nothing = (Nothing, Nothing)
    apply (Just run) =
      let (next, result) = f (session run)
       in (Just run {session = next}, Just result)

-- | The class registered as @Tetris@, derived from @Node2D@.
tetris :: ClassSpec Node
tetris =
  ClassSpec
    { className = "Tetris",
      parentName = "Node2D",
      newInstance = \object -> Node object <$> newIORef Nothing,
      virtuals =
        [ Virtual "_ready" $ \node _ -> ready node,
          Virtual "_process" $ \node arguments -> do
            delta <- peekDouble arguments
            process node delta,
          Virtual "_input" $ \node arguments -> input node arguments,
          Virtual "_draw" $ \node _ -> draw node
        ]
    }

-- Virtual methods -------------------------------------------------------------

ready :: Node -> GodotM ()
ready node = do
  gdRandomize
  -- Only the value 1 turns it on, as TETRIS_SMOKE=0 or an empty one does not mean it.
  testing <- (== Just "1") <$> liftIO (lookupEnv "TETRIS_SMOKE")
  -- A fixed seed makes the smoke test the same every time.
  seed <- if testing then pure 12345 else fromIntegral <$> gdRandi
  displayServer <- displayServerSingleton
  displayServerWindowSetTitle displayServer "example-tetris: Tetris in Haskell" 0
  renderingServer <- renderingServerSingleton
  let Rgba r g b a = background
  renderingServerSetDefaultClearColor renderingServer (Color r g b a)

  let first = newSession testing seed
  nodes <- forM (labels (game first)) $ \label -> do
    created <- newLabel
    controlAddThemeFontSizeOverride created "font_size" (fromIntegral (labelSize label))
    controlAddThemeColorOverride created "font_color" (Color 0.92 0.94 1 1)
    controlSetPosition created (Vector2 (labelLeft label) (labelTop label)) False
    controlSetSize created (Vector2 (labelWidth label) 200) False
    -- HORIZONTAL_ALIGNMENT_CENTER
    labelSetHorizontalAlignment created 1
    nodeAddChild (self node) created False 0
    pure created

  writeIORef (running node) (Just (Running nodes first))
  when testing $ say "[SMOKE] Started."

process :: Node -> Double -> GodotM ()
process node delta = do
  events <- change node startFrame
  mapM_ (mapM_ send) events
  texts <- change node (takeTexts . advanceFrame delta)
  current <- readIORef (running node)
  forM_ current $ \run -> do
    forM_ (join texts) $ zipWithM_ labelSetText (labelNodes run)
    canvasItemQueueRedraw (self node)
    forM_ (verdict (session run)) (finish node)

draw :: Node -> GodotM ()
draw node = do
  current <- readIORef (running node)
  forM_ current $ \run ->
    forM_ (rects (game (session run))) $ \(Rect x y w h (Rgba r gr b a)) ->
      -- Filled, with the default width, not antialiased
      canvasItemDrawRect (self node) (Rect2 (Vector2 x y) (Vector2 w h)) (Color r gr b a) True (-1) False

-- | The events of the keyboard and of the gamepad.
input :: Node -> Ptr (Ptr ()) -> GodotM ()
input node arguments = do
  -- The argument points to the pointer to the event
  first <- liftIO (peekElemOff arguments 0)
  event <- borrowedObject <$> liftIO (peek (castPtr first :: Ptr (Ptr ())))
  raw <- rawOf event
  forM_ raw $ \event' -> change node (\s -> (onEvent event' s, ()))

-- | What the game makes of an event of the engine, if anything.
rawOf :: Object -> GodotM (Maybe Raw)
rawOf event = do
  key <- objectIsClass event "InputEventKey"
  button <- objectIsClass event "InputEventJoypadButton"
  motion <- objectIsClass event "InputEventJoypadMotion"
  if key
    then Just <$> (RawKey <$> inputEventKeyGetPhysicalKeycode event <*> inputEventIsPressed event <*> inputEventIsEcho event)
    else
      if button
        then Just <$> (RawButton <$> inputEventJoypadButtonGetButtonIndex event <*> inputEventIsPressed event)
        else
          if motion
            then Just <$> (RawAxis <$> inputEventJoypadMotionGetAxis event <*> inputEventJoypadMotionGetAxisValue event)
            else pure Nothing

-- Smoke test ------------------------------------------------------------------

-- | Sends an event of the script to the engine, as a real event of the devices.
send :: Raw -> GodotM ()
send raw = do
  singleton <- inputSingleton
  event <- case raw of
    RawKey code pressed _ -> do
      e <- newInputEventKey
      inputEventKeySetPhysicalKeycode e code
      inputEventKeySetPressed e pressed
      pure e
    RawButton index pressed -> do
      e <- newInputEventJoypadButton
      inputEventJoypadButtonSetButtonIndex e index
      inputEventJoypadButtonSetPressed e pressed
      pure e
    RawAxis axis value -> do
      e <- newInputEventJoypadMotion
      inputEventJoypadMotionSetAxis e axis
      inputEventJoypadMotionSetAxisValue e value
      pure e
  inputParseInputEvent singleton event

-- | Prints the verdict and quits with its exit code.
finish :: Node -> (String, [(String, Bool)]) -> GodotM ()
finish node (summary, checks) = do
  say ("[SMOKE] " ++ summary)
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree (self node)
  sceneTreeQuit tree (if all snd checks then 0 else 1)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
