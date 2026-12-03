-- | The @Tetris@ node: the whole game, drawn by the node itself with its labels
-- as children. The rules are in the modules below "Tetris"; this module reads
-- the events of the engine, passes the time on, and draws what "Tetris.View"
-- describes.
module Tetris
  ( tetris,
  )
where

import Control.Monad (forM, forM_, when, zipWithM_)
import Control.Monad.IO.Class (liftIO)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekElemOff)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, Virtual (Virtual), getState, peekDouble, updateState)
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
import Godot.Enumeration (fromRaw, toRaw)
import Godot.Enums.H (HorizontalAlignment (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Utility (gdPrint, gdRandi, gdRandomize)
import Godot.Variant (Variant (VariantString))
import System.Environment (lookupEnv)
import Tetris.Input (Raw (..))
import Tetris.Session
import Tetris.View

-- | State of one @Tetris@ node: the nodes which @_ready@ builds, and the session.
data Running = Running
  { self :: Object,
    labelNodes :: [Object],
    session :: Session
  }

-- | Changes the session and returns what the change yields.
change :: Ref Running -> (Session -> (Session, a)) -> GodotM a
change ref f = updateState ref $ \run ->
  let (next, result) = f (session run)
   in (run {session = next}, result)

-- | The class registered as @Tetris@, derived from @Node2D@.
tetris :: ClassSpec Running
tetris =
  ClassSpec
    { className = "Tetris",
      parentName = "Node2D",
      lifecycle = AtReady ready,
      virtuals =
        [ Virtual "_process" $ \ref arguments -> do
            delta <- peekDouble arguments
            process ref delta,
          Virtual "_input" input,
          Virtual "_draw" $ \ref _ -> draw ref
        ]
    }

-- Virtual methods -------------------------------------------------------------

ready :: Object -> GodotM Running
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
    labelSetHorizontalAlignment created HorizontalAlignmentCenter
    nodeAddChild node created False NodeInternalModeDisabled
    pure created

  when testing $ say "[SMOKE] Started."
  pure (Running node nodes first)

process :: Ref Running -> Double -> GodotM ()
process ref delta = do
  events <- change ref startFrame
  mapM_ send events
  texts <- change ref (takeTexts . advanceFrame delta)
  run <- getState ref
  forM_ texts $ zipWithM_ labelSetText (labelNodes run)
  canvasItemQueueRedraw (self run)
  forM_ (verdict (session run)) (finish (self run))

draw :: Ref Running -> GodotM ()
draw ref = do
  run <- getState ref
  forM_ (rects (game (session run))) $ \(Rect x y w h (Rgba r gr b a)) ->
    -- Filled, with the default width, not antialiased
    canvasItemDrawRect (self run) (Rect2 (Vector2 x y) (Vector2 w h)) (Color r gr b a) True (-1) False

-- | The events of the keyboard and of the gamepad.
input :: Ref Running -> Ptr (Ptr ()) -> GodotM ()
input ref arguments = do
  -- The argument points to the pointer to the event
  first <- liftIO (peekElemOff arguments 0)
  event <- borrowedObject <$> liftIO (peek (castPtr first :: Ptr (Ptr ())))
  raw <- rawOf event
  forM_ raw $ \event' -> change ref (\s -> (onEvent event' s, ()))

-- | What the game makes of an event of the engine, if anything.
rawOf :: Object -> GodotM (Maybe Raw)
rawOf event = do
  key <- objectIsClass event "InputEventKey"
  button <- objectIsClass event "InputEventJoypadButton"
  motion <- objectIsClass event "InputEventJoypadMotion"
  if key
    then Just <$> (RawKey . toRaw <$> inputEventKeyGetPhysicalKeycode event <*> inputEventIsPressed event <*> inputEventIsEcho event)
    else
      if button
        then Just <$> (RawButton . toRaw <$> inputEventJoypadButtonGetButtonIndex event <*> inputEventIsPressed event)
        else
          if motion
            then Just <$> (RawAxis . toRaw <$> inputEventJoypadMotionGetAxis event <*> inputEventJoypadMotionGetAxisValue event)
            else pure Nothing

-- Smoke test ------------------------------------------------------------------

-- | Sends an event of the script to the engine, as a real event of the devices.
send :: Raw -> GodotM ()
send raw = do
  singleton <- inputSingleton
  event <- case raw of
    RawKey code pressed _ -> do
      e <- newInputEventKey
      inputEventKeySetPhysicalKeycode e (fromRaw code)
      inputEventKeySetPressed e pressed
      pure e
    RawButton index pressed -> do
      e <- newInputEventJoypadButton
      inputEventJoypadButtonSetButtonIndex e (fromRaw index)
      inputEventJoypadButtonSetPressed e pressed
      pure e
    RawAxis axis value -> do
      e <- newInputEventJoypadMotion
      inputEventJoypadMotionSetAxis e (fromRaw axis)
      inputEventJoypadMotionSetAxisValue e value
      pure e
  inputParseInputEvent singleton event

-- | Prints the verdict and quits with its exit code.
finish :: Object -> (String, [(String, Bool)]) -> GodotM ()
finish node (summary, checks) = do
  say ("[SMOKE] " ++ summary)
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree node
  sceneTreeQuit tree (if all snd checks then 0 else 1)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
