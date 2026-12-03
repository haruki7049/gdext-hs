-- | The @Tetris@ node: the whole game, drawn by the node itself with its labels
-- as children. The rules are in the modules below "Tetris"; this module reads
-- the events of the engine, passes the time on, and draws what "Tetris.View"
-- describes.
module Tetris
  ( tetris,
  )
where

import Control.Monad (forM, forM_, unless, when, zipWithM_)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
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
import Tetris.Control
import Tetris.Game
import Tetris.Input (Raw (..))
import Tetris.Smoke (lastFrame, script)
import Tetris.View

-- | State of one @Tetris@ node.
data Node = Node
  { self :: Object,
    running :: IORef (Maybe Running)
  }

-- | What @_ready@ builds.
data Running = Running
  { game :: IORef Game,
    control :: IORef Control,
    labelNodes :: [Object],
    shownTexts :: IORef [String],
    -- | In the smoke test: the frame, the events received, and whether the game
    -- has been over and has started again
    smoke :: Maybe Smoke
  }

data Smoke = Smoke
  { frame :: IORef Int,
    received :: IORef Int,
    sawGameOver :: IORef Bool,
    sawRestart :: IORef Bool
  }

-- | The class registered as @Tetris@, derived from @Node2D@.
tetris :: ClassSpec Node
tetris =
  ClassSpec
    { className = "Tetris",
      parentName = "Node2D",
      newInstance = \object -> Node object <$> liftIO (newIORef Nothing),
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

  let first = newGame seed
  nodes <- forM (labels first) $ \label -> do
    created <- newLabel
    controlAddThemeFontSizeOverride created "font_size" (fromIntegral (labelSize label))
    controlAddThemeColorOverride created "font_color" (Color 0.92 0.94 1 1)
    controlSetPosition created (Vector2 (labelLeft label) (labelTop label)) False
    controlSetSize created (Vector2 (labelWidth label) 200) False
    -- HORIZONTAL_ALIGNMENT_CENTER
    labelSetHorizontalAlignment created 1
    nodeAddChild (self node) created False 0
    pure created

  testState <-
    if testing
      then Just <$> (Smoke <$> liftIO (newIORef 0) <*> liftIO (newIORef 0) <*> liftIO (newIORef False) <*> liftIO (newIORef False))
      else pure Nothing
  built <- Running <$> liftIO (newIORef first) <*> liftIO (newIORef newControl) <*> pure nodes <*> liftIO (newIORef []) <*> pure testState
  liftIO $ writeIORef (running node) (Just built)
  when testing $ say "[SMOKE] Started."

process :: Node -> Double -> GodotM ()
process node delta = do
  current <- liftIO (readIORef (running node))
  forM_ current $ \run -> do
    forM_ (smoke run) scriptedInput
    -- A long frame, such as the first one, must not make the pieces jump.
    let dt = min 0.1 delta
    (control', effects) <- advance dt <$> liftIO (readIORef (control run))
    liftIO $ writeIORef (control run) control'
    liftIO $ modifyIORef' (game run) (update dt . \g -> foldl (flip apply) g effects)
    liftIO (observe run)
    showTexts run
    canvasItemQueueRedraw (self node)
    forM_ (smoke run) $ \test -> do
      count <- liftIO (readIORef (frame test))
      when (count == lastFrame) $ finish node run test

-- | Writes the texts into the labels, when they changed.
showTexts :: Running -> GodotM ()
showTexts run = do
  g <- liftIO (readIORef (game run))
  let texts = map labelText (labels g)
  before <- liftIO (readIORef (shownTexts run))
  unless (before == texts) $ do
    zipWithM_ labelSetText (labelNodes run) texts
    liftIO $ writeIORef (shownTexts run) texts

draw :: Node -> GodotM ()
draw node = do
  current <- liftIO (readIORef (running node))
  forM_ current $ \run -> do
    g <- liftIO (readIORef (game run))
    forM_ (rects g) $ \(Rect x y w h (Rgba r gr b a)) ->
      -- Filled, with the default width, not antialiased
      canvasItemDrawRect (self node) (Rect2 (Vector2 x y) (Vector2 w h)) (Color r gr b a) True (-1) False

-- | The events of the keyboard and of the gamepad.
input :: Node -> Ptr (Ptr ()) -> GodotM ()
input node arguments = do
  current <- liftIO (readIORef (running node))
  forM_ current $ \run -> do
    -- The argument points to the pointer to the event
    first <- liftIO (peekElemOff arguments 0)
    event <- borrowedObject <$> liftIO (peek (castPtr first :: Ptr (Ptr ())))
    key <- objectIsClass event "InputEventKey"
    button <- objectIsClass event "InputEventJoypadButton"
    motion <- objectIsClass event "InputEventJoypadMotion"
    raw <-
      if key
        then Just <$> (RawKey <$> inputEventKeyGetPhysicalKeycode event <*> inputEventIsPressed event <*> inputEventIsEcho event)
        else
          if button
            then Just <$> (RawButton <$> inputEventJoypadButtonGetButtonIndex event <*> inputEventIsPressed event)
            else
              if motion
                then Just <$> (RawAxis <$> inputEventJoypadMotionGetAxis event <*> inputEventJoypadMotionGetAxisValue event)
                else pure Nothing
    forM_ raw $ \event' -> do
      forM_ (smoke run) $ \test -> liftIO $ modifyIORef' (received test) (+ 1)
      (control', effects) <- handle event' <$> liftIO (readIORef (control run))
      liftIO $ writeIORef (control run) control'
      liftIO $ modifyIORef' (game run) (\g -> foldl (flip apply) g effects)

-- Smoke test ------------------------------------------------------------------

-- | Sends the events of the script which belong to this frame to the engine, as
-- real events of the devices.
scriptedInput :: Smoke -> GodotM ()
scriptedInput test = do
  count <- liftIO (readIORef (frame test))
  liftIO $ writeIORef (frame test) (count + 1)
  forM_ [raw | (at, raw) <- script, at == count] $ \raw -> do
    inputSingleton' <- inputSingleton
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
    inputParseInputEvent inputSingleton' event

-- | Notes what happened in the game, for the verdict of the smoke test.
observe :: Running -> IO ()
observe run = forM_ (smoke run) $ \test -> do
  g <- readIORef (game run)
  when (phase g == GameOver) $ writeIORef (sawGameOver test) True
  over <- readIORef (sawGameOver test)
  when (over && phase g == Playing) $ writeIORef (sawRestart test) True

-- | Prints the verdict and quits with its exit code.
finish :: Node -> Running -> Smoke -> GodotM ()
finish node run test = do
  g <- liftIO (readIORef (game run))
  received' <- liftIO (readIORef (received test))
  over <- liftIO (readIORef (sawGameOver test))
  again <- liftIO (readIORef (sawRestart test))
  let expected = length script
      checks =
        [ ("every event reached _input", received' == expected),
          ("the game was over", over),
          ("a new game was started", again),
          ("the new game scored its hard drop", score g > 0)
        ]
  say ("[SMOKE] Events: " ++ show received' ++ "/" ++ show expected ++ ", score " ++ show (score g))
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree (self node)
  sceneTreeQuit tree (if all snd checks then 0 else 1)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
