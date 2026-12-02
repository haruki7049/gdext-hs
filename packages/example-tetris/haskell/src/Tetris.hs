-- | The @Tetris@ node: the whole game, drawn by the node itself with its labels
-- as children. The rules are in the modules below "Tetris"; this module reads
-- the events of the engine, passes the time on, and draws what "Tetris.View"
-- describes.
module Tetris
  ( tetris,
  )
where

import Control.Monad (forM, forM_, unless, when, zipWithM_)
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
import Godot.Core (Color (..), Context, Object, Rect2 (..), Vector2 (..), borrowedObject)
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
tetris :: Context -> ClassSpec Node
tetris ctx =
  ClassSpec
    { className = "Tetris",
      parentName = "Node2D",
      newInstance = \object -> Node object <$> newIORef Nothing,
      virtuals =
        [ Virtual "_ready" $ \node _ -> ready ctx node,
          Virtual "_process" $ \node arguments -> do
            delta <- peekDouble arguments
            process ctx node delta,
          Virtual "_input" $ \node arguments -> input ctx node arguments,
          Virtual "_draw" $ \node _ -> draw ctx node
        ]
    }

-- Virtual methods -------------------------------------------------------------

ready :: Context -> Node -> IO ()
ready ctx node = do
  gdRandomize ctx
  -- Only the value 1 turns it on, as TETRIS_SMOKE=0 or an empty one does not mean it.
  testing <- (== Just "1") <$> lookupEnv "TETRIS_SMOKE"
  -- A fixed seed makes the smoke test the same every time.
  seed <- if testing then pure 12345 else fromIntegral <$> gdRandi ctx
  displayServer <- displayServerSingleton ctx
  displayServerWindowSetTitle ctx displayServer "example-tetris: Tetris in Haskell" 0
  renderingServer <- renderingServerSingleton ctx
  let Rgba r g b a = background
  renderingServerSetDefaultClearColor ctx renderingServer (Color r g b a)

  let first = newGame seed
  nodes <- forM (labels first) $ \label -> do
    created <- newLabel ctx
    controlAddThemeFontSizeOverride ctx created "font_size" (fromIntegral (labelSize label))
    controlAddThemeColorOverride ctx created "font_color" (Color 0.92 0.94 1 1)
    controlSetPosition ctx created (Vector2 (labelLeft label) (labelTop label)) False
    controlSetSize ctx created (Vector2 (labelWidth label) 200) False
    -- HORIZONTAL_ALIGNMENT_CENTER
    labelSetHorizontalAlignment ctx created 1
    nodeAddChild ctx (self node) created False 0
    pure created

  testState <-
    if testing
      then Just <$> (Smoke <$> newIORef 0 <*> newIORef 0 <*> newIORef False <*> newIORef False)
      else pure Nothing
  built <- Running <$> newIORef first <*> newIORef newControl <*> pure nodes <*> newIORef [] <*> pure testState
  writeIORef (running node) (Just built)
  when testing $ say ctx "[SMOKE] Started."

process :: Context -> Node -> Double -> IO ()
process ctx node delta = do
  current <- readIORef (running node)
  forM_ current $ \run -> do
    forM_ (smoke run) (scriptedInput ctx)
    -- A long frame, such as the first one, must not make the pieces jump.
    let dt = min 0.1 delta
    (control', effects) <- advance dt <$> readIORef (control run)
    writeIORef (control run) control'
    modifyIORef' (game run) (update dt . \g -> foldl (flip apply) g effects)
    observe run
    showTexts ctx run
    canvasItemQueueRedraw ctx (self node)
    forM_ (smoke run) $ \test -> do
      count <- readIORef (frame test)
      when (count == lastFrame) $ finish ctx node run test

-- | Writes the texts into the labels, when they changed.
showTexts :: Context -> Running -> IO ()
showTexts ctx run = do
  g <- readIORef (game run)
  let texts = map labelText (labels g)
  before <- readIORef (shownTexts run)
  unless (before == texts) $ do
    zipWithM_ (labelSetText ctx) (labelNodes run) texts
    writeIORef (shownTexts run) texts

draw :: Context -> Node -> IO ()
draw ctx node = do
  current <- readIORef (running node)
  forM_ current $ \run -> do
    g <- readIORef (game run)
    forM_ (rects g) $ \(Rect x y w h (Rgba r gr b a)) ->
      -- Filled, with the default width, not antialiased
      canvasItemDrawRect ctx (self node) (Rect2 (Vector2 x y) (Vector2 w h)) (Color r gr b a) True (-1) False

-- | The events of the keyboard and of the gamepad.
input :: Context -> Node -> Ptr (Ptr ()) -> IO ()
input ctx node arguments = do
  current <- readIORef (running node)
  forM_ current $ \run -> do
    -- The argument points to the pointer to the event
    first <- peekElemOff arguments 0
    event <- borrowedObject <$> peek (castPtr first :: Ptr (Ptr ()))
    key <- objectIsClass ctx event "InputEventKey"
    button <- objectIsClass ctx event "InputEventJoypadButton"
    motion <- objectIsClass ctx event "InputEventJoypadMotion"
    raw <-
      if key
        then Just <$> (RawKey <$> inputEventKeyGetPhysicalKeycode ctx event <*> inputEventIsPressed ctx event <*> inputEventIsEcho ctx event)
        else
          if button
            then Just <$> (RawButton <$> inputEventJoypadButtonGetButtonIndex ctx event <*> inputEventIsPressed ctx event)
            else
              if motion
                then Just <$> (RawAxis <$> inputEventJoypadMotionGetAxis ctx event <*> inputEventJoypadMotionGetAxisValue ctx event)
                else pure Nothing
    forM_ raw $ \event' -> do
      forM_ (smoke run) $ \test -> modifyIORef' (received test) (+ 1)
      (control', effects) <- handle event' <$> readIORef (control run)
      writeIORef (control run) control'
      modifyIORef' (game run) (\g -> foldl (flip apply) g effects)

-- Smoke test ------------------------------------------------------------------

-- | Sends the events of the script which belong to this frame to the engine, as
-- real events of the devices.
scriptedInput :: Context -> Smoke -> IO ()
scriptedInput ctx test = do
  count <- readIORef (frame test)
  writeIORef (frame test) (count + 1)
  forM_ [raw | (at, raw) <- script, at == count] $ \raw -> do
    inputSingleton' <- inputSingleton ctx
    event <- case raw of
      RawKey code pressed _ -> do
        e <- newInputEventKey ctx
        inputEventKeySetPhysicalKeycode ctx e code
        inputEventKeySetPressed ctx e pressed
        pure e
      RawButton index pressed -> do
        e <- newInputEventJoypadButton ctx
        inputEventJoypadButtonSetButtonIndex ctx e index
        inputEventJoypadButtonSetPressed ctx e pressed
        pure e
      RawAxis axis value -> do
        e <- newInputEventJoypadMotion ctx
        inputEventJoypadMotionSetAxis ctx e axis
        inputEventJoypadMotionSetAxisValue ctx e value
        pure e
    inputParseInputEvent ctx inputSingleton' event

-- | Notes what happened in the game, for the verdict of the smoke test.
observe :: Running -> IO ()
observe run = forM_ (smoke run) $ \test -> do
  g <- readIORef (game run)
  when (phase g == GameOver) $ writeIORef (sawGameOver test) True
  over <- readIORef (sawGameOver test)
  when (over && phase g == Playing) $ writeIORef (sawRestart test) True

-- | Prints the verdict and quits with its exit code.
finish :: Context -> Node -> Running -> Smoke -> IO ()
finish ctx node run test = do
  g <- readIORef (game run)
  received' <- readIORef (received test)
  over <- readIORef (sawGameOver test)
  again <- readIORef (sawRestart test)
  let expected = length script
      checks =
        [ ("every event reached _input", received' == expected),
          ("the game was over", over),
          ("a new game was started", again),
          ("the new game scored its hard drop", score g > 0)
        ]
  say ctx ("[SMOKE] Events: " ++ show received' ++ "/" ++ show expected ++ ", score " ++ show (score g))
  forM_ checks $ \(name, ok) -> say ctx ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  say ctx (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree ctx (self node)
  sceneTreeQuit ctx tree (if all snd checks then 0 else 1)

say :: Context -> String -> IO ()
say ctx text = gdPrint ctx (VariantString text) []
