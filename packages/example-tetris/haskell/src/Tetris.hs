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
import Data.Int (Int64)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, updateState, virtual)
import Godot.ClassTags (node2DClass)
import Godot.ClassTypes (CanvasItemTag, InputEvent, Node2DTag, NodeTag, asInputEvent, asNode2D)
import qualified Godot.ClassTypes as Engine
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
import Godot.Classes.R (renderingServerSetDefaultClearColor, renderingServerSingleton)
import Godot.Classes.S (sceneTreeQuit)
import Godot.Core (Color (..), GodotM, Obj, ObjectTag, Rect2 (..), Vector2 (..))
import Godot.Enums.H (HorizontalAlignment (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Kinds.I (InputEventKind (..), inputEventKind)
import Godot.Member (Method, arg, method, noMore, returns)
import Godot.Signal (ObjectSignal, declare, emit, signal)
import Godot.Utility (gdPrint, gdRandi, gdRandomize)
import Godot.ValueType (int)
import Godot.Variant (Variant (VariantString))
import Godot.Virtuals.C (canvasItemVirtualDraw)
import Godot.Virtuals.N (nodeVirtualInput, nodeVirtualProcess)
import System.Environment (lookupEnv)
import Tetris.Game (Game (..), Phase (..))
import Tetris.Input (Raw (..))
import Tetris.Session
import Tetris.View

-- | The type of the @Tetris@ node, which ends the list of the classes it is
-- derived from, so that its signal cannot be emitted on other nodes.
data TetrisTag sub

type Self = Obj (ObjectTag (NodeTag (CanvasItemTag (Node2DTag (TetrisTag ())))))

-- | Emitted once when a game is over, with its score.
gameOver :: ObjectSignal (ObjectTag (NodeTag (CanvasItemTag (Node2DTag (TetrisTag sub))))) (Int64 -> GodotM ())
gameOver = signal "game_over" (arg "score" int noMore)

-- | The score of the game which is being played, for scripts.
scoreMethod :: Method Running
scoreMethod = method "get_score" (returns int) $ \ref -> do
  run <- getState ref
  pure (fromIntegral (score (game (session run))))

-- | State of one @Tetris@ node: the nodes which @_ready@ builds, and the session.
data Running = Running
  { self :: Self,
    labelNodes :: [Engine.Label],
    session :: Session,
    -- | Whether the end of the present game has been announced
    announced :: Bool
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
    { thisClass = extensionClass "Tetris" node2DClass asNode2D,
      lifecycle = AtReady ready,
      virtuals =
        [ virtual nodeVirtualProcess process,
          virtual nodeVirtualInput input,
          virtual canvasItemVirtualDraw draw
        ],
      methods = [scoreMethod],
      signals = [declare gameOver]
    }

-- Virtual methods -------------------------------------------------------------

ready :: Self -> GodotM Running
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
    nodeAddChild node (Just created) False NodeInternalModeDisabled
    pure created

  when testing $ say "[SMOKE] Started."
  pure (Running node nodes first False)

process :: Ref Running -> Double -> GodotM ()
process ref delta = do
  events <- change ref startFrame
  mapM_ send events
  texts <- change ref (takeTexts . advanceFrame delta)
  run <- getState ref
  forM_ texts $ zipWithM_ labelSetText (labelNodes run)
  canvasItemQueueRedraw (self run)
  forM_ (verdict (session run)) (finish (self run))
  announceEnd ref

-- | Emits 'gameOver' once for every game which ends.
announceEnd :: Ref Running -> GodotM ()
announceEnd ref = do
  run <- getState ref
  let over = phase (game (session run)) == GameOver
  when (over /= announced run) $ do
    updateState ref (\old -> (old {announced = over}, ()))
    when over $ emit (self run) gameOver (fromIntegral (score (game (session run))))

draw :: Ref Running -> GodotM ()
draw ref = do
  run <- getState ref
  forM_ (rects (game (session run))) $ \(Rect x y w h (Rgba r gr b a)) ->
    -- Filled, with the default width, not antialiased
    canvasItemDrawRect (self run) (Rect2 (Vector2 x y) (Vector2 w h)) (Color r gr b a) True (-1) False

-- | The events of the keyboard and of the gamepad.
input :: Ref Running -> Maybe InputEvent -> GodotM ()
input ref event = do
  raw <- maybe (pure Nothing) rawOf event
  forM_ raw $ \event' -> change ref (\s -> (onEvent event' s, ()))

-- | What the game makes of an event of the engine, if anything.
rawOf :: InputEvent -> GodotM (Maybe Raw)
rawOf event = do
  kind <- inputEventKind event
  case kind of
    InputEventKindInputEventKey key ->
      Just <$> (RawKey <$> inputEventKeyGetPhysicalKeycode key <*> inputEventIsPressed key <*> inputEventIsEcho key)
    InputEventKindInputEventJoypadButton button ->
      Just <$> (RawButton <$> inputEventJoypadButtonGetButtonIndex button <*> inputEventIsPressed button)
    InputEventKindInputEventJoypadMotion motion ->
      Just <$> (RawAxis <$> inputEventJoypadMotionGetAxis motion <*> inputEventJoypadMotionGetAxisValue motion)
    _ -> pure Nothing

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
      pure (asInputEvent e)
    RawButton index pressed -> do
      e <- newInputEventJoypadButton
      inputEventJoypadButtonSetButtonIndex e index
      inputEventJoypadButtonSetPressed e pressed
      pure (asInputEvent e)
    RawAxis axis value -> do
      e <- newInputEventJoypadMotion
      inputEventJoypadMotionSetAxis e axis
      inputEventJoypadMotionSetAxisValue e value
      pure (asInputEvent e)
  inputParseInputEvent singleton (Just event)

-- | Prints the verdict and quits with its exit code.
finish :: Self -> (String, [(String, Bool)]) -> GodotM ()
finish node (summary, checks) = do
  say ("[SMOKE] " ++ summary)
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree node
  forM_ tree $ \found -> sceneTreeQuit found (if all snd checks then 0 else 1)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
