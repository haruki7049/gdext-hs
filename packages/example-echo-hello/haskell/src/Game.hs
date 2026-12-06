-- | The @HelloEcho@ node: it greets with a label, assembles the word HELLO out
-- of polygons and lets it echo across the screen.
--
-- What to show is computed by pure functions, in the second half of the module.
-- The actions of the first half read and write the state and call the engine.
module Game
  ( helloEcho,
  )
where

import Control.Monad (forM, forM_, void)
import Data.Int (Int64)
import Data.List (intercalate)
import Game.Font (Cell (..))
import qualified Game.Font as Font
import Godot.Builtin.P (packedVector2ArrayNew, packedVector2ArrayPushBack)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, modifyState, virtual)
import Godot.ClassTags (node2DClass)
import Godot.ClassTypes (Control, Label, Node, Node2D, Polygon2D, Tween, asControl, asNode, asObject)
import Godot.Classes.C
  ( canvasItemDrawArc,
    canvasItemDrawCircle,
    canvasItemDrawLine,
    canvasItemDrawRect,
    canvasItemGetViewportRect,
    canvasItemQueueRedraw,
    canvasItemSetModulate,
    controlAddThemeColorOverride,
    controlAddThemeFontSizeOverride,
    controlSetPivotOffset,
    controlSetPosition,
    controlSetScale,
    controlSetSize,
  )
import Godot.Classes.D
  ( displayServerGetName,
    displayServerSingleton,
    displayServerWindowSetTitle,
  )
import Godot.Classes.E (engineGetFramesPerSecond, engineSingleton)
import Godot.Classes.L (labelSetHorizontalAlignment, labelSetText, newLabel)
import Godot.Classes.N
  ( node2DSetPosition,
    node2DSetRotation,
    node2DSetScale,
    nodeAddChild,
    nodeCreateTween,
    nodeGetChildCount,
    nodeGetTree,
    nodeSetName,
  )
import Godot.Classes.O (osGetName, osGetProcessorCount, osSingleton)
import Godot.Classes.P
  ( newPolygon2D,
    polygon2DSetAntialiased,
    polygon2DSetColor,
    polygon2DSetPolygon,
    propertyTweenerSetDelay,
    propertyTweenerSetEase,
    propertyTweenerSetTrans,
  )
import Godot.Classes.R
  ( renderingServerSetDefaultClearColor,
    renderingServerSingleton,
  )
import Godot.Classes.S (sceneTreeCreateTimer)
import Godot.Classes.T (tweenSetParallel, tweenTweenProperty)
import Godot.Core (Color (..), GodotM, Rect2 (..), Vector2 (..))
import Godot.Enums.H (HorizontalAlignment (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.T (TweenEaseType (..), TweenTransitionType (..))
import Godot.Signals.S (sceneTreeTimerSignalTimeout)
import Godot.Task (await, noArguments, startTask)
import Godot.Utility (gdPrint, gdRandfRange, gdRandomize)
import Godot.Variant (Variant (VariantString, VariantVector2))
import Godot.Virtuals.C (canvasItemVirtualDraw)
import Godot.Virtuals.N (nodeVirtualProcess)

-- State -----------------------------------------------------------------------

-- | State of one @HelloEcho@ node: what @_ready@ has built, and the time which
-- has passed since.
data Hello = Hello
  { self :: Node2D,
    scene :: Scene,
    clock :: Clock
  }

-- | What @_ready@ builds.
data Scene = Scene
  { screen :: Vector2,
    blockSize :: Float,
    blocks :: [Block],
    title :: Label
  }

data Block = Block
  { blockNode :: Polygon2D,
    blockPlacement :: Placement
  }

-- | Where a block belongs in the word.
data Placement = Placement
  { column :: Int,
    home :: Vector2
  }

-- | The time which has passed, in seconds.
newtype Clock = Clock
  { elapsed :: Double
  }

-- | The class registered as @HelloEcho@, derived from @Node2D@. The argument is
-- the version string of the running engine.
helloEcho :: String -> ClassSpec Hello
helloEcho version =
  ClassSpec
    { thisClass = extensionClass "HelloEcho" node2DClass id,
      lifecycle = AtReady (ready version),
      virtuals =
        [ virtual nodeVirtualProcess process,
          virtual canvasItemVirtualDraw draw
        ],
      methods = [],
      signals = []
    }

-- Virtual methods -------------------------------------------------------------

ready :: String -> Node2D -> GodotM Hello
ready version root = do
  gdRandomize
  displayServer <- displayServerSingleton
  -- The window 0 is the main one.
  displayServerWindowSetTitle displayServer "echo-hello: Hello from Haskell" 0
  renderingServer <- renderingServerSingleton
  renderingServerSetDefaultClearColor renderingServer backgroundColor

  Rect2 _ size@(Vector2 width _) <- canvasItemGetViewportRect root

  heading <- addLabel (asNode root) "Hello, Godot! (from Haskell)" 48 headingColor
  placeControl (asControl heading) (headingRect size)
  controlSetPivotOffset heading (Vector2 (width / 2) 36)

  let (side, placements) = layoutWord size word
  built <- forM (zip [0 ..] placements) $ \(index, placement) -> do
    node <- newBlock side
    nodeSetName node (blockName index)
    start <- randomPoint size
    node2DSetPosition node start
    addChild (asNode root) (asNode node)
    pure (Block node placement)

  assemble root built

  os <- osSingleton
  osName <- osGetName os
  cpus <- osGetProcessorCount os
  display <- displayServerGetName displayServer
  let details = describe version osName cpus display (length built)
  footer <- addLabel (asNode root) (footerText details) 18 footerColor
  placeControl (asControl footer) (footerRect size)

  children <- nodeGetChildCount root False
  say (readyMessage children)
  mapM_ say details
  startTask root (echoes root 1)

  pure (Hello root (Scene size side built heading) (Clock 0))

process :: Ref Hello -> Double -> GodotM ()
process ref delta = do
  hello <- getState ref
  let current = scene hello
      next = tick delta (clock hello)
      now = elapsed next

  forM_ (blocks current) $ \block ->
    applyPose (blockNode block) (blockPose now (column (blockPlacement block)))

  let (titleScale, titleColor) = titlePulse now
  controlSetScale (title current) titleScale
  canvasItemSetModulate (title current) titleColor

  modifyState ref (\h -> h {clock = next})
  canvasItemQueueRedraw (self hello)

-- | Prints an echo message every 'echoInterval' seconds, numbered from the given
-- number. The task waits for a timer of the tree and ends with the node.
echoes :: Node2D -> Int -> GodotM ()
echoes root number = do
  tree <- nodeGetTree root
  timer <- maybe (pure Nothing) (\found -> sceneTreeCreateTimer found echoInterval True False False) tree
  forM_ timer $ \due -> do
    await due sceneTreeTimerSignalTimeout noArguments
    engine <- engineSingleton
    fps <- engineGetFramesPerSecond engine
    say (echoMessage number fps)
    echoes root (number + 1)

-- | Draws behind the children.
draw :: Ref Hello -> GodotM ()
draw ref = do
  hello <- getState ref
  mapM_ (render (self hello)) (scenery (elapsed (clock hello)) (scene hello))

-- Calls into the engine -------------------------------------------------------

-- | Prints a line to the terminal and to the output panel of the editor.
say :: String -> GodotM ()
say text = gdPrint (VariantString text) []

addChild :: Node -> Node -> GodotM ()
addChild parent child =
  -- Without a readable name, and not as an internal node
  nodeAddChild parent (Just child) False NodeInternalModeDisabled

-- | A centered label, added to the node.
addLabel :: Node -> String -> Int64 -> Color -> GodotM Label
addLabel parent text fontSize color = do
  label <- newLabel
  labelSetText label text
  controlAddThemeFontSizeOverride label "font_size" fontSize
  controlAddThemeColorOverride label "font_color" color
  labelSetHorizontalAlignment label HorizontalAlignmentCenter
  addChild parent (asNode label)
  pure label

placeControl :: Control -> Rect2 -> GodotM ()
placeControl control (Rect2 position size) = do
  -- Neither call keeps the offsets of the anchors.
  controlSetPosition control position False
  controlSetSize control size False

-- | A square polygon centered on its own position.
newBlock :: Float -> GodotM Polygon2D
newBlock side = do
  node <- newPolygon2D
  points <- packedVector2ArrayNew
  mapM_ (packedVector2ArrayPushBack points) (blockOutline side)
  polygon2DSetPolygon node points
  polygon2DSetAntialiased node True
  pure node

-- | Moves every block to its place in the word with a tween bound to the node.
assemble :: Node2D -> [Block] -> GodotM ()
assemble node built = do
  made <- nodeCreateTween node
  -- All tweeners run at the same time.
  forM_ made $ \tween -> do
    _ <- tweenSetParallel tween True
    forM_ built $ \block -> do
      let placement = blockPlacement block
      tweenPosition tween (blockNode block) (home placement) 1.4 (assemblyDelay placement)

-- | Moves a @Node2D@ to the target, overshooting a little before it settles.
tweenPosition ::
  -- | The tween
  Tween ->
  -- | The node to move
  Polygon2D ->
  Vector2 ->
  -- | Duration in seconds
  Double ->
  -- | Delay in seconds
  Double ->
  GodotM ()
tweenPosition tween node target duration delay = do
  made <-
    tweenTweenProperty tween (Just (asObject node)) "position" (VariantVector2 target) duration
  forM_ made $ \tweener -> do
    -- Each setter returns the tweener again.
    _ <- propertyTweenerSetTrans tweener TweenTransitionTypeBack
    _ <- propertyTweenerSetEase tweener TweenEaseTypeOut
    void (propertyTweenerSetDelay tweener delay)

randomPoint :: Vector2 -> GodotM Vector2
randomPoint (Vector2 width height) = do
  x <- gdRandfRange 0 (realToFrac width)
  y <- gdRandfRange 0 (realToFrac height)
  pure (Vector2 (realToFrac x) (realToFrac y))

applyPose :: Polygon2D -> Pose -> GodotM ()
applyPose node pose = do
  polygon2DSetColor node (poseColor pose)
  node2DSetScale node (Vector2 (poseScale pose) (poseScale pose))
  node2DSetRotation node (poseRotation pose)

-- | Draws one shape. Only valid while the item is being drawn (@_draw@).
render :: Node2D -> Shape -> GodotM ()
render item shape =
  case shape of
    -- An antialiased full circle of 96 points
    Ring center radius color ->
      canvasItemDrawArc item center radius 0 (2 * pi) 96 color 3 True
    -- Filled, with the default width, not antialiased
    Square area color ->
      canvasItemDrawRect item area color True (-1) False
    -- Antialiased
    Segment from to color ->
      canvasItemDrawLine item from to color 2 True
    -- Filled and antialiased, with the default width
    Dot center color ->
      canvasItemDrawCircle item center 4 color True (-1) True

-- Layout and texts ------------------------------------------------------------

word :: String
word = "HELLO"

backgroundColor, headingColor, footerColor :: Color
backgroundColor = Color 0.05 0.06 0.12 1
headingColor = Color 1 0.95 0.8 1
footerColor = Color 0.65 0.75 0.95 1

headingRect, footerRect :: Vector2 -> Rect2
headingRect (Vector2 width _) = Rect2 (Vector2 0 48) (Vector2 width 72)
footerRect (Vector2 width height) = Rect2 (Vector2 0 (height - 52)) (Vector2 width 28)

-- | One block for every lit pixel of the word, centered on the screen. Returns
-- the side of the blocks and their places.
layoutWord :: Vector2 -> String -> (Float, [Placement])
layoutWord (Vector2 width height) text = (pitch * 0.82, map place (Font.layout text))
  where
    pitch = min 34 (width * 0.8 / fromIntegral (Font.columns text))
    left = (width - pitch * fromIntegral (Font.columns text - 1)) / 2
    top = (height - pitch * fromIntegral (Font.rows - 1)) / 2
    place (Cell cell row) =
      Placement cell (Vector2 (left + pitch * fromIntegral cell) (top + pitch * fromIntegral row))

-- | The corners of a square with cut corners, centered on the origin.
blockOutline :: Float -> [Vector2]
blockOutline side =
  [ Vector2 (c - h) (-h),
    Vector2 (h - c) (-h),
    Vector2 h (c - h),
    Vector2 h (h - c),
    Vector2 (h - c) h,
    Vector2 (c - h) h,
    Vector2 (-h) (h - c),
    Vector2 (-h) (c - h)
  ]
  where
    h = side / 2
    c = side * 0.22

blockName :: Int -> String
blockName index = "Block" ++ show index

-- | In seconds: the blocks start column after column.
assemblyDelay :: Placement -> Double
assemblyDelay placement = 0.04 * fromIntegral (column placement)

describe :: String -> String -> Int64 -> String -> Int -> [String]
describe version osName cpus display blockCount =
  [ version,
    "OS: " ++ osName,
    "CPUs: " ++ show cpus,
    "Display: " ++ display,
    "Blocks: " ++ show blockCount
  ]

footerText :: [String] -> String
footerText = intercalate " | "

readyMessage :: Int64 -> String
readyMessage children = "HelloEcho is ready with " ++ show children ++ " child nodes."

echoMessage :: Int -> Double -> String
echoMessage number fps =
  "Echo #" ++ show number ++ ": Hello! hello... (" ++ show (round fps :: Int) ++ " fps)"

-- Animation -------------------------------------------------------------------

-- | Seconds between two echo messages.
echoInterval :: Double
echoInterval = 1.5

-- | Advances the clock.
tick :: Double -> Clock -> Clock
tick delta (Clock before) = Clock (before + delta)

-- | How a block looks at a moment.
data Pose = Pose
  { poseColor :: Color,
    poseScale :: Float,
    -- | In radians
    poseRotation :: Double
  }

-- | A wave running through the word: color, size and tilt of a block, depending
-- on its column.
blockPose :: Double -> Int -> Pose
blockPose now blockColumn =
  Pose
    { poseColor = fromHsv (fraction (now * 0.12 + x * 0.025)) 0.65 1 1,
      poseScale = realToFrac (lerp 0.75 1.1 ((wave + 1) / 2)),
      poseRotation = 0.25 * wave
    }
  where
    x = fromIntegral blockColumn
    wave = sin (now * 4 - x * 0.45)

-- | The scale and the color of the title.
titlePulse :: Double -> (Vector2, Color)
titlePulse now = (Vector2 scale scale, Color 1 1 1 (0.85 + 0.15 * pulse))
  where
    pulse = realToFrac (sin (now * 2))
    scale = 1 + 0.05 * pulse

-- Scenery ---------------------------------------------------------------------

data Shape
  = -- | Center, radius and color
    Ring Vector2 Double Color
  | Square Rect2 Color
  | -- | Both ends and color
    Segment Vector2 Vector2 Color
  | -- | Center and color
    Dot Vector2 Color

-- | Rings and faded copies of the word spreading from the center, like echoes,
-- and a wave along the bottom. In the order of drawing.
scenery :: Double -> Scene -> [Shape]
scenery now current =
  rings now (screen current)
    ++ ghosts now current
    ++ bottomWave now (screen current)

rings :: Double -> Vector2 -> [Shape]
rings now (Vector2 width height) = map ring [0 .. 3 :: Int]
  where
    center = Vector2 (width / 2) (height / 2)
    ring index =
      let phase = fraction (now * 0.3 + fromIntegral index / 4)
          radius = lerp 80 (realToFrac width * 0.55) phase
          alpha = 0.4 * (1 - realToFrac phase)
       in Ring center radius (Color 0.4 0.7 1 alpha)

ghosts :: Double -> Scene -> [Shape]
ghosts now current = concatMap ghost [1 .. 3 :: Int]
  where
    Vector2 width height = screen current
    (cx, cy) = (width / 2, height / 2)
    ghost generation =
      let phase = fraction (now * 0.7 - fromIntegral generation * 0.2)
          spread = 1 + 0.12 * fromIntegral generation + 0.08 * realToFrac phase
          side = blockSize current * spread * 0.8
          color = Color 0.55 0.5 1 (0.16 / fromIntegral generation)
          square block =
            let Vector2 x y = home (blockPlacement block)
                corner =
                  Vector2 (cx + (x - cx) * spread - side / 2) (cy + (y - cy) * spread - side / 2)
             in Square (Rect2 corner (Vector2 side side)) color
       in map square (blocks current)

-- | A line made of segments, with a dot at every eighth point.
bottomWave :: Double -> Vector2 -> [Shape]
bottomWave now (Vector2 width height) = segments ++ dots
  where
    samples = 64 :: Int
    point i =
      let ratio = fromIntegral i / fromIntegral samples
          wave = sin (ratio * 18 - now * 5)
       in Vector2 (width * realToFrac ratio) (height - 92 + 14 * realToFrac wave)
    points = map point [0 .. samples]
    segments =
      [Segment from to (Color 0.4 0.9 0.8 0.7) | (from, to) <- zip points (drop 1 points)]
    dots =
      [Dot p (Color 1 0.8 0.4 0.9) | (i, p) <- zip [0 :: Int ..] points, i `mod` 8 == 0]

-- Math ------------------------------------------------------------------------

lerp :: Double -> Double -> Double -> Double
lerp from to weight = from + (to - from) * weight

-- | The fractional part, in the range from 0 to 1 for negative numbers too.
fraction :: Double -> Double
fraction x = x - fromIntegral (floor x :: Integer)

-- | A color from hue, saturation, value and alpha, each from 0 to 1. Computes in
-- single precision, as the engine does.
fromHsv :: Double -> Double -> Double -> Double -> Color
fromHsv hue saturation value alpha
  | s == 0 = color v v v
  | otherwise =
      case sector of
        0 -> color v t p
        1 -> color q v p
        2 -> color p v t
        3 -> color p q v
        4 -> color t p v
        _ -> color v p q
  where
    s = realToFrac saturation :: Float
    v = realToFrac value :: Float
    -- The position on the color wheel, from 0 to 6
    position = wrap (realToFrac hue * 6 :: Float)
    wrap h = h - 6 * fromIntegral (truncate (h / 6) :: Int)
    sector = floor position :: Int
    f = position - fromIntegral sector
    p = v * (1 - s)
    q = v * (1 - s * f)
    t = v * (1 - s * (1 - f))
    color r g b = Color r g b (realToFrac alpha)
