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
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (intercalate)
import Game.Font (Cell (..))
import qualified Game.Font as Font
import Godot.Builtin.P (packedVector2ArrayNew, packedVector2ArrayPushBack)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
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
import Godot.Classes.T (tweenSetParallel, tweenTweenProperty)
import Godot.Core (Color (..), Context, Object, Rect2 (..), Vector2 (..))
import Godot.Utility (gdPrint, gdRandfRange, gdRandomize)
import Godot.Variant (Variant (VariantString, VariantVector2))

-- State -----------------------------------------------------------------------

-- | State of one @HelloEcho@ node.
data Hello = Hello
  { self :: Object,
    scene :: IORef (Maybe Scene),
    clock :: IORef Clock
  }

-- | What @_ready@ builds.
data Scene = Scene
  { screen :: Vector2,
    blockSize :: Float,
    blocks :: [Block],
    title :: Object
  }

data Block = Block
  { blockNode :: Object,
    blockPlacement :: Placement
  }

-- | Where a block belongs in the word.
data Placement = Placement
  { column :: Int,
    home :: Vector2
  }

data Clock = Clock
  { elapsed :: Double,
    echoes :: Int
  }

-- | The class registered as @HelloEcho@, derived from @Node2D@. The argument is
-- the version string of the running engine.
helloEcho :: Context -> String -> ClassSpec Hello
helloEcho ctx version =
  ClassSpec
    { className = "HelloEcho",
      parentName = "Node2D",
      newInstance = \object -> Hello object <$> newIORef Nothing <*> newIORef (Clock 0 0),
      virtuals =
        [ Virtual "_ready" $ \hello _ -> ready ctx version hello,
          Virtual "_process" $ \hello arguments -> do
            delta <- peekDouble arguments
            process ctx hello delta,
          Virtual "_draw" $ \hello _ -> draw ctx hello
        ]
    }

-- Virtual methods -------------------------------------------------------------

ready :: Context -> String -> Hello -> IO ()
ready ctx version hello = do
  gdRandomize ctx
  displayServer <- displayServerSingleton ctx
  -- The window 0 is the main one.
  displayServerWindowSetTitle ctx displayServer "echo-hello: Hello from Haskell" 0
  renderingServer <- renderingServerSingleton ctx
  renderingServerSetDefaultClearColor ctx renderingServer backgroundColor

  Rect2 _ size@(Vector2 width _) <- canvasItemGetViewportRect ctx (self hello)

  heading <- addLabel ctx hello "Hello, Godot! (from Haskell)" 48 headingColor
  placeControl ctx heading (headingRect size)
  controlSetPivotOffset ctx heading (Vector2 (width / 2) 36)

  let (side, placements) = layoutWord size word
  built <- forM (zip [0 ..] placements) $ \(index, placement) -> do
    node <- newBlock ctx side
    nodeSetName ctx node (blockName index)
    start <- randomPoint ctx size
    node2DSetPosition ctx node start
    addChild ctx (self hello) node
    pure (Block node placement)

  assemble ctx (self hello) built

  os <- osSingleton ctx
  osName <- osGetName ctx os
  cpus <- osGetProcessorCount ctx os
  display <- displayServerGetName ctx displayServer
  let details = describe version osName cpus display (length built)
  footer <- addLabel ctx hello (footerText details) 18 footerColor
  placeControl ctx footer (footerRect size)

  children <- nodeGetChildCount ctx (self hello) False
  say ctx (readyMessage children)
  mapM_ (say ctx) details

  writeIORef (scene hello) (Just (Scene size side built heading))

process :: Context -> Hello -> Double -> IO ()
process ctx hello delta = do
  built <- readIORef (scene hello)
  forM_ built $ \current -> do
    (next, due) <- tick delta <$> readIORef (clock hello)
    let now = elapsed next

    forM_ (blocks current) $ \block ->
      applyPose ctx (blockNode block) (blockPose now (column (blockPlacement block)))

    let (titleScale, titleColor) = titlePulse now
    controlSetScale ctx (title current) titleScale
    canvasItemSetModulate ctx (title current) titleColor

    forM_ due $ \number -> do
      engine <- engineSingleton ctx
      fps <- engineGetFramesPerSecond ctx engine
      say ctx (echoMessage number fps)

    writeIORef (clock hello) next
    canvasItemQueueRedraw ctx (self hello)

-- | Draws behind the children.
draw :: Context -> Hello -> IO ()
draw ctx hello = do
  built <- readIORef (scene hello)
  forM_ built $ \current -> do
    now <- elapsed <$> readIORef (clock hello)
    mapM_ (render ctx (self hello)) (scenery now current)

-- Calls into the engine -------------------------------------------------------

-- | Prints a line to the terminal and to the output panel of the editor.
say :: Context -> String -> IO ()
say ctx text = gdPrint ctx (VariantString text) []

addChild :: Context -> Object -> Object -> IO ()
addChild ctx parent child =
  -- Without a readable name, and not as an internal node
  nodeAddChild ctx parent child False 0

-- | A centered label, added to the node.
addLabel :: Context -> Hello -> String -> Int64 -> Color -> IO Object
addLabel ctx hello text fontSize color = do
  label <- newLabel ctx
  labelSetText ctx label text
  controlAddThemeFontSizeOverride ctx label "font_size" fontSize
  controlAddThemeColorOverride ctx label "font_color" color
  -- HORIZONTAL_ALIGNMENT_CENTER
  labelSetHorizontalAlignment ctx label 1
  addChild ctx (self hello) label
  pure label

placeControl :: Context -> Object -> Rect2 -> IO ()
placeControl ctx control (Rect2 position size) = do
  -- Neither call keeps the offsets of the anchors.
  controlSetPosition ctx control position False
  controlSetSize ctx control size False

-- | A square polygon centered on its own position.
newBlock :: Context -> Float -> IO Object
newBlock ctx side = do
  node <- newPolygon2D ctx
  points <- packedVector2ArrayNew ctx
  mapM_ (packedVector2ArrayPushBack ctx points) (blockOutline side)
  polygon2DSetPolygon ctx node points
  polygon2DSetAntialiased ctx node True
  pure node

-- | Moves every block to its place in the word with a tween bound to the node.
assemble :: Context -> Object -> [Block] -> IO ()
assemble ctx node built = do
  tween <- nodeCreateTween ctx node
  -- All tweeners run at the same time.
  _ <- tweenSetParallel ctx tween True
  forM_ built $ \block -> do
    let placement = blockPlacement block
    tweenPosition ctx tween (blockNode block) (home placement) 1.4 (assemblyDelay placement)

-- | Moves a @Node2D@ to the target, overshooting a little before it settles.
tweenPosition ::
  Context ->
  -- | The tween
  Object ->
  -- | The node to move
  Object ->
  Vector2 ->
  -- | Duration in seconds
  Double ->
  -- | Delay in seconds
  Double ->
  IO ()
tweenPosition ctx tween node target duration delay = do
  tweener <-
    tweenTweenProperty ctx tween node "position" (VariantVector2 target) duration
  -- TRANS_BACK and EASE_OUT. Each setter returns the tweener again.
  _ <- propertyTweenerSetTrans ctx tweener 10
  _ <- propertyTweenerSetEase ctx tweener 1
  void (propertyTweenerSetDelay ctx tweener delay)

randomPoint :: Context -> Vector2 -> IO Vector2
randomPoint ctx (Vector2 width height) = do
  x <- gdRandfRange ctx 0 (realToFrac width)
  y <- gdRandfRange ctx 0 (realToFrac height)
  pure (Vector2 (realToFrac x) (realToFrac y))

applyPose :: Context -> Object -> Pose -> IO ()
applyPose ctx node pose = do
  polygon2DSetColor ctx node (poseColor pose)
  node2DSetScale ctx node (Vector2 (poseScale pose) (poseScale pose))
  node2DSetRotation ctx node (poseRotation pose)

-- | Draws one shape. Only valid while the item is being drawn (@_draw@).
render :: Context -> Object -> Shape -> IO ()
render ctx item shape =
  case shape of
    -- An antialiased full circle of 96 points
    Ring center radius color ->
      canvasItemDrawArc ctx item center radius 0 (2 * pi) 96 color 3 True
    -- Filled, with the default width, not antialiased
    Square area color ->
      canvasItemDrawRect ctx item area color True (-1) False
    -- Antialiased
    Segment from to color ->
      canvasItemDrawLine ctx item from to color 2 True
    -- Filled and antialiased, with the default width
    Dot center color ->
      canvasItemDrawCircle ctx item center 4 color True (-1) True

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

-- | Advances the clock, and tells the number of the echo which has become due.
tick :: Double -> Clock -> (Clock, Maybe Int)
tick delta Clock {elapsed = before, echoes = count}
  | due > count = (Clock now due, Just due)
  | otherwise = (Clock now count, Nothing)
  where
    now = before + delta
    due = floor (now / echoInterval)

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
