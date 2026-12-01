-- | The @HelloEcho@ node: it greets with a label, assembles the word HELLO out
-- of polygons and lets it echo across the screen.
module Game
  ( helloEcho,
  )
where

import Control.Monad (forM, forM_, void, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Game.Font (Cell (..))
import qualified Game.Font as Font
import Godot.Builtin.C (colorFromHsv)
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
import Godot.Utility
  ( gdFposmod,
    gdLerpf,
    gdPrint,
    gdRandfRange,
    gdRandomize,
    gdSin,
  )
import Godot.Variant (Variant (VariantString, VariantVector2))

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
    blockColumn :: Int,
    -- | Where the block belongs in the word
    home :: Vector2
  }

data Clock = Clock
  { elapsed :: Double,
    echoes :: Int
  }

word :: String
word = "HELLO"

-- | Seconds between two echo messages.
echoInterval :: Double
echoInterval = 1.5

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

ready :: Context -> String -> Hello -> IO ()
ready ctx version hello = do
  gdRandomize ctx
  displayServer <- displayServerSingleton ctx
  -- The window 0 is the main one.
  displayServerWindowSetTitle ctx displayServer "echo-hello: Hello from Haskell" 0
  renderingServer <- renderingServerSingleton ctx
  renderingServerSetDefaultClearColor ctx renderingServer (Color 0.05 0.06 0.12 1)

  Rect2 _ size@(Vector2 width height) <- canvasItemGetViewportRect ctx (self hello)

  heading <- addLabel ctx hello "Hello, Godot! (from Haskell)" 48 (Color 1 0.95 0.8 1)
  placeControl ctx heading (Rect2 (Vector2 0 48) (Vector2 width 72))
  controlSetPivotOffset ctx heading (Vector2 (width / 2) 36)

  -- One polygon for every lit pixel of the word, centered on the screen.
  let pitch = min 34 (width * 0.8 / fromIntegral (Font.columns word))
      left = (width - pitch * fromIntegral (Font.columns word - 1)) / 2
      top = (height - pitch * fromIntegral (Font.rows - 1)) / 2
      side = pitch * 0.82

  built <- forM (zip [0 :: Int ..] (Font.layout word)) $ \(index, Cell column row) -> do
    node <- newBlock ctx side
    nodeSetName ctx node ("Block" ++ show index)
    start <- randomPoint ctx size
    node2DSetPosition ctx node start
    addChild ctx (self hello) node
    let target = Vector2 (left + pitch * fromIntegral column) (top + pitch * fromIntegral row)
    pure (Block node column target)

  assemble ctx (self hello) built

  os <- osSingleton ctx
  osName <- osGetName ctx os
  cpus <- osGetProcessorCount ctx os
  display <- displayServerGetName ctx displayServer
  let details =
        [ version,
          "OS: " ++ osName,
          "CPUs: " ++ show cpus,
          "Display: " ++ display,
          "Blocks: " ++ show (length built)
        ]
  footer <- addLabel ctx hello (unwords' " | " details) 18 (Color 0.65 0.75 0.95 1)
  placeControl ctx footer (Rect2 (Vector2 0 (height - 52)) (Vector2 width 28))

  children <- nodeGetChildCount ctx (self hello) False
  say ctx ("HelloEcho is ready with " ++ show children ++ " child nodes.")
  mapM_ (say ctx) details

  writeIORef (scene hello) (Just (Scene size side built heading))
  where
    unwords' separator = foldr1 (\a b -> a ++ separator ++ b)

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
  let h = side / 2
      c = side * 0.22
  points <- packedVector2ArrayNew ctx
  -- A square with cut corners
  mapM_
    (packedVector2ArrayPushBack ctx points)
    [ Vector2 (c - h) (-h),
      Vector2 (h - c) (-h),
      Vector2 h (c - h),
      Vector2 h (h - c),
      Vector2 (h - c) h,
      Vector2 (c - h) h,
      Vector2 (-h) (h - c),
      Vector2 (-h) (c - h)
    ]
  polygon2DSetPolygon ctx node points
  polygon2DSetAntialiased ctx node True
  pure node

-- | Moves every block to its place in the word, column after column, with a
-- tween bound to the node.
assemble :: Context -> Object -> [Block] -> IO ()
assemble ctx node built = do
  tween <- nodeCreateTween ctx node
  -- All tweeners run at the same time.
  _ <- tweenSetParallel ctx tween True
  forM_ built $ \block ->
    tweenPosition
      ctx
      tween
      (blockNode block)
      (home block)
      1.4
      (0.04 * fromIntegral (blockColumn block))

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

process :: Context -> Hello -> Double -> IO ()
process ctx hello delta = do
  built <- readIORef (scene hello)
  forM_ built $ \current -> do
    Clock {elapsed = before, echoes = count} <- readIORef (clock hello)
    let now = before + delta

    -- A wave running through the word: color, size and tilt of every block.
    forM_ (blocks current) $ \block -> do
      let column = fromIntegral (blockColumn block)
      wave <- gdSin ctx (now * 4 - column * 0.45)
      scale <- realToFrac <$> gdLerpf ctx 0.75 1.1 ((wave + 1) / 2)
      hue <- gdFposmod ctx (now * 0.12 + column * 0.025) 1
      color <- colorFromHsv ctx hue 0.65 1 1
      polygon2DSetColor ctx (blockNode block) color
      node2DSetScale ctx (blockNode block) (Vector2 scale scale)
      node2DSetRotation ctx (blockNode block) (0.25 * wave)

    pulse <- gdSin ctx (now * 2)
    let titleScale = 1 + 0.05 * realToFrac pulse
    controlSetScale ctx (title current) (Vector2 titleScale titleScale)
    canvasItemSetModulate ctx (title current) (Color 1 1 1 (0.85 + 0.15 * realToFrac pulse))

    let due = floor (now / echoInterval)
    when (due > count) $ do
      engine <- engineSingleton ctx
      fps <- engineGetFramesPerSecond ctx engine
      say ctx $
        "Echo #" ++ show due ++ ": Hello! hello... (" ++ show (round fps :: Int) ++ " fps)"

    writeIORef (clock hello) (Clock now (max count due))
    canvasItemQueueRedraw ctx (self hello)

-- | Draws behind the children: rings and faded copies of the word spreading
-- from the center, like echoes, and a wave along the bottom.
draw :: Context -> Hello -> IO ()
draw ctx hello = do
  built <- readIORef (scene hello)
  forM_ built $ \current -> do
    now <- elapsed <$> readIORef (clock hello)
    let Vector2 width height = screen current
        center@(Vector2 cx cy) = Vector2 (width / 2) (height / 2)
        item = self hello

    forM_ [0 .. 3 :: Int] $ \ring -> do
      phase <- gdFposmod ctx (now * 0.3 + fromIntegral ring / 4) 1
      radius <- gdLerpf ctx 80 (realToFrac width * 0.55) phase
      let alpha = 0.4 * (1 - realToFrac phase)
      -- Antialiased
      canvasItemDrawArc ctx item center radius 0 (2 * pi) 96 (Color 0.4 0.7 1 alpha) 3 True

    forM_ [1 .. 3 :: Int] $ \generation -> do
      phase <- gdFposmod ctx (now * 0.7 - fromIntegral generation * 0.2) 1
      let spread = 1 + 0.12 * fromIntegral generation + 0.08 * realToFrac phase
          side = blockSize current * spread * 0.8
          alpha = 0.16 / fromIntegral generation
      forM_ (blocks current) $ \block -> do
        let Vector2 x y = home block
            corner =
              Vector2 (cx + (x - cx) * spread - side / 2) (cy + (y - cy) * spread - side / 2)
        -- Filled, with the default width, not antialiased
        canvasItemDrawRect ctx item (Rect2 corner (Vector2 side side)) (Color 0.55 0.5 1 alpha) True (-1) False

    let samples = 64 :: Int
    points <- forM [0 .. samples] $ \i -> do
      let ratio = fromIntegral i / fromIntegral samples
      wave <- gdSin ctx (ratio * 18 - now * 5)
      pure (Vector2 (width * realToFrac ratio) (height - 92 + 14 * realToFrac wave))
    forM_ (zip points (drop 1 points)) $ \(from, to) ->
      canvasItemDrawLine ctx item from to (Color 0.4 0.9 0.8 0.7) 2 True
    forM_ [point | (i, point) <- zip [0 :: Int ..] points, i `mod` 8 == 0] $ \point ->
      -- Filled and antialiased, with the default width
      canvasItemDrawCircle ctx item point 4 (Color 1 0.8 0.4 0.9) True (-1) True
