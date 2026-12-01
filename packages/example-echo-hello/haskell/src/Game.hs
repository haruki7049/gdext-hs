-- | The @HelloEcho@ node: it greets with a label, assembles the word HELLO out
-- of polygons and lets it echo across the screen.
module Game
  ( helloEcho,
  )
where

import Control.Monad (forM, forM_, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Game.Font (Cell (..))
import qualified Game.Font as Font
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Core
  ( Color (..),
    Context,
    Object,
    Rect2 (Rect2),
    Vector2 (..),
    printLine,
  )
import Godot.Engine
  ( addChild,
    centerText,
    colorFromHsv,
    createParallelTween,
    drawArc,
    drawCircle,
    drawLine,
    drawRect,
    fposmod,
    getChildCount,
    getDisplayServerName,
    getFramesPerSecond,
    getOsName,
    getProcessorCount,
    getViewportRect,
    lerpf,
    newObject,
    queueRedraw,
    randfRange,
    randomize,
    releaseTween,
    setAntialiased,
    setControlRect,
    setControlScale,
    setDefaultClearColor,
    setFontColor,
    setFontSize,
    setModulate,
    setNodeName,
    setPivotOffset,
    setPolygon,
    setPolygonColor,
    setPosition,
    setRotation,
    setScale,
    setText,
    setWindowTitle,
    sine,
    tweenPosition,
  )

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
  randomize ctx
  setWindowTitle ctx "echo-hello: Hello from Haskell"
  setDefaultClearColor ctx (Color 0.05 0.06 0.12 1)

  Rect2 _ size@(Vector2 width height) <- getViewportRect ctx (self hello)

  heading <- newLabel ctx hello "Hello, Godot! (from Haskell)" 48 (Color 1 0.95 0.8 1)
  setControlRect ctx heading (Rect2 (Vector2 0 48) (Vector2 width 72))
  setPivotOffset ctx heading (Vector2 (width / 2) 36)

  -- One polygon for every lit pixel of the word, centered on the screen.
  let pitch = min 34 (width * 0.8 / fromIntegral (Font.columns word))
      left = (width - pitch * fromIntegral (Font.columns word - 1)) / 2
      top = (height - pitch * fromIntegral (Font.rows - 1)) / 2
      side = pitch * 0.82

  built <- forM (zip [0 :: Int ..] (Font.layout word)) $ \(index, Cell column row) -> do
    node <- newBlock ctx side
    setNodeName ctx node ("Block" ++ show index)
    start <- randomPoint ctx size
    setPosition ctx node start
    addChild ctx (self hello) node
    let target = Vector2 (left + pitch * fromIntegral column) (top + pitch * fromIntegral row)
    pure (Block node column target)

  tween <- createParallelTween ctx (self hello)
  forM_ built $ \block ->
    tweenPosition
      ctx
      tween
      (blockNode block)
      (home block)
      1.4
      (0.04 * fromIntegral (blockColumn block))
  releaseTween ctx tween

  os <- getOsName ctx
  cpus <- getProcessorCount ctx
  display <- getDisplayServerName ctx
  let details =
        [ version,
          "OS: " ++ os,
          "CPUs: " ++ show cpus,
          "Display: " ++ display,
          "Blocks: " ++ show (length built)
        ]
  footer <- newLabel ctx hello (unwords' " | " details) 18 (Color 0.65 0.75 0.95 1)
  setControlRect ctx footer (Rect2 (Vector2 0 (height - 52)) (Vector2 width 28))

  children <- getChildCount ctx (self hello)
  printLine ctx ("HelloEcho is ready with " ++ show children ++ " child nodes.")
  mapM_ (printLine ctx) details

  writeIORef (scene hello) (Just (Scene size side built heading))
  where
    unwords' separator = foldr1 (\a b -> a ++ separator ++ b)

newLabel :: Context -> Hello -> String -> Int -> Color -> IO Object
newLabel ctx hello text fontSize color = do
  label <- newObject ctx "Label"
  setText ctx label text
  setFontSize ctx label fontSize
  setFontColor ctx label color
  centerText ctx label
  addChild ctx (self hello) label
  pure label

-- | A square polygon centered on its own position.
newBlock :: Context -> Float -> IO Object
newBlock ctx side = do
  node <- newObject ctx "Polygon2D"
  let h = side / 2
      c = side * 0.22
  -- A square with cut corners
  setPolygon
    ctx
    node
    [ Vector2 (c - h) (-h),
      Vector2 (h - c) (-h),
      Vector2 h (c - h),
      Vector2 h (h - c),
      Vector2 (h - c) h,
      Vector2 (c - h) h,
      Vector2 (-h) (h - c),
      Vector2 (-h) (c - h)
    ]
  setAntialiased ctx node True
  pure node

randomPoint :: Context -> Vector2 -> IO Vector2
randomPoint ctx (Vector2 width height) = do
  x <- randfRange ctx 0 (realToFrac width)
  y <- randfRange ctx 0 (realToFrac height)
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
      wave <- sine ctx (now * 4 - column * 0.45)
      scale <- realToFrac <$> lerpf ctx 0.75 1.1 ((wave + 1) / 2)
      hue <- fposmod ctx (now * 0.12 + column * 0.025) 1
      color <- colorFromHsv ctx hue 0.65 1 1
      setPolygonColor ctx (blockNode block) color
      setScale ctx (blockNode block) (Vector2 scale scale)
      setRotation ctx (blockNode block) (0.25 * wave)

    pulse <- sine ctx (now * 2)
    let titleScale = 1 + 0.05 * realToFrac pulse
    setControlScale ctx (title current) (Vector2 titleScale titleScale)
    setModulate ctx (title current) (Color 1 1 1 (0.85 + 0.15 * realToFrac pulse))

    let due = floor (now / echoInterval)
    when (due > count) $ do
      fps <- getFramesPerSecond ctx
      printLine ctx $
        "Echo #" ++ show due ++ ": Hello! hello... (" ++ show (round fps :: Int) ++ " fps)"

    writeIORef (clock hello) (Clock now (max count due))
    queueRedraw ctx (self hello)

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
      phase <- fposmod ctx (now * 0.3 + fromIntegral ring / 4) 1
      radius <- lerpf ctx 80 (realToFrac width * 0.55) phase
      let alpha = 0.4 * (1 - realToFrac phase)
      drawArc ctx item center radius 0 (2 * pi) 96 (Color 0.4 0.7 1 alpha) 3

    forM_ [1 .. 3 :: Int] $ \generation -> do
      phase <- fposmod ctx (now * 0.7 - fromIntegral generation * 0.2) 1
      let spread = 1 + 0.12 * fromIntegral generation + 0.08 * realToFrac phase
          side = blockSize current * spread * 0.8
          alpha = 0.16 / fromIntegral generation
      forM_ (blocks current) $ \block -> do
        let Vector2 x y = home block
            corner =
              Vector2 (cx + (x - cx) * spread - side / 2) (cy + (y - cy) * spread - side / 2)
        drawRect ctx item (Rect2 corner (Vector2 side side)) (Color 0.55 0.5 1 alpha)

    let samples = 64 :: Int
    points <- forM [0 .. samples] $ \i -> do
      let ratio = fromIntegral i / fromIntegral samples
      wave <- sine ctx (ratio * 18 - now * 5)
      pure (Vector2 (width * realToFrac ratio) (height - 92 + 14 * realToFrac wave))
    forM_ (zip points (drop 1 points)) $ \(from, to) ->
      drawLine ctx item from to (Color 0.4 0.9 0.8 0.7) 2
    forM_ [point | (i, point) <- zip [0 :: Int ..] points, i `mod` 8 == 0] $ \point ->
      drawCircle ctx item point 4 (Color 1 0.8 0.4 0.9)
