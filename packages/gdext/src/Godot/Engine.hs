-- | Hand-written bindings for the part of the engine API used by the
-- @echo-hello@ example.
-- Method hashes and enum values are taken from @extension_api.json@ of Godot
-- 4.5.
module Godot.Engine
  ( -- * Objects
    newObject,

    -- * Singletons
    getFramesPerSecond,
    getOsName,
    getProcessorCount,
    getDisplayServerName,
    setWindowTitle,
    setDefaultClearColor,

    -- * Node, Node2D and CanvasItem
    addChild,
    setNodeName,
    getChildCount,
    setPosition,
    setRotation,
    setScale,
    setModulate,
    queueRedraw,
    getViewportRect,
    drawArc,
    drawCircle,
    drawLine,
    drawRect,

    -- * Label
    setText,
    centerText,
    setControlRect,
    setControlScale,
    setPivotOffset,
    setFontSize,
    setFontColor,

    -- * Polygon2D
    setPolygon,
    setPolygonColor,
    setAntialiased,

    -- * Tween
    Tween,
    createParallelTween,
    releaseTween,
    tweenPosition,

    -- * Utility functions and built-in types
    randomize,
    randfRange,
    sine,
    lerpf,
    fposmod,
    colorFromHsv,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import Data.Word (Word8)
import Foreign.C.Types (CDouble (..))
import Foreign.Marshal.Utils (toBool)
import Godot.Core
import Godot.Interface

-- Objects ---------------------------------------------------------------------

-- | Instantiates an engine class.
newObject :: Context -> String -> IO Object
newObject ctx className = do
  name <- stringName ctx className
  object <- Object <$> classdbConstructObject2 (interface ctx) name
  -- NOTIFICATION_POSTINITIALIZE has to be sent after construction.
  callMethod ctx "Object" "notification" 4023243586 object [argInt 0, argBool False]
  pure object

-- | Gives back a reference to a @RefCounted@ object.
release :: Context -> Object -> IO ()
release ctx object@(Object pointer) = do
  isLast <- callMethodReturning ctx "RefCounted" "unreference" 2240911060 object []
  when (toBool (isLast :: Word8)) $
    objectDestroy (interface ctx) pointer

-- Singletons ------------------------------------------------------------------

singleton :: Context -> String -> IO Object
singleton ctx name = do
  namePtr <- stringName ctx name
  Object <$> globalGetSingleton (interface ctx) namePtr

getFramesPerSecond :: Context -> IO Double
getFramesPerSecond ctx = do
  engine <- singleton ctx "Engine"
  CDouble fps <- callMethodReturning ctx "Engine" "get_frames_per_second" 1740695150 engine []
  pure fps

getOsName :: Context -> IO String
getOsName ctx = do
  os <- singleton ctx "OS"
  callMethodString ctx "OS" "get_name" 201670096 os []

getProcessorCount :: Context -> IO Int
getProcessorCount ctx = do
  os <- singleton ctx "OS"
  count <- callMethodReturning ctx "OS" "get_processor_count" 3905245786 os []
  pure (fromIntegral (count :: Int64))

getDisplayServerName :: Context -> IO String
getDisplayServerName ctx = do
  server <- singleton ctx "DisplayServer"
  callMethodString ctx "DisplayServer" "get_name" 201670096 server []

setWindowTitle :: Context -> String -> IO ()
setWindowTitle ctx title = do
  server <- singleton ctx "DisplayServer"
  callMethod ctx "DisplayServer" "window_set_title" 441246282 server [argString ctx title, argInt 0]

setDefaultClearColor :: Context -> Color -> IO ()
setDefaultClearColor ctx color = do
  server <- singleton ctx "RenderingServer"
  callMethod ctx "RenderingServer" "set_default_clear_color" 2920490490 server [argColor color]

-- Node, Node2D and CanvasItem -------------------------------------------------

addChild :: Context -> Object -> Object -> IO ()
addChild ctx parent child =
  callMethod ctx "Node" "add_child" 3863233950 parent [argObject child, argBool False, argInt 0]

setNodeName :: Context -> Object -> String -> IO ()
setNodeName ctx node name =
  callMethod ctx "Node" "set_name" 3304788590 node [argStringName ctx name]

getChildCount :: Context -> Object -> IO Int
getChildCount ctx node = do
  count <- callMethodReturning ctx "Node" "get_child_count" 894402480 node [argBool False]
  pure (fromIntegral (count :: Int64))

setPosition :: Context -> Object -> Vector2 -> IO ()
setPosition ctx node position =
  callMethod ctx "Node2D" "set_position" 743155724 node [argVector2 position]

setRotation :: Context -> Object -> Double -> IO ()
setRotation ctx node radians =
  callMethod ctx "Node2D" "set_rotation" 373806689 node [argFloat radians]

setScale :: Context -> Object -> Vector2 -> IO ()
setScale ctx node scale =
  callMethod ctx "Node2D" "set_scale" 743155724 node [argVector2 scale]

setModulate :: Context -> Object -> Color -> IO ()
setModulate ctx item color =
  callMethod ctx "CanvasItem" "set_modulate" 2920490490 item [argColor color]

queueRedraw :: Context -> Object -> IO ()
queueRedraw ctx item = callMethod ctx "CanvasItem" "queue_redraw" 3218959716 item []

getViewportRect :: Context -> Object -> IO Rect2
getViewportRect ctx item =
  callMethodReturning ctx "CanvasItem" "get_viewport_rect" 1639390495 item []

-- | Only valid while the item is being drawn (@_draw@).
drawArc :: Context -> Object -> Vector2 -> Double -> Double -> Double -> Int -> Color -> Double -> IO ()
drawArc ctx item center radius start end points color width =
  callMethod
    ctx
    "CanvasItem"
    "draw_arc"
    4140652635
    item
    [ argVector2 center,
      argFloat radius,
      argFloat start,
      argFloat end,
      argInt points,
      argColor color,
      argFloat width,
      argBool True
    ]

-- | Only valid while the item is being drawn (@_draw@).
drawCircle :: Context -> Object -> Vector2 -> Double -> Color -> IO ()
drawCircle ctx item center radius color =
  callMethod
    ctx
    "CanvasItem"
    "draw_circle"
    3153026596
    item
    [argVector2 center, argFloat radius, argColor color, argBool True, argFloat (-1), argBool True]

-- | Only valid while the item is being drawn (@_draw@).
drawLine :: Context -> Object -> Vector2 -> Vector2 -> Color -> Double -> IO ()
drawLine ctx item from to color width =
  callMethod
    ctx
    "CanvasItem"
    "draw_line"
    1562330099
    item
    [argVector2 from, argVector2 to, argColor color, argFloat width, argBool True]

-- | Draws a filled rectangle. Only valid while the item is being drawn
-- (@_draw@).
drawRect :: Context -> Object -> Rect2 -> Color -> IO ()
drawRect ctx item rect color =
  callMethod
    ctx
    "CanvasItem"
    "draw_rect"
    2773573813
    item
    [ argRect2 rect,
      argColor color,
      argBool True,
      argFloat (-1),
      argBool False
    ]

-- Label (and its base class Control) ------------------------------------------

setText :: Context -> Object -> String -> IO ()
setText ctx label text = callMethod ctx "Label" "set_text" 83702148 label [argString ctx text]

centerText :: Context -> Object -> IO ()
centerText ctx label =
  -- HORIZONTAL_ALIGNMENT_CENTER
  callMethod ctx "Label" "set_horizontal_alignment" 2312603777 label [argInt 1]

setControlRect :: Context -> Object -> Rect2 -> IO ()
setControlRect ctx control (Rect2 position size) = do
  callMethod ctx "Control" "set_position" 2436320129 control [argVector2 position, argBool False]
  callMethod ctx "Control" "set_size" 2436320129 control [argVector2 size, argBool False]

setControlScale :: Context -> Object -> Vector2 -> IO ()
setControlScale ctx control scale =
  callMethod ctx "Control" "set_scale" 743155724 control [argVector2 scale]

setPivotOffset :: Context -> Object -> Vector2 -> IO ()
setPivotOffset ctx control offset =
  callMethod ctx "Control" "set_pivot_offset" 743155724 control [argVector2 offset]

setFontSize :: Context -> Object -> Int -> IO ()
setFontSize ctx control size =
  callMethod
    ctx
    "Control"
    "add_theme_font_size_override"
    2415702435
    control
    [argStringName ctx "font_size", argInt size]

setFontColor :: Context -> Object -> Color -> IO ()
setFontColor ctx control color =
  callMethod
    ctx
    "Control"
    "add_theme_color_override"
    4260178595
    control
    [argStringName ctx "font_color", argColor color]

-- Polygon2D -------------------------------------------------------------------

setPolygon :: Context -> Object -> [Vector2] -> IO ()
setPolygon ctx polygon points =
  callMethod ctx "Polygon2D" "set_polygon" 1509147220 polygon [argPackedVector2Array ctx points]

setPolygonColor :: Context -> Object -> Color -> IO ()
setPolygonColor ctx polygon color =
  callMethod ctx "Polygon2D" "set_color" 2920490490 polygon [argColor color]

setAntialiased :: Context -> Object -> Bool -> IO ()
setAntialiased ctx polygon enabled =
  callMethod ctx "Polygon2D" "set_antialiased" 2586408642 polygon [argBool enabled]

-- Tween -----------------------------------------------------------------------

-- | A reference to a @Tween@, to be given back with 'releaseTween'.
newtype Tween = Tween Object

-- | A tween bound to the node, running all of its tweeners at the same time.
createParallelTween :: Context -> Object -> IO Tween
createParallelTween ctx node = do
  tween <- callMethodObject ctx "Node" "create_tween" 3426978995 node []
  callMethodObject ctx "Tween" "set_parallel" 1942052223 tween [argBool True] >>= release ctx
  pure (Tween tween)

-- | The scene tree keeps a running tween alive on its own.
releaseTween :: Context -> Tween -> IO ()
releaseTween ctx (Tween tween) = release ctx tween

-- | Moves a @Node2D@ to the target, overshooting a little before it settles.
tweenPosition ::
  Context ->
  Tween ->
  Object ->
  Vector2 ->
  -- | Duration in seconds
  Double ->
  -- | Delay in seconds
  Double ->
  IO ()
tweenPosition ctx (Tween tween) node target duration delay = do
  tweener <-
    callMethodObject
      ctx
      "Tween"
      "tween_property"
      4049770449
      tween
      [argObject node, argNodePath ctx "position", argVariantVector2 ctx target, argFloat duration]
  -- TRANS_BACK and EASE_OUT. Each setter returns another reference.
  configure "set_trans" 1899107404 tweener (argInt 10)
  configure "set_ease" 1080455622 tweener (argInt 1)
  configure "set_delay" 2171559331 tweener (argFloat delay)
  release ctx tweener
  where
    configure method hash tweener argument =
      callMethodObject ctx "PropertyTweener" method hash tweener [argument] >>= release ctx

-- Utility functions and built-in types ----------------------------------------

randomize :: Context -> IO ()
randomize ctx = callUtility ctx "randomize" 1691721052 []

floatUtility :: Context -> String -> Int64 -> [Double] -> IO Double
floatUtility ctx name hash arguments = do
  CDouble result <- callUtilityReturning ctx name hash (map argFloat arguments)
  pure result

randfRange :: Context -> Double -> Double -> IO Double
randfRange ctx from to = floatUtility ctx "randf_range" 92296394 [from, to]

sine :: Context -> Double -> IO Double
sine ctx angle = floatUtility ctx "sin" 2140049587 [angle]

lerpf :: Context -> Double -> Double -> Double -> IO Double
lerpf ctx from to weight = floatUtility ctx "lerpf" 998901048 [from, to, weight]

fposmod :: Context -> Double -> Double -> IO Double
fposmod ctx x y = floatUtility ctx "fposmod" 92296394 [x, y]

colorFromHsv :: Context -> Double -> Double -> Double -> Double -> IO Color
colorFromHsv ctx hue saturation value alpha =
  -- 20 is the variant type of Color.
  callStaticBuiltin ctx 20 "from_hsv" 1573799446 (map argFloat [hue, saturation, value, alpha])
