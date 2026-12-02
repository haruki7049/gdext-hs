-- | The @VrSandbox@ node: a room with a floor and a few balls, which the player
-- grabs and throws. The node builds the whole scene, reads the hands of the
-- player and moves the balls. The rules are in the modules below "VrSandbox".
module VrSandbox
  ( vrSandbox,
  )
where

import Control.Monad (foldM, forM, forM_, replicateM, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Foreign.Ptr (nullPtr)
import Godot.Class (ClassSpec (..), Virtual (Virtual), peekDouble)
import Godot.Classes.B (baseMaterial3DSetAlbedo, boxMeshSetSize, boxShape3DSetSize, newBoxMesh, newBoxShape3D)
import Godot.Classes.C (collisionShape3DSetShape, newCollisionShape3D)
import Godot.Classes.D
  ( displayServerSingleton,
    displayServerWindowSetTitle,
    displayServerWindowSetVsyncMode,
    newDirectionalLight3D,
  )
import Godot.Classes.E
  ( engineSetPhysicsTicksPerSecond,
    engineSingleton,
    environmentSetAmbientLightColor,
    environmentSetAmbientSource,
    environmentSetBackground,
    environmentSetBgColor,
    newEnvironment,
  )
import Godot.Classes.G (geometryInstance3DSetMaterialOverride)
import Godot.Classes.M (meshInstance3DSetMesh, newMeshInstance3D)
import Godot.Classes.N
  ( node3DGetGlobalPosition,
    node3DSetGlobalPosition,
    node3DSetPosition,
    node3DSetRotationDegrees,
    node3DSetVisible,
    nodeAddChild,
    nodeGetTree,
    nodeGetViewport,
  )
import Godot.Classes.O (objectIsClass, openXRInterfaceGetDisplayRefreshRate)
import Godot.Classes.P (newPhysicsMaterial, physicsMaterialSetBounce)
import Godot.Classes.R
  ( newRigidBody3D,
    rigidBody3DGetLinearVelocity,
    rigidBody3DSetFreezeEnabled,
    rigidBody3DSetFreezeMode,
    rigidBody3DSetLinearVelocity,
    rigidBody3DSetPhysicsMaterialOverride,
    rigidBody3DSetUseContinuousCollisionDetection,
  )
import Godot.Classes.S
  ( newSphereMesh,
    newSphereShape3D,
    newStandardMaterial3D,
    newStaticBody3D,
    sceneTreeQuit,
    sphereMeshSetHeight,
    sphereMeshSetRadius,
    sphereShape3DSetRadius,
  )
import Godot.Classes.V (viewportSetUseXr)
import Godot.Classes.W (newWorldEnvironment, worldEnvironmentSetEnvironment)
import Godot.Classes.X
import Godot.Core (Basis (..), Color (..), Context, Object (..), Transform3D (..), Vector3 (..))
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantFloat, VariantString))
import System.Environment (lookupEnv)
import VrSandbox.Grab
import VrSandbox.Hand
import qualified VrSandbox.Smoke as Smoke

-- | State of one @VrSandbox@ node.
data Node = Node
  { self :: Object,
    running :: IORef (Maybe Running)
  }

-- | What @_ready@ builds.
data Running = Running
  { hands :: [Hand],
    balls :: [Object],
    -- | The OpenXR interface, while the physics rate still has to follow the
    -- refresh rate of the headset
    pendingRate :: IORef (Maybe Object),
    smoke :: Maybe SmokeTest
  }

-- | The nodes and the state of one hand.
data Hand = Hand
  { -- | The name of the tracker of the bare hand, which also tells the hands
    -- apart
    handName :: String,
    controller :: Object,
    controllerMarker :: Object,
    -- | One marker for every joint of a bare hand
    jointMarkers :: [Object],
    grab :: IORef Grab
  }

data SmokeTest = SmokeTest
  { frame :: IORef Int,
    fakeController :: Object,
    fakeHand :: Object,
    -- | The names of the checks which have passed
    passed :: IORef [String],
    -- | The balls which have reached the floor
    landed :: IORef [Int]
  }

-- | The class registered as @VrSandbox@, derived from @Node3D@.
vrSandbox :: Context -> ClassSpec Node
vrSandbox ctx =
  ClassSpec
    { className = "VrSandbox",
      parentName = "Node3D",
      newInstance = \object -> Node object <$> newIORef Nothing,
      virtuals =
        [ Virtual "_ready" $ \node _ -> ready ctx node,
          Virtual "_physics_process" $ \node arguments -> do
            delta <- peekDouble arguments
            physicsProcess ctx node delta
        ]
    }

-- Dimensions ------------------------------------------------------------------

ballRadius :: Double
ballRadius = 0.06

-- | The balls float in a row in front of the player until they are grabbed.
ballStarts :: [Vector3]
ballStarts = [Vector3 x 1 (-0.4) | x <- [-0.45, -0.15, 0.15, 0.45]]

ballColors :: [Color]
ballColors = [Color 0.9 0.3 0.25 1, Color 0.95 0.75 0.2 1, Color 0.3 0.75 0.35 1, Color 0.25 0.5 0.9 1]

-- | The number of joints of @XRHandTracker@
jointCount :: Int64
jointCount = 26

-- | @HAND_JOINT_THUMB_TIP@ and @HAND_JOINT_INDEX_FINGER_TIP@
thumbTipJoint, indexTipJoint :: Int64
thumbTipJoint = 5
indexTipJoint = 10

-- | @HAND_JOINT_FLAG_POSITION_VALID@
positionValid :: Int64
positionValid = 4

-- Virtual methods -------------------------------------------------------------

ready :: Context -> Node -> IO ()
ready ctx node = do
  -- Only the value 1 turns it on, as VR_SANDBOX_SMOKE=0 or an empty one does not mean it.
  testing <- (== Just "1") <$> lookupEnv "VR_SANDBOX_SMOKE"
  displayServer <- displayServerSingleton ctx
  displayServerWindowSetTitle ctx displayServer "example-vr-sandbox: grab and throw in Haskell" 0

  buildSurroundings ctx (self node)

  origin <- newXROrigin3D ctx
  addChild ctx (self node) origin
  camera <- newXRCamera3D ctx
  -- The headset moves the camera. This height is for a run without one.
  node3DSetPosition ctx camera (Vector3 0 1.5 0.4)
  addChild ctx origin camera

  built <-
    forM [("left_hand", "/user/hand_tracker/left"), ("right_hand", "/user/hand_tracker/right")] $
      uncurry (buildHand ctx origin)
  made <- forM (zip ballStarts ballColors) $ uncurry (buildBall ctx (self node))

  openxr <- if testing then pure Nothing else startXR ctx (self node)
  test <- if testing then Just <$> startSmoke ctx else pure Nothing
  run <- Running built made <$> newIORef openxr <*> pure test
  writeIORef (running node) (Just run)

physicsProcess :: Context -> Node -> Double -> IO ()
physicsProcess ctx node delta = do
  current <- readIORef (running node)
  forM_ current $ \run -> do
    forM_ (smoke run) (scriptedInput ctx)
    followRefreshRate ctx run
    forM_ (hands run) (updateHand ctx run delta)
    forM_ (smoke run) (observe ctx node run)

-- Scene -----------------------------------------------------------------------

addChild :: Context -> Object -> Object -> IO ()
addChild ctx parent child = nodeAddChild ctx parent child False 0

-- | The floor, the light and the sky.
buildSurroundings :: Context -> Object -> IO ()
buildSurroundings ctx root = do
  environment <- newEnvironment ctx
  -- BG_COLOR
  environmentSetBackground ctx environment 1
  environmentSetBgColor ctx environment (Color 0.08 0.09 0.14 1)
  -- AMBIENT_SOURCE_COLOR
  environmentSetAmbientSource ctx environment 2
  environmentSetAmbientLightColor ctx environment (Color 0.45 0.47 0.55 1)
  world <- newWorldEnvironment ctx
  worldEnvironmentSetEnvironment ctx world environment
  addChild ctx root world

  light <- newDirectionalLight3D ctx
  node3DSetRotationDegrees ctx light (Vector3 (-55) 30 0)
  addChild ctx root light

  -- The top of the floor is at the height of the real one
  let size = Vector3 12 1 12
  body <- newStaticBody3D ctx
  node3DSetPosition ctx body (Vector3 0 (-0.5) 0)
  shape <- newBoxShape3D ctx
  boxShape3DSetSize ctx shape size
  addShape ctx body shape
  mesh <- newBoxMesh ctx
  boxMeshSetSize ctx mesh size
  visual <- newVisual ctx mesh (Color 0.32 0.34 0.38 1)
  addChild ctx body visual
  addChild ctx root body

addShape :: Context -> Object -> Object -> IO ()
addShape ctx body shape = do
  collision <- newCollisionShape3D ctx
  collisionShape3DSetShape ctx collision shape
  addChild ctx body collision

-- | A node which shows the mesh in the color.
newVisual :: Context -> Object -> Color -> IO Object
newVisual ctx mesh color = do
  visual <- newMeshInstance3D ctx
  meshInstance3DSetMesh ctx visual mesh
  material <- newStandardMaterial3D ctx
  baseMaterial3DSetAlbedo ctx material color
  geometryInstance3DSetMaterialOverride ctx visual material
  pure visual

sphere :: Context -> Double -> IO Object
sphere ctx radius = do
  mesh <- newSphereMesh ctx
  sphereMeshSetRadius ctx mesh radius
  sphereMeshSetHeight ctx mesh (2 * radius)
  pure mesh

buildBall :: Context -> Object -> Vector3 -> Color -> IO Object
buildBall ctx root start color = do
  body <- newRigidBody3D ctx
  node3DSetPosition ctx body start
  shape <- newSphereShape3D ctx
  sphereShape3DSetRadius ctx shape ballRadius
  addShape ctx body shape
  mesh <- sphere ctx ballRadius
  visual <- newVisual ctx mesh color
  addChild ctx body visual
  bouncy <- newPhysicsMaterial ctx
  physicsMaterialSetBounce ctx bouncy 0.7
  rigidBody3DSetPhysicsMaterialOverride ctx body bouncy
  -- A fast ball must not pass through the floor
  rigidBody3DSetUseContinuousCollisionDetection ctx body True
  -- FREEZE_MODE_KINEMATIC: a frozen ball can be moved
  rigidBody3DSetFreezeMode ctx body 1
  rigidBody3DSetFreezeEnabled ctx body True
  addChild ctx root body
  pure body

buildHand :: Context -> Object -> String -> String -> IO Hand
buildHand ctx origin controllerTracker handTracker = do
  device <- newXRController3D ctx
  xrNode3DSetTracker ctx device controllerTracker
  xrNode3DSetPoseName ctx device "grip"
  addChild ctx origin device
  mesh <- sphere ctx 0.025
  marker <- newVisual ctx mesh (Color 0.85 0.87 0.95 1)
  node3DSetVisible ctx marker False
  addChild ctx device marker
  jointMesh <- sphere ctx 0.007
  joints <- replicateM (fromIntegral jointCount) $ do
    joint <- newVisual ctx jointMesh (Color 0.95 0.8 0.7 1)
    node3DSetVisible ctx joint False
    addChild ctx origin joint
    pure joint
  Hand handTracker device marker joints <$> newIORef newGrab

-- OpenXR ----------------------------------------------------------------------

-- | Renders to the headset, when OpenXR has been initialized by the engine.
startXR :: Context -> Object -> IO (Maybe Object)
startXR ctx root = do
  server <- xrServerSingleton ctx
  openxr <- xrServerFindInterface ctx server "OpenXR"
  initialized <- if isNull openxr then pure False else xrInterfaceIsInitialized ctx openxr
  if initialized
    then do
      displayServer <- displayServerSingleton ctx
      -- VSYNC_DISABLED: the runtime paces the frames
      displayServerWindowSetVsyncMode ctx displayServer 0 0
      viewport <- nodeGetViewport ctx root
      viewportSetUseXr ctx viewport True
      say ctx "[VR] OpenXR is running."
      pure (Just openxr)
    else do
      say ctx "[VR] OpenXR is not available. Is the runtime running and the headset connected?"
      pure Nothing

-- | Runs the physics as often as the headset shows a frame. The refresh rate is
-- known only once the session runs.
followRefreshRate :: Context -> Running -> IO ()
followRefreshRate ctx run = do
  pending <- readIORef (pendingRate run)
  forM_ pending $ \openxr -> do
    rate <- openXRInterfaceGetDisplayRefreshRate ctx openxr
    when (rate > 0) $ do
      engine <- engineSingleton ctx
      engineSetPhysicsTicksPerSecond ctx engine (round rate)
      writeIORef (pendingRate run) Nothing
      say ctx ("[VR] Physics at " ++ show (round rate :: Int) ++ " Hz.")

isNull :: Object -> Bool
isNull (Object pointer _) = pointer == nullPtr

-- Hands -----------------------------------------------------------------------

-- | The tracker of the bare hand, when the runtime or the smoke test has one
-- with tracking data.
findHandTracker :: Context -> String -> IO (Maybe Object)
findHandTracker ctx name = do
  server <- xrServerSingleton ctx
  tracker <- xrServerGetTracker ctx server name
  if isNull tracker
    then pure Nothing
    else do
      isHand <- objectIsClass ctx tracker "XRHandTracker"
      tracked <- if isHand then xrHandTrackerGetHasTrackingData ctx tracker else pure False
      pure (if tracked then Just tracker else Nothing)

jointPosition :: Context -> Object -> Int64 -> IO Vector3
jointPosition ctx tracker joint = transform3DOrigin <$> xrHandTrackerGetHandJointTransform ctx tracker joint

readTracked :: Context -> Object -> IO (Maybe TrackedReading)
readTracked ctx tracker = do
  flags <- mapM (xrHandTrackerGetHandJointFlags ctx tracker) [thumbTipJoint, indexTipJoint]
  if any (\f -> even (f `div` positionValid)) flags
    then pure Nothing
    else do
      -- HandTrackingSource: unknown, unobstructed, controller, not tracked
      from <- xrHandTrackerGetHandTrackingSource ctx tracker
      let kind = case from of
            0 -> UnknownSource
            1 -> Unobstructed
            _ -> OtherSource
      Just <$> (TrackedReading kind <$> jointPosition ctx tracker thumbTipJoint <*> jointPosition ctx tracker indexTipJoint)

readController :: Context -> Object -> IO (Maybe ControllerReading)
readController ctx device = do
  tracked <- xrNode3DGetHasTrackingData ctx device
  if tracked
    then Just <$> (ControllerReading <$> node3DGetGlobalPosition ctx device <*> xrController3DGetFloat ctx device "grip")
    else pure Nothing

-- | Reads one hand, shows it, and does to the balls what it does.
updateHand :: Context -> Running -> Double -> Hand -> IO ()
updateHand ctx run delta hand = do
  tracker <- findHandTracker ctx (handName hand)
  bare <- maybe (pure Nothing) (readTracked ctx) tracker
  device <- readController ctx (controller hand)
  let reading = select bare device
  showHand ctx hand tracker (source <$> reading)

  taken <- fmap concat . forM (hands run) $ \other ->
    if handName other == handName hand
      then pure []
      else maybe [] pure . held <$> readIORef (grab other)
  positions <- fmap concat . forM (zip [0 ..] (balls run)) $ \(number, ball) ->
    if number `elem` taken
      then pure []
      else do
        at <- node3DGetGlobalPosition ctx ball
        pure [(number, at)]
  before <- readIORef (grab hand)
  let (after, effects) = step delta positions reading before
  writeIORef (grab hand) after
  forM_ effects perform
  where
    perform effect = case effect of
      Take number -> withBall number $ \ball -> rigidBody3DSetFreezeEnabled ctx ball True
      Carry number at -> withBall number $ \ball -> node3DSetGlobalPosition ctx ball at
      Release number speed -> withBall number $ \ball -> do
        rigidBody3DSetFreezeEnabled ctx ball False
        rigidBody3DSetLinearVelocity ctx ball speed
    withBall number action = mapM_ action (take 1 (drop number (balls run)))

showHand :: Context -> Hand -> Maybe Object -> Maybe Source -> IO ()
showHand ctx hand tracker used = do
  node3DSetVisible ctx (controllerMarker hand) (used == Just Controller)
  let bare = if used == Just BareHand then tracker else Nothing
  forM_ (zip [0 ..] (jointMarkers hand)) $ \(joint, marker) -> do
    node3DSetVisible ctx marker (used == Just BareHand)
    forM_ bare $ \found -> jointPosition ctx found joint >>= node3DSetPosition ctx marker

-- Smoke test ------------------------------------------------------------------

-- | Registers the trackers of the script with the @XRServer@.
startSmoke :: Context -> IO SmokeTest
startSmoke ctx = do
  server <- xrServerSingleton ctx
  device <- newXRControllerTracker ctx
  -- TRACKER_CONTROLLER
  xrTrackerSetTrackerType ctx device 2
  xrTrackerSetTrackerName ctx device "left_hand"
  xrServerAddTracker ctx server device
  bare <- newXRHandTracker ctx
  -- TRACKER_HAND
  xrTrackerSetTrackerType ctx bare 16
  xrTrackerSetTrackerName ctx bare "/user/hand_tracker/right"
  xrServerAddTracker ctx server bare
  say ctx "[SMOKE] Started."
  SmokeTest <$> newIORef 0 <*> pure device <*> pure bare <*> newIORef [] <*> newIORef []

startOf :: Int -> Vector3
startOf number = case drop number ballStarts of
  start : _ -> start
  [] -> Vector3 0 0 0

translation :: Vector3 -> Transform3D
translation = Transform3D (Basis (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1))

-- | Moves the fake trackers to where the script has the hands in this frame.
scriptedInput :: Context -> SmokeTest -> IO ()
scriptedInput ctx test = do
  now <- readIORef (frame test)
  let held' = Smoke.left (startOf Smoke.leftBall) now
      still = Vector3 0 0 0
  -- XR_TRACKING_CONFIDENCE_HIGH
  xrPositionalTrackerSetPose ctx (fakeController test) "grip" (translation (Smoke.posePosition held')) still still 2
  xrPositionalTrackerSetInput ctx (fakeController test) "grip" (VariantFloat (if Smoke.poseClosed held' then 1 else 0))

  let pinching = Smoke.right (startOf Smoke.rightBall) now
      Vector3 x y z = Smoke.posePosition pinching
      half = if Smoke.poseClosed pinching then 0.005 else 0.05
      bare = fakeHand test
  xrHandTrackerSetHasTrackingData ctx bare True
  -- HAND_TRACKING_SOURCE_UNOBSTRUCTED
  xrHandTrackerSetHandTrackingSource ctx bare 1
  forM_ [(thumbTipJoint, x - half), (indexTipJoint, x + half)] $ \(joint, at) -> do
    xrHandTrackerSetHandJointFlags ctx bare joint positionValid
    xrHandTrackerSetHandJointTransform ctx bare joint (translation (Vector3 at y z))

-- | Notes what the balls do, and gives the verdict in the last frame.
observe :: Context -> Node -> Running -> SmokeTest -> IO ()
observe ctx node run test = do
  now <- readIORef (frame test)
  writeIORef (frame test) (now + 1)
  let thrown =
        [ ("controller", Smoke.leftBall, Smoke.left),
          ("bare hand", Smoke.rightBall, Smoke.right)
        ]
  forM_ thrown $ \(name, number, script) ->
    forM_ (take 1 (drop number (balls run))) $ \ball -> do
      at@(Vector3 _ height depth) <- node3DGetGlobalPosition ctx ball
      Vector3 _ rise forward <- rigidBody3DGetLinearVelocity ctx ball
      let pass check ok = when ok $ modifyIORef' (passed test) ((name ++ ": " ++ check) :)
      when (now == Smoke.carryFrame) $
        pass "the ball follows the hand" (distance at (Smoke.posePosition (script (startOf number) now)) < 0.01)
      when (now == Smoke.thrownFrame) $ pass "the ball is thrown forward" (forward < -1.5)
      reached <- elem number <$> readIORef (landed test)
      when (not reached && height < 0.1) $ modifyIORef' (landed test) (number :)
      before <- readIORef (passed test)
      unless ((name ++ ": the ball bounces off the floor") `elem` before) $
        pass "the ball bounces off the floor" (reached && rise > 0.5)
      when (now == Smoke.lastFrame) $ do
        pass "the ball flew away" (depth < -1)
        pass "the ball stays on the floor" (height > 0.9 * realToFrac ballRadius)
  when (now == Smoke.lastFrame) $ finish ctx node run test

-- | Prints the verdict and quits with its exit code.
finish :: Context -> Node -> Running -> SmokeTest -> IO ()
finish ctx node run test = do
  untouched <- foldM stayed True (zip [0 ..] (zip ballStarts (balls run)))
  done <- readIORef (passed test)
  let expected =
        [ name ++ ": " ++ check
        | name <- ["controller", "bare hand"],
          check <-
            [ "the ball follows the hand",
              "the ball is thrown forward",
              "the ball bounces off the floor",
              "the ball flew away",
              "the ball stays on the floor"
            ]
        ]
      checks = [(check, check `elem` done) | check <- expected] ++ [("the other balls stay in place", untouched)]
  forM_ checks $ \(check, ok) -> say ctx ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ check)
  say ctx (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  server <- xrServerSingleton ctx
  mapM_ (xrServerRemoveTracker ctx server) [fakeController test, fakeHand test]
  tree <- nodeGetTree ctx (self node)
  sceneTreeQuit ctx tree (if all snd checks then 0 else 1)
  where
    stayed ok (number, (start, ball))
      | number `elem` [Smoke.leftBall, Smoke.rightBall] = pure ok
      | otherwise = do
          at <- node3DGetGlobalPosition ctx ball
          pure (ok && distance at start < 0.001)

say :: Context -> String -> IO ()
say ctx text = gdPrint ctx (VariantString text) []
