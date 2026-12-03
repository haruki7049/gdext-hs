-- | The @VrSandbox@ node: a room with a floor and a few balls, which the player
-- grabs and throws. The node builds the whole scene, reads the hands of the
-- player and moves the balls. The rules are in the modules below "VrSandbox".
module VrSandbox
  ( vrSandbox,
  )
where

import Control.Monad (foldM, forM, forM_, replicateM, unless, when)
import Control.Monad.IO.Class (liftIO)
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
import Godot.Core (Basis (..), Color (..), GodotM, Object (..), Transform3D (..), Vector3 (..))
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
vrSandbox :: ClassSpec Node
vrSandbox =
  ClassSpec
    { className = "VrSandbox",
      parentName = "Node3D",
      newInstance = \object -> Node object <$> liftIO (newIORef Nothing),
      virtuals =
        [ Virtual "_ready" $ \node _ -> ready node,
          Virtual "_physics_process" $ \node arguments -> do
            delta <- peekDouble arguments
            physicsProcess node delta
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

ready :: Node -> GodotM ()
ready node = do
  -- Only the value 1 turns it on, as VR_SANDBOX_SMOKE=0 or an empty one does not mean it.
  testing <- (== Just "1") <$> liftIO (lookupEnv "VR_SANDBOX_SMOKE")
  displayServer <- displayServerSingleton
  displayServerWindowSetTitle displayServer "example-vr-sandbox: grab and throw in Haskell" 0

  buildSurroundings (self node)

  origin <- newXROrigin3D
  addChild (self node) origin
  camera <- newXRCamera3D
  -- The headset moves the camera. This height is for a run without one.
  node3DSetPosition camera (Vector3 0 1.5 0.4)
  addChild origin camera

  built <-
    forM [("left_hand", "/user/hand_tracker/left"), ("right_hand", "/user/hand_tracker/right")] $
      uncurry (buildHand origin)
  made <- forM (zip ballStarts ballColors) $ uncurry (buildBall (self node))

  openxr <- if testing then pure Nothing else startXR (self node)
  test <- if testing then Just <$> startSmoke else pure Nothing
  run <- Running built made <$> liftIO (newIORef openxr) <*> pure test
  liftIO $ writeIORef (running node) (Just run)

physicsProcess :: Node -> Double -> GodotM ()
physicsProcess node delta = do
  current <- liftIO (readIORef (running node))
  forM_ current $ \run -> do
    forM_ (smoke run) scriptedInput
    followRefreshRate run
    forM_ (hands run) (updateHand run delta)
    forM_ (smoke run) (observe node run)

-- Scene -----------------------------------------------------------------------

addChild :: Object -> Object -> GodotM ()
addChild parent child = nodeAddChild parent child False 0

-- | The floor, the light and the sky.
buildSurroundings :: Object -> GodotM ()
buildSurroundings root = do
  environment <- newEnvironment
  -- BG_COLOR
  environmentSetBackground environment 1
  environmentSetBgColor environment (Color 0.08 0.09 0.14 1)
  -- AMBIENT_SOURCE_COLOR
  environmentSetAmbientSource environment 2
  environmentSetAmbientLightColor environment (Color 0.45 0.47 0.55 1)
  world <- newWorldEnvironment
  worldEnvironmentSetEnvironment world environment
  addChild root world

  light <- newDirectionalLight3D
  node3DSetRotationDegrees light (Vector3 (-55) 30 0)
  addChild root light

  -- The top of the floor is at the height of the real one
  let size = Vector3 12 1 12
  body <- newStaticBody3D
  node3DSetPosition body (Vector3 0 (-0.5) 0)
  shape <- newBoxShape3D
  boxShape3DSetSize shape size
  addShape body shape
  mesh <- newBoxMesh
  boxMeshSetSize mesh size
  visual <- newVisual mesh (Color 0.32 0.34 0.38 1)
  addChild body visual
  addChild root body

addShape :: Object -> Object -> GodotM ()
addShape body shape = do
  collision <- newCollisionShape3D
  collisionShape3DSetShape collision shape
  addChild body collision

-- | A node which shows the mesh in the color.
newVisual :: Object -> Color -> GodotM Object
newVisual mesh color = do
  visual <- newMeshInstance3D
  meshInstance3DSetMesh visual mesh
  material <- newStandardMaterial3D
  baseMaterial3DSetAlbedo material color
  geometryInstance3DSetMaterialOverride visual material
  pure visual

sphere :: Double -> GodotM Object
sphere radius = do
  mesh <- newSphereMesh
  sphereMeshSetRadius mesh radius
  sphereMeshSetHeight mesh (2 * radius)
  pure mesh

buildBall :: Object -> Vector3 -> Color -> GodotM Object
buildBall root start color = do
  body <- newRigidBody3D
  node3DSetPosition body start
  shape <- newSphereShape3D
  sphereShape3DSetRadius shape ballRadius
  addShape body shape
  mesh <- sphere ballRadius
  visual <- newVisual mesh color
  addChild body visual
  bouncy <- newPhysicsMaterial
  physicsMaterialSetBounce bouncy 0.7
  rigidBody3DSetPhysicsMaterialOverride body bouncy
  -- A fast ball must not pass through the floor
  rigidBody3DSetUseContinuousCollisionDetection body True
  -- FREEZE_MODE_KINEMATIC: a frozen ball can be moved
  rigidBody3DSetFreezeMode body 1
  rigidBody3DSetFreezeEnabled body True
  addChild root body
  pure body

buildHand :: Object -> String -> String -> GodotM Hand
buildHand origin controllerTracker handTracker = do
  device <- newXRController3D
  xrNode3DSetTracker device controllerTracker
  xrNode3DSetPoseName device "grip"
  addChild origin device
  mesh <- sphere 0.025
  marker <- newVisual mesh (Color 0.85 0.87 0.95 1)
  node3DSetVisible marker False
  addChild device marker
  jointMesh <- sphere 0.007
  joints <- replicateM (fromIntegral jointCount) $ do
    joint <- newVisual jointMesh (Color 0.95 0.8 0.7 1)
    node3DSetVisible joint False
    addChild origin joint
    pure joint
  Hand handTracker device marker joints <$> liftIO (newIORef newGrab)

-- OpenXR ----------------------------------------------------------------------

-- | Renders to the headset, when OpenXR has been initialized by the engine.
startXR :: Object -> GodotM (Maybe Object)
startXR root = do
  server <- xrServerSingleton
  openxr <- xrServerFindInterface server "OpenXR"
  initialized <- if isNull openxr then pure False else xrInterfaceIsInitialized openxr
  if initialized
    then do
      displayServer <- displayServerSingleton
      -- VSYNC_DISABLED: the runtime paces the frames
      displayServerWindowSetVsyncMode displayServer 0 0
      viewport <- nodeGetViewport root
      viewportSetUseXr viewport True
      say "[VR] OpenXR is running."
      pure (Just openxr)
    else do
      say "[VR] OpenXR is not available. Is the runtime running and the headset connected?"
      pure Nothing

-- | Runs the physics as often as the headset shows a frame. The refresh rate is
-- known only once the session runs.
followRefreshRate :: Running -> GodotM ()
followRefreshRate run = do
  pending <- liftIO (readIORef (pendingRate run))
  forM_ pending $ \openxr -> do
    rate <- openXRInterfaceGetDisplayRefreshRate openxr
    when (rate > 0) $ do
      engine <- engineSingleton
      engineSetPhysicsTicksPerSecond engine (round rate)
      liftIO $ writeIORef (pendingRate run) Nothing
      say ("[VR] Physics at " ++ show (round rate :: Int) ++ " Hz.")

isNull :: Object -> Bool
isNull (Object pointer _) = pointer == nullPtr

-- Hands -----------------------------------------------------------------------

-- | The tracker of the bare hand, when the runtime or the smoke test has one
-- with tracking data.
findHandTracker :: String -> GodotM (Maybe Object)
findHandTracker name = do
  server <- xrServerSingleton
  tracker <- xrServerGetTracker server name
  if isNull tracker
    then pure Nothing
    else do
      isHand <- objectIsClass tracker "XRHandTracker"
      tracked <- if isHand then xrHandTrackerGetHasTrackingData tracker else pure False
      pure (if tracked then Just tracker else Nothing)

jointPosition :: Object -> Int64 -> GodotM Vector3
jointPosition tracker joint = transform3DOrigin <$> xrHandTrackerGetHandJointTransform tracker joint

readTracked :: Object -> GodotM (Maybe TrackedReading)
readTracked tracker = do
  flags <- mapM (xrHandTrackerGetHandJointFlags tracker) [thumbTipJoint, indexTipJoint]
  if any (\f -> even (f `div` positionValid)) flags
    then pure Nothing
    else do
      -- HandTrackingSource: unknown, unobstructed, controller, not tracked
      from <- xrHandTrackerGetHandTrackingSource tracker
      let kind = case from of
            0 -> UnknownSource
            1 -> Unobstructed
            _ -> OtherSource
      Just <$> (TrackedReading kind <$> jointPosition tracker thumbTipJoint <*> jointPosition tracker indexTipJoint)

readController :: Object -> GodotM (Maybe ControllerReading)
readController device = do
  tracked <- xrNode3DGetHasTrackingData device
  if tracked
    then Just <$> (ControllerReading <$> node3DGetGlobalPosition device <*> xrController3DGetFloat device "grip")
    else pure Nothing

-- | Reads one hand, shows it, and does to the balls what it does.
updateHand :: Running -> Double -> Hand -> GodotM ()
updateHand run delta hand = do
  tracker <- findHandTracker (handName hand)
  bare <- maybe (pure Nothing) readTracked tracker
  device <- readController (controller hand)
  let reading = select bare device
  showHand hand tracker (source <$> reading)

  taken <- fmap concat . forM (hands run) $ \other ->
    if handName other == handName hand
      then pure []
      else maybe [] pure . held <$> liftIO (readIORef (grab other))
  positions <- fmap concat . forM (zip [0 ..] (balls run)) $ \(number, ball) ->
    if number `elem` taken
      then pure []
      else do
        at <- node3DGetGlobalPosition ball
        pure [(number, at)]
  before <- liftIO (readIORef (grab hand))
  let (after, effects) = step delta positions reading before
  liftIO $ writeIORef (grab hand) after
  forM_ effects perform
  where
    perform effect = case effect of
      Take number -> withBall number $ \ball -> rigidBody3DSetFreezeEnabled ball True
      Carry number at -> withBall number $ \ball -> node3DSetGlobalPosition ball at
      Release number speed -> withBall number $ \ball -> do
        rigidBody3DSetFreezeEnabled ball False
        rigidBody3DSetLinearVelocity ball speed
    withBall number action = mapM_ action (take 1 (drop number (balls run)))

showHand :: Hand -> Maybe Object -> Maybe Source -> GodotM ()
showHand hand tracker used = do
  node3DSetVisible (controllerMarker hand) (used == Just Controller)
  let bare = if used == Just BareHand then tracker else Nothing
  forM_ (zip [0 ..] (jointMarkers hand)) $ \(joint, marker) -> do
    node3DSetVisible marker (used == Just BareHand)
    forM_ bare $ \found -> jointPosition found joint >>= node3DSetPosition marker

-- Smoke test ------------------------------------------------------------------

-- | Registers the trackers of the script with the @XRServer@.
startSmoke :: GodotM SmokeTest
startSmoke = do
  server <- xrServerSingleton
  device <- newXRControllerTracker
  -- TRACKER_CONTROLLER
  xrTrackerSetTrackerType device 2
  xrTrackerSetTrackerName device "left_hand"
  xrServerAddTracker server device
  bare <- newXRHandTracker
  -- TRACKER_HAND
  xrTrackerSetTrackerType bare 16
  xrTrackerSetTrackerName bare "/user/hand_tracker/right"
  xrServerAddTracker server bare
  say "[SMOKE] Started."
  SmokeTest <$> liftIO (newIORef 0) <*> pure device <*> pure bare <*> liftIO (newIORef []) <*> liftIO (newIORef [])

startOf :: Int -> Vector3
startOf number = case drop number ballStarts of
  start : _ -> start
  [] -> Vector3 0 0 0

translation :: Vector3 -> Transform3D
translation = Transform3D (Basis (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1))

-- | Moves the fake trackers to where the script has the hands in this frame.
scriptedInput :: SmokeTest -> GodotM ()
scriptedInput test = do
  now <- liftIO (readIORef (frame test))
  let held' = Smoke.left (startOf Smoke.leftBall) now
      still = Vector3 0 0 0
  -- XR_TRACKING_CONFIDENCE_HIGH
  xrPositionalTrackerSetPose (fakeController test) "grip" (translation (Smoke.posePosition held')) still still 2
  xrPositionalTrackerSetInput (fakeController test) "grip" (VariantFloat (if Smoke.poseClosed held' then 1 else 0))

  let pinching = Smoke.right (startOf Smoke.rightBall) now
      Vector3 x y z = Smoke.posePosition pinching
      half = if Smoke.poseClosed pinching then 0.005 else 0.05
      bare = fakeHand test
  xrHandTrackerSetHasTrackingData bare True
  -- HAND_TRACKING_SOURCE_UNOBSTRUCTED
  xrHandTrackerSetHandTrackingSource bare 1
  forM_ [(thumbTipJoint, x - half), (indexTipJoint, x + half)] $ \(joint, at) -> do
    xrHandTrackerSetHandJointFlags bare joint positionValid
    xrHandTrackerSetHandJointTransform bare joint (translation (Vector3 at y z))

-- | Notes what the balls do, and gives the verdict in the last frame.
observe :: Node -> Running -> SmokeTest -> GodotM ()
observe node run test = do
  now <- liftIO (readIORef (frame test))
  liftIO $ writeIORef (frame test) (now + 1)
  let thrown =
        [ ("controller", Smoke.leftBall, Smoke.left),
          ("bare hand", Smoke.rightBall, Smoke.right)
        ]
  forM_ thrown $ \(name, number, script) ->
    forM_ (take 1 (drop number (balls run))) $ \ball -> do
      at@(Vector3 _ height depth) <- node3DGetGlobalPosition ball
      Vector3 _ rise forward <- rigidBody3DGetLinearVelocity ball
      let pass check ok = when ok $ liftIO $ modifyIORef' (passed test) ((name ++ ": " ++ check) :)
      when (now == Smoke.carryFrame) $
        pass "the ball follows the hand" (distance at (Smoke.posePosition (script (startOf number) now)) < 0.01)
      when (now == Smoke.thrownFrame) $ pass "the ball is thrown forward" (forward < -1.5)
      reached <- elem number <$> liftIO (readIORef (landed test))
      when (not reached && height < 0.1) $ liftIO $ modifyIORef' (landed test) (number :)
      before <- liftIO (readIORef (passed test))
      unless ((name ++ ": the ball bounces off the floor") `elem` before) $
        pass "the ball bounces off the floor" (reached && rise > 0.5)
      when (now == Smoke.lastFrame) $ do
        pass "the ball flew away" (depth < -1)
        pass "the ball stays on the floor" (height > 0.9 * realToFrac ballRadius)
  when (now == Smoke.lastFrame) $ finish node run test

-- | Prints the verdict and quits with its exit code.
finish :: Node -> Running -> SmokeTest -> GodotM ()
finish node run test = do
  untouched <- foldM stayed True (zip [0 ..] (zip ballStarts (balls run)))
  done <- liftIO (readIORef (passed test))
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
  forM_ checks $ \(check, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ check)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  server <- xrServerSingleton
  mapM_ (xrServerRemoveTracker server) [fakeController test, fakeHand test]
  tree <- nodeGetTree (self node)
  sceneTreeQuit tree (if all snd checks then 0 else 1)
  where
    stayed ok (number, (start, ball))
      | number `elem` [Smoke.leftBall, Smoke.rightBall] = pure ok
      | otherwise = do
          at <- node3DGetGlobalPosition ball
          pure (ok && distance at start < 0.001)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
