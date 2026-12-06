-- | The @VrSandbox@ node: a room with a floor and a few balls, which the player
-- grabs and throws. The node builds the whole scene, reads the hands of the
-- player and moves the balls. The rules are in the modules below "VrSandbox".
module VrSandbox
  ( vrSandbox,
  )
where

import Control.Monad (forM, forM_, replicateM, when)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Godot.Cast (castTo)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, modifyState, virtual)
import Godot.ClassTags (node3DClass, openXRInterfaceClass, xrHandTrackerClass)
import Godot.ClassTypes
  ( Mesh,
    MeshInstance3D,
    Node3DTag,
    NodeTag,
    OpenXRInterface,
    RigidBody3D,
    Shape3D,
    SphereMesh,
    XRController3D,
    XRControllerTracker,
    XRHandTracker,
    asMesh,
    asNode3D,
    asShape3D,
  )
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
import Godot.Classes.O (openXRInterfaceGetDisplayRefreshRate)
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
  ( newXRCamera3D,
    newXRController3D,
    newXRControllerTracker,
    newXRHandTracker,
    newXROrigin3D,
    xrController3DGetFloat,
    xrHandTrackerGetHandJointFlags,
    xrHandTrackerGetHandJointTransform,
    xrHandTrackerGetHandTrackingSource,
    xrHandTrackerGetHasTrackingData,
    xrHandTrackerSetHandJointFlags,
    xrHandTrackerSetHandJointTransform,
    xrHandTrackerSetHandTrackingSource,
    xrHandTrackerSetHasTrackingData,
    xrInterfaceIsInitialized,
    xrNode3DGetHasTrackingData,
    xrNode3DSetPoseName,
    xrNode3DSetTracker,
    xrPositionalTrackerSetInput,
    xrPositionalTrackerSetPose,
    xrServerAddTracker,
    xrServerFindInterface,
    xrServerGetTracker,
    xrServerRemoveTracker,
    xrServerSingleton,
    xrTrackerSetTrackerName,
    xrTrackerSetTrackerType,
  )
import Godot.Core (Basis (..), Color (..), GodotM, Obj, ObjectTag, Transform3D (..), Vector3 (..))
import Godot.Enumeration (flags, fromRaw)
import Godot.Enums.D (DisplayServerVSyncMode (..))
import Godot.Enums.E (EnvironmentAmbientSource (..), EnvironmentBGMode (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.R (RigidBody3DFreezeMode (..))
import Godot.Enums.X (XRHandTrackerHandJoint (..), XRHandTrackerHandJointFlags (..), XRHandTrackerHandTrackingSource (..), XRPoseTrackingConfidence (..), XRServerTrackerType (..))
import Godot.Member (arg, noMore)
import Godot.Signal (ObjectSignal, declare, emit, signal)
import Godot.Utility (gdPrint)
import Godot.ValueType (int, vector3)
import Godot.Variant (Variant (VariantFloat, VariantString))
import Godot.Virtuals.N (nodeVirtualPhysicsProcess)
import System.Environment (lookupEnv)
import VrSandbox.Grab
  ( Effect (..),
    Grab,
    heldElsewhere,
    newGrab,
    step,
  )
import VrSandbox.Hand
  ( ControllerReading (ControllerReading),
    Reading (source),
    Source (..),
    TrackedReading (TrackedReading),
    distance,
    positionKnown,
    select,
    trackingSourceOf,
  )
import VrSandbox.Judge
  ( Sample (Sample),
    SmokeLog (frame),
    judge,
    newSmokeLog,
    verdict,
  )
import qualified VrSandbox.Smoke as Smoke

-- | State of one @VrSandbox@ node: what @_ready@ builds, and what changes while
-- the game runs.
data Running = Running
  { self :: Self,
    hands :: [Hand],
    balls :: [RigidBody3D],
    fakes :: Maybe Fakes,
    play :: Play
  }

data Play = Play
  { -- | The state of each hand, in the order of 'hands'
    grabs :: [Grab],
    -- | The OpenXR interface, while the physics rate still has to follow the
    -- refresh rate of the headset
    pendingRate :: Maybe OpenXRInterface,
    -- | What the smoke test has seen
    smokeLog :: SmokeLog
  }

-- | The nodes of one hand.
data Hand = Hand
  { -- | The name of the tracker of the bare hand
    handName :: String,
    controller :: XRController3D,
    controllerMarker :: MeshInstance3D,
    -- | One marker for every joint of a bare hand
    jointMarkers :: [MeshInstance3D]
  }

-- | The trackers which the smoke test registers
data Fakes = Fakes
  { fakeController :: XRControllerTracker,
    fakeHand :: XRHandTracker
  }

changePlay :: Ref Running -> (Play -> Play) -> GodotM ()
changePlay ref f = modifyState ref (\run -> run {play = f (play run)})

-- | The type of the @VrSandbox@ node, which ends the list of the classes it is
-- derived from, so that its signal cannot be emitted on other nodes.
data VrSandboxTag sub

type Self = Obj (ObjectTag (NodeTag (Node3DTag (VrSandboxTag ()))))

-- | Emitted when a hand lets go of a ball, with the index of the ball and the
-- velocity which it gets.
ballReleased :: ObjectSignal (ObjectTag (NodeTag (Node3DTag (VrSandboxTag sub)))) (Int64 -> Vector3 -> GodotM ())
ballReleased = signal "ball_released" (arg "index" int $ arg "velocity" vector3 noMore)

-- | The class registered as @VrSandbox@, derived from @Node3D@.
vrSandbox :: ClassSpec Running
vrSandbox =
  ClassSpec
    { thisClass = extensionClass "VrSandbox" node3DClass asNode3D,
      lifecycle = AtReady ready,
      virtuals =
        [virtual nodeVirtualPhysicsProcess physicsProcess],
      methods = [],
      signals = [declare ballReleased]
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

thumbTipJoint, indexTipJoint :: XRHandTrackerHandJoint
thumbTipJoint = XRHandTrackerHandJointThumbTip
indexTipJoint = XRHandTrackerHandJointIndexFingerTip

-- Virtual methods -------------------------------------------------------------

ready :: Self -> GodotM Running
ready node = do
  -- Only the value 1 turns it on, as VR_SANDBOX_SMOKE=0 or an empty one does not mean it.
  testing <- (== Just "1") <$> liftIO (lookupEnv "VR_SANDBOX_SMOKE")
  displayServer <- displayServerSingleton
  displayServerWindowSetTitle displayServer "example-vr-sandbox: grab and throw in Haskell" 0

  buildSurroundings node

  origin <- newXROrigin3D
  addChild node origin
  camera <- newXRCamera3D
  -- The headset moves the camera. This height is for a run without one.
  node3DSetPosition camera (Vector3 0 1.5 0.4)
  addChild origin camera

  built <-
    forM [("left_hand", "/user/hand_tracker/left"), ("right_hand", "/user/hand_tracker/right")] $
      uncurry (buildHand origin)
  made <- forM (zip ballStarts ballColors) $ uncurry (buildBall node)

  openxr <- if testing then pure Nothing else startXR node
  trackers <- if testing then Just <$> startSmoke else pure Nothing
  let first = Play (newGrab <$ built) openxr newSmokeLog
  pure (Running node built made trackers first)

physicsProcess :: Ref Running -> Double -> GodotM ()
physicsProcess ref delta = do
  run <- getState ref
  let now = frame (smokeLog (play run))
  forM_ (fakes run) (scriptedInput now)
  followRefreshRate ref
  forM_ (zip [0 ..] (hands run)) $ uncurry (updateHand ref delta)
  forM_ (fakes run) (observe ref)

-- Scene -----------------------------------------------------------------------

addChild :: Obj (ObjectTag (NodeTag a)) -> Obj (ObjectTag (NodeTag b)) -> GodotM ()
addChild parent child = nodeAddChild parent (Just child) False NodeInternalModeDisabled

-- | The floor, the light and the sky.
buildSurroundings :: Self -> GodotM ()
buildSurroundings root = do
  environment <- newEnvironment
  environmentSetBackground environment EnvironmentBGModeColor
  environmentSetBgColor environment (Color 0.08 0.09 0.14 1)
  environmentSetAmbientSource environment EnvironmentAmbientSourceColor
  environmentSetAmbientLightColor environment (Color 0.45 0.47 0.55 1)
  world <- newWorldEnvironment
  worldEnvironmentSetEnvironment world (Just environment)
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
  addShape body (asShape3D shape)
  mesh <- newBoxMesh
  boxMeshSetSize mesh size
  visual <- newVisual (asMesh mesh) (Color 0.32 0.34 0.38 1)
  addChild body visual
  addChild root body

addShape :: Obj (ObjectTag (NodeTag a)) -> Shape3D -> GodotM ()
addShape body shape = do
  collision <- newCollisionShape3D
  collisionShape3DSetShape collision (Just shape)
  addChild body collision

-- | A node which shows the mesh in the color.
newVisual :: Mesh -> Color -> GodotM MeshInstance3D
newVisual mesh color = do
  visual <- newMeshInstance3D
  meshInstance3DSetMesh visual (Just mesh)
  material <- newStandardMaterial3D
  baseMaterial3DSetAlbedo material color
  geometryInstance3DSetMaterialOverride visual (Just material)
  pure visual

sphere :: Double -> GodotM SphereMesh
sphere radius = do
  mesh <- newSphereMesh
  sphereMeshSetRadius mesh radius
  sphereMeshSetHeight mesh (2 * radius)
  pure mesh

buildBall :: Self -> Vector3 -> Color -> GodotM RigidBody3D
buildBall root start color = do
  body <- newRigidBody3D
  node3DSetPosition body start
  shape <- newSphereShape3D
  sphereShape3DSetRadius shape ballRadius
  addShape body (asShape3D shape)
  mesh <- sphere ballRadius
  visual <- newVisual (asMesh mesh) color
  addChild body visual
  bouncy <- newPhysicsMaterial
  physicsMaterialSetBounce bouncy 0.7
  rigidBody3DSetPhysicsMaterialOverride body (Just bouncy)
  -- A fast ball must not pass through the floor
  rigidBody3DSetUseContinuousCollisionDetection body True
  -- A frozen ball can be moved
  rigidBody3DSetFreezeMode body RigidBody3DFreezeModeKinematic
  rigidBody3DSetFreezeEnabled body True
  addChild root body
  pure body

buildHand :: Obj (ObjectTag (NodeTag a)) -> String -> String -> GodotM Hand
buildHand origin controllerTracker handTracker = do
  device <- newXRController3D
  xrNode3DSetTracker device controllerTracker
  xrNode3DSetPoseName device "grip"
  addChild origin device
  mesh <- sphere 0.025
  marker <- newVisual (asMesh mesh) (Color 0.85 0.87 0.95 1)
  node3DSetVisible marker False
  addChild device marker
  jointMesh <- sphere 0.007
  joints <- replicateM (fromIntegral jointCount) $ do
    joint <- newVisual (asMesh jointMesh) (Color 0.95 0.8 0.7 1)
    node3DSetVisible joint False
    addChild origin joint
    pure joint
  pure (Hand handTracker device marker joints)

-- OpenXR ----------------------------------------------------------------------

-- | Renders to the headset, when OpenXR has been initialized by the engine.
startXR :: Self -> GodotM (Maybe OpenXRInterface)
startXR root = do
  server <- xrServerSingleton
  found <- xrServerFindInterface server "OpenXR"
  openxr <- maybe (pure Nothing) (castTo openXRInterfaceClass) found
  initialized <- maybe (pure False) xrInterfaceIsInitialized openxr
  if initialized
    then do
      displayServer <- displayServerSingleton
      -- The runtime paces the frames
      displayServerWindowSetVsyncMode displayServer DisplayServerVSyncModeDisabled 0
      viewport <- nodeGetViewport root
      forM_ viewport $ \found' -> viewportSetUseXr found' True
      say "[VR] OpenXR is running."
      pure openxr
    else do
      say "[VR] OpenXR is not available. Is the runtime running and the headset connected?"
      pure Nothing

-- | Runs the physics as often as the headset shows a frame. The refresh rate is
-- known only once the session runs.
followRefreshRate :: Ref Running -> GodotM ()
followRefreshRate ref = do
  run <- getState ref
  forM_ (pendingRate (play run)) $ \openxr -> do
    rate <- openXRInterfaceGetDisplayRefreshRate openxr
    when (rate > 0) $ do
      engine <- engineSingleton
      engineSetPhysicsTicksPerSecond engine (round rate)
      changePlay ref (\p -> p {pendingRate = Nothing})
      say ("[VR] Physics at " ++ show (round rate :: Int) ++ " Hz.")

-- Hands -----------------------------------------------------------------------

-- | The tracker of the bare hand, when the runtime or the smoke test has one
-- with tracking data.
findHandTracker :: String -> GodotM (Maybe XRHandTracker)
findHandTracker name = do
  server <- xrServerSingleton
  found <- xrServerGetTracker server name
  hand <- maybe (pure Nothing) (castTo xrHandTrackerClass) found
  case hand of
    Nothing -> pure Nothing
    Just tracker -> do
      tracked <- xrHandTrackerGetHasTrackingData tracker
      pure (if tracked then Just tracker else Nothing)

jointPosition :: XRHandTracker -> XRHandTrackerHandJoint -> GodotM Vector3
jointPosition tracker joint = transform3DOrigin <$> xrHandTrackerGetHandJointTransform tracker joint

readTracked :: XRHandTracker -> GodotM (Maybe TrackedReading)
readTracked tracker = do
  known <- mapM (xrHandTrackerGetHandJointFlags tracker) [thumbTipJoint, indexTipJoint]
  if not (all positionKnown known)
    then pure Nothing
    else do
      from <- trackingSourceOf <$> xrHandTrackerGetHandTrackingSource tracker
      Just <$> (TrackedReading from <$> jointPosition tracker thumbTipJoint <*> jointPosition tracker indexTipJoint)

readController :: XRController3D -> GodotM (Maybe ControllerReading)
readController device = do
  tracked <- xrNode3DGetHasTrackingData device
  if tracked
    then Just <$> (ControllerReading <$> node3DGetGlobalPosition device <*> xrController3DGetFloat device "grip")
    else pure Nothing

-- | Reads the hand with the number, shows it, and does to the balls what it does.
updateHand :: Ref Running -> Double -> Int -> Hand -> GodotM ()
updateHand ref delta own hand = do
  tracker <- findHandTracker (handName hand)
  bare <- maybe (pure Nothing) readTracked tracker
  device <- readController (controller hand)
  let reading = select bare device
  showHand hand tracker (source <$> reading)

  run <- getState ref
  let all' = grabs (play run)
      taken = heldElsewhere own all'
  positions <- forM [(number, ball) | (number, ball) <- zip [0 ..] (balls run), number `notElem` taken] $ \(number, ball) ->
    (,) number <$> node3DGetGlobalPosition ball
  forM_ (take 1 (drop own all')) $ \before -> do
    let (after, effects) = step delta positions reading before
    changePlay ref (\p -> p {grabs = [if number == own then after else g | (number, g) <- zip [0 ..] (grabs p)]})
    mapM_ (perform (self run) (balls run)) effects

-- | Does to a ball what a hand does.
perform :: Self -> [RigidBody3D] -> Effect -> GodotM ()
perform node made effect = case effect of
  Take number -> withBall number $ \ball -> rigidBody3DSetFreezeEnabled ball True
  Carry number to -> withBall number $ \ball -> node3DSetGlobalPosition ball to
  Release number speed -> withBall number $ \ball -> do
    rigidBody3DSetFreezeEnabled ball False
    rigidBody3DSetLinearVelocity ball speed
    emit node ballReleased (fromIntegral number) speed
  where
    withBall number action = mapM_ action (take 1 (drop number made))

showHand :: Hand -> Maybe XRHandTracker -> Maybe Source -> GodotM ()
showHand hand tracker used = do
  node3DSetVisible (controllerMarker hand) (used == Just Controller)
  let bare = if used == Just BareHand then tracker else Nothing
  forM_ (zip [0 ..] (jointMarkers hand)) $ \(joint, marker) -> do
    node3DSetVisible marker (used == Just BareHand)
    forM_ bare $ \found -> jointPosition found (fromRaw joint) >>= node3DSetPosition marker

-- Smoke test ------------------------------------------------------------------

-- | Registers the trackers of the script with the @XRServer@.
startSmoke :: GodotM Fakes
startSmoke = do
  server <- xrServerSingleton
  device <- newXRControllerTracker
  xrTrackerSetTrackerType device XRServerTrackerTypeController
  xrTrackerSetTrackerName device "left_hand"
  xrServerAddTracker server (Just device)
  bare <- newXRHandTracker
  xrTrackerSetTrackerType bare XRServerTrackerTypeHand
  xrTrackerSetTrackerName bare "/user/hand_tracker/right"
  xrServerAddTracker server (Just bare)
  say "[SMOKE] Started."
  pure (Fakes device bare)

startOf :: Int -> Vector3
startOf number = case drop number ballStarts of
  start : _ -> start
  [] -> Vector3 0 0 0

translation :: Vector3 -> Transform3D
translation = Transform3D (Basis (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1))

-- | Moves the fake trackers to where the script has the hands in this frame.
scriptedInput :: Int -> Fakes -> GodotM ()
scriptedInput now trackers = do
  let held' = Smoke.left (startOf Smoke.leftBall) now
      still = Vector3 0 0 0
  xrPositionalTrackerSetPose (fakeController trackers) "grip" (translation (Smoke.posePosition held')) still still XRPoseTrackingConfidenceHigh
  xrPositionalTrackerSetInput (fakeController trackers) "grip" (VariantFloat (if Smoke.poseClosed held' then 1 else 0))

  let (thumb, index) = Smoke.fingertips (Smoke.right (startOf Smoke.rightBall) now)
      bare = fakeHand trackers
  xrHandTrackerSetHasTrackingData bare True
  xrHandTrackerSetHandTrackingSource bare XRHandTrackerHandTrackingSourceUnobstructed
  forM_ [(thumbTipJoint, thumb), (indexTipJoint, index)] $ \(joint, to) -> do
    xrHandTrackerSetHandJointFlags bare joint (flags [XRHandTrackerHandJointFlagsPositionValid])
    xrHandTrackerSetHandJointTransform bare joint (translation to)

-- | Notes what the balls do, and gives the verdict in the last frame.
observe :: Ref Running -> Fakes -> GodotM ()
observe ref trackers = do
  run <- getState ref
  let before = smokeLog (play run)
      thrown =
        [ ("controller", Smoke.leftBall, Smoke.left),
          ("bare hand", Smoke.rightBall, Smoke.right)
        ]
  samples <- forM [(name, number, script, ball) | (name, number, script) <- thrown, ball <- take 1 (drop number (balls run))] $ \(name, number, script, ball) ->
    Sample name number
      <$> node3DGetGlobalPosition ball
      <*> rigidBody3DGetLinearVelocity ball
      <*> pure (Smoke.posePosition (script (startOf number) (frame before)))
  let after = judge ballRadius samples before
  changePlay ref (\p -> p {smokeLog = after})
  untouched <- and <$> mapM stayed (zip [0 ..] (zip ballStarts (balls run)))
  forM_ (verdict untouched after) (finish (self run) trackers)
  where
    stayed (number, (start, ball))
      | number `elem` [Smoke.leftBall, Smoke.rightBall] = pure True
      | otherwise = (\to -> distance to start < 0.001) <$> node3DGetGlobalPosition ball

-- | Prints the verdict and quits with its exit code.
finish :: Self -> Fakes -> [(String, Bool)] -> GodotM ()
finish node trackers checks = do
  forM_ checks $ \(check, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ check)
  say (if all snd checks then "[SMOKE] PASS" else "[SMOKE] FAIL")
  server <- xrServerSingleton
  xrServerRemoveTracker server (Just (fakeController trackers))
  xrServerRemoveTracker server (Just (fakeHand trackers))
  tree <- nodeGetTree node
  forM_ tree $ \found -> sceneTreeQuit found (if all snd checks then 0 else 1)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
