module MotionSpec (tests) where

import Itonami.Motion

tests :: [(String, Bool)]
tests =
  [ ("motion: XYZW quaternions normalize across finite magnitudes", quaternionNormalization)
  , ("motion: transform composition respects parent axes and inverse", transformComposition)
  , ("motion: quaternion interpolation follows the short arc", shortestArc)
  , ("motion: rig traverses a forest supplied out of order", rigTraversal)
  , ("motion: rig and pose builders reject malformed input", dataValidation)
  , ("motion: translation and rotation use independent clocks", independentKeys)
  , ("motion: clip loop, clamp and static boundary times", clipBoundaries)
  , ("motion: clip builder rejects invalid tracks", badClips)
  , ("motion: ordered layers multiply override masks and apply local additive rotation", layerOrder)
  , ("motion: masks and layers require their declared rig", maskValidation)
  , ("motion: retargeting preserves bind axes and scales offsets", retargetAxes)
  , ("motion: retarget mappings reject unknown and repeated bones", retargetValidation)
  , ("motion: two-link IK bends toward a pole under an oriented parent", rotatedChain)
  , ("motion: two-link IK reports both unreachable ranges", rangeDiagnostics)
  , ("motion: two-link IK folds equal links at the origin", equalFold)
  , ("motion: two-link IK preserves link lengths across a grid", reachGrid)
  , ("motion: invalid and degenerate chains fail with diagnostics", chainValidation)
  , ("motion: contact locks an offset on a tilted surface", tiltedContact)
  , ("motion: a captured contact can pin a later animated pose", capturedContact)
  , ("motion: gaze weight scales the permitted turn", limitedGaze)
  , ("motion: gaze handles opposite and coincident points", gazeBoundaries)
  , ("motion: cue playback honors ties, overshoot and inclusive onset", actionCues)
  , ("motion: cue tracks reject malformed or reversed times", cueValidation)
  ]

quaternionNormalization :: Bool
quaternionNormalization = checked $ do
  large <- quaternion 0 0 1e308 1e308
  tiny <- quaternion 0 0 1e-320 1e-320
  let direction = Vec3 0 1 0
  pure
    ( nearV (rotateV large (Vec3 1 0 0)) direction
        && nearV (rotateV tiny (Vec3 1 0 0)) direction
        && quaternion 0 0 0 0 == Nothing
        && quaternion (0 / 0) 0 0 1 == Nothing
    )

transformComposition :: Bool
transformComposition = checked $ do
  turn <- axisAngle (Vec3 0 0 1) (pi / 2)
  let parent = Transform (Vec3 3 4 5) turn
      local = Transform (Vec3 2 0 0) turn
      total = composeTransform parent local
      landmark = Vec3 1 1 2
      inModel = transformPoint total landmark
  pure (nearV inModel (Vec3 2 5 7) && nearV (transformPoint (inverseTransform total) inModel) landmark)

shortestArc :: Bool
shortestArc = checked $ do
  let yaw radians = axisAngle (Vec3 0 1 0) radians
  left <- yaw (170 * pi / 180)
  right <- yaw (-170 * pi / 180)
  negativeSign <- quaternion 0 0 0 (-1)
  let forward = Vec3 0 0 1
  pure
    ( nearV (rotateV (slerp 0.5 left right) forward) (Vec3 0 0 (-1))
        && nearV (rotateV (slerp 0.5 identityQ negativeSign) forward) forward
    )

rigTraversal :: Bool
rigTraversal = checked $ do
  yaw <- axisAngle (Vec3 0 1 0) (pi / 2)
  let another = BoneId "another-root"
  rig <- ok $ mkRig
    [ at end (Just middle) (Vec3 0 0 2)
    , at another Nothing (Vec3 5 0 0)
    , at middle (Just root) (Vec3 0 0 1)
    , BoneSpec root Nothing (Transform (Vec3 0 1 0) yaw)
    ]
  world <- ok (worldPose (restPose rig))
  tip <- worldTransform world end
  pure (map boneId (rigBones rig) == [another, root, middle, end] && nearV (translation tip) (Vec3 3 1 0))

dataValidation :: Bool
dataValidation = checked $ do
  rig <- limb 1 1
  let duplicate = mkRig [at root Nothing zeroV, at root Nothing zeroV]
      cycleDetected = mkRig [at root (Just middle) zeroV, at middle (Just root) zeroV]
      orphan = mkRig [at end (Just middle) zeroV]
      invalid = setLocalTransforms [(root, Transform (Vec3 0 (1 / 0) 0) identityQ)] (restPose rig)
      repeated = setLocalTransforms [(middle, identityTransform), (middle, identityTransform)] (restPose rig)
  pure
    ( duplicate == Left (DuplicateBone root)
        && cycleDetected == Left (CyclicHierarchy [middle, root])
        && orphan == Left (MissingParent end middle)
        && invalid == Left (InvalidLocalTransform root)
        && repeated == Left (DuplicatePoseBone middle)
    )

independentKeys :: Bool
independentKeys = checked $ do
  rig <- limb 1 1
  turn <- axisAngle (Vec3 0 0 1) (pi / 2)
  clip <- ok $ mkClip rig (ClipId "lift") 2
    [ TranslationKeys middle Step [(0.25, Vec3 2 0 0), (1, Vec3 4 0 0)]
    , RotationKeys middle Linear [(0.5, identityQ), (1.5, turn)]
    ]
  first <- sampledLocal Clamp 0 clip middle
  changed <- sampledLocal Clamp 1 clip middle
  lastKey <- sampledLocal Clamp 20 clip middle
  parent <- sampledLocal Clamp 1 clip root
  pure
    ( translation first == Vec3 2 0 0
        && translation changed == Vec3 4 0 0
        && nearV (rotateV (rotation changed) (Vec3 1 0 0)) (Vec3 (sqrt 0.5) (sqrt 0.5) 0)
        && nearV (rotateV (rotation lastKey) (Vec3 1 0 0)) (Vec3 0 1 0)
        && parent == identityTransform
    )

clipBoundaries :: Bool
clipBoundaries = checked $ do
  rig <- limb 1 1
  clip <- ok (mkClip rig (ClipId "travel") 2 [TranslationKeys root Linear [(0, zeroV), (2, Vec3 2 0 0)]])
  still <- ok (mkClip rig (ClipId "still") 0 [TranslationKeys root Step [(0, Vec3 3 1 0)]])
  first <- sampledLocal Loop 2 clip root
  lastClamped <- sampledLocal Clamp 2 clip root
  backwards <- sampledLocal Loop (-0.5) clip root
  forwards <- sampledLocal Loop 2.25 clip root
  stillPose <- sampledLocal Loop 1e308 still root
  pure (map translation [first, lastClamped, backwards, forwards, stillPose] == [zeroV, Vec3 2 0 0, Vec3 1.5 0 0, Vec3 0.25 0 0, Vec3 3 1 0])

badClips :: Bool
badClips = checked $ do
  rig <- limb 1 1
  let clip = mkClip rig (ClipId "bad") 1
      track = TranslationKeys root Linear [(0, zeroV)]
  pure
    ( clip [track, track] == Left (RepeatedChannel root TranslationProperty)
        && clip [TranslationKeys root Step [(1, zeroV), (1, zeroV)]] == Left (KeyTimesNotIncreasing root TranslationProperty 1 1)
        && clip [RotationKeys end Linear [(2, identityQ)]] == Left (InvalidKeyTime end RotationProperty 2)
        && clip [RotationKeys root Step []] == Left (EmptyChannel root RotationProperty)
    )

layerOrder :: Bool
layerOrder = checked $ do
  rig <- limb 1 1
  aroundX <- axisAngle (Vec3 1 0 0) (2 * pi / 3)
  aroundZ <- axisAngle (Vec3 0 0 1) (pi / 2)
  let rest = restPose rig
  override <- ok (setLocalTransforms [(middle, Transform (Vec3 5 0 0) identityQ), (root, Transform (Vec3 9 0 0) identityQ)] rest)
  additive <- ok (setLocalTransforms [(middle, Transform (Vec3 3 0 0) aroundZ)] rest)
  base <- ok (setLocalTransforms [(middle, Transform (Vec3 1 0 0) aroundX)] rest)
  mask <- ok (boneMask rig [(middle, 0.5)])
  subtree <- ok (subtreeMask rig middle)
  combined <- ok (blendLayers base [Layer Override 0.5 mask override, Layer (Additive rest) 1 subtree additive])
  result <- localTransform combined middle
  parent <- localTransform combined root
  pure
    ( nearV (translation result) (Vec3 4 0 0)
        && nearV (rotateV (rotation result) (Vec3 1 0 0)) (Vec3 0 0 1)
        && parent == identityTransform
    )

maskValidation :: Bool
maskValidation = checked $ do
  rig <- limb 1 1
  taller <- limb 1 2
  mask <- ok (subtreeMask rig root)
  let rest = restPose rig
      otherRest = restPose taller
  pure
    ( boneMask rig [(root, 2)] == Left (InvalidMaskWeight root 2)
        && blendLayers rest [Layer Override 1 allBones otherRest] == Left LayerRigMismatch
        && blendLayers otherRest [Layer Override 1 mask otherRest] == Left MaskRigMismatch
        && blendLayers rest [Layer (Additive otherRest) 0 allBones rest] == Left ReferenceRigMismatch
    )

retargetAxes :: Bool
retargetAxes = checked $ do
  let xAxis = Vec3 1 0 0
      yAxis = Vec3 0 1 0
  sourceYaw <- axisAngle yAxis (pi / 2)
  swing <- axisAngle xAxis (pi / 2)
  from <- ok (mkRig [BoneSpec root Nothing (Transform zeroV sourceYaw), at middle (Just root) yAxis])
  to <- ok (mkRig [at root Nothing zeroV, at middle (Just root) (Vec3 0 2 0), at end (Just middle) (Vec3 0 0.5 0)])
  mapping <- ok (retargetByName 2 from to)
  moved <- ok $ setLocalTransforms
    [(root, Transform (Vec3 0 0 1) sourceYaw), (middle, Transform (Vec3 0 1 0.25) swing)]
    (restPose from)
  target <- ok (retargetPose mapping moved)
  bindTarget <- ok (retargetPose mapping (restPose from))
  mappedParent <- localTransform target root
  mappedJoint <- localTransform target middle
  extra <- localTransform target end
  pure
    ( bindTarget == restPose to
        && nearV (translation mappedParent) (Vec3 0 0 2)
        && nearV (translation mappedJoint) (Vec3 0.5 2 0)
        && nearV (rotateV (rotation mappedJoint) yAxis) xAxis
        && translation extra == Vec3 0 0.5 0
    )

retargetValidation :: Bool
retargetValidation = checked $ do
  rig <- limb 1 1
  let missing = BoneId "absent"
  pure
    ( mkRetarget 1 rig rig [(root, missing)] == Left (MissingTargetBone missing)
        && mkRetarget 1 rig rig [(root, middle), (root, end)] == Left (RepeatedSourceBone root)
        && mkRetarget 1 rig rig [(root, middle), (end, middle)] == Left (RepeatedTargetBone middle)
    )

rotatedChain :: Bool
rotatedChain = checked $ do
  turn <- axisAngle (Vec3 0 1 0) 0.7
  let body = BoneId "body"
      origin = Transform (Vec3 3 4 5) turn
      point = transformPoint origin
  rig <- ok $ mkRig
    [ BoneSpec body Nothing origin
    , at root (Just body) zeroV
    , at middle (Just root) (Vec3 1 0 0)
    , at end (Just middle) (Vec3 1 0 0)
    ]
  let goal = point (Vec3 1 1 0)
  (posed, report) <- ok (solveTwoLink chain (IKTarget goal (point (Vec3 0 2 0))) (restPose rig))
  wrist <- jointPoint posed end
  elbow <- jointPoint posed middle
  pure (ikReach report == WithinReach && nearV wrist goal && nearV elbow (point (Vec3 0 1 0)))

rangeDiagnostics :: Bool
rangeDiagnostics = checked $ do
  rig <- limb 2 1
  let initial = restPose rig
  (_, near) <- ok (solveTwoLink chain (IKTarget (Vec3 0.2 0 0) (Vec3 0 1 0)) initial)
  (_, far) <- ok (solveTwoLink chain (IKTarget (Vec3 0 4 0) (Vec3 1 0 0)) initial)
  pure
    ( ikReach near == TooNear
        && ikMinimumReach near == 1
        && nearScalar (ikResidual near) 0.8
        && nearV (ikAchievedPoint near) (Vec3 1 0 0)
        && ikReach far == TooFar
        && ikMaximumReach far == 3
        && nearScalar (ikResidual far) 1
        && nearV (ikAchievedPoint far) (Vec3 0 3 0)
    )

equalFold :: Bool
equalFold = checked $ do
  rig <- limb 1 1
  (folded, report) <- ok (solveTwoLink chain (IKTarget zeroV (Vec3 0 3 0)) (restPose rig))
  hinge <- jointPoint folded middle
  pure (ikReach report == WithinReach && nearV (ikAchievedPoint report) zeroV && nearV hinge (Vec3 0 1 0))

reachGrid :: Bool
reachGrid = all verify [(a, b, Vec3 x y z) | (a, b) <- [(1, 1), (0.13, 0.8), (2.3, 0.4), (0.0001, 2)], x <- [-2.1, 0, 0.65], y <- [-1.25, 0, 0.35], z <- [-0.4, 0, 1.3]]
  where
    verify (a, b, goal) = checked $ do
      rig <- limb a b
      (posed, report) <- ok (solveTwoLink chain (IKTarget goal (Vec3 0.15 0.71 0.24)) (restPose rig))
      joint <- jointPoint posed middle
      tip <- jointPoint posed end
      let d = lengthV goal
          reach = min (a + b) (max (abs (a - b)) d)
      pure (nearScalar (lengthV joint) a && nearScalar (lengthV (subV tip joint)) b && nearScalar (lengthV tip) reach && nearScalar (ikResidual report) (abs (d - reach)))

chainValidation :: Bool
chainValidation = checked $ do
  rig <- limb 1 0
  let target = IKTarget zeroV (Vec3 0 1 0)
      badChain = TwoLink root end middle
  pure
    ( solveTwoLink chain target (restPose rig) == Left (DegenerateLink middle end)
        && solveTwoLink badChain target (restPose rig) == Left (InvalidChain badChain)
    )

tiltedContact :: Bool
tiltedContact = checked $ do
  rig <- limb 1 1
  let normal = Vec3 0 0.8 0.6
      heading = Vec3 0 0 1
      point = Vec3 1 0.6 0.15
      sole = Vec3 0 (-0.2) 0.15
  anchor <- ok (contactFrame point normal heading)
  (planted, report) <- ok (solveContact chain (ContactTarget anchor sole (Vec3 0 0.8 0.5) 1) (restPose rig))
  world <- ok (worldPose planted)
  endpoint <- worldTransform world end
  pure
    ( nearV (transformPoint endpoint sole) point
        && nearV (rotateV (rotation endpoint) (Vec3 0 1 0)) normal
        && nearV (rotateV (rotation endpoint) heading) (Vec3 0 (-0.6) 0.8)
        && nearScalar (contactResidual report) 0
        && contactFrame point normal normal == Left InvalidContactFrame
    )

capturedContact :: Bool
capturedContact = checked $ do
  rig <- limb 1 1
  performanceClip <- ok (mkClip rig (ClipId "step") 1 [TranslationKeys root Linear [(0, zeroV), (1, Vec3 0.4 0 0)]])
  let sole = Vec3 0 (-0.05) 0.07
      pole = Vec3 0 1 0
  first <- ok (sampleClip Clamp 0 performanceClip)
  later <- ok (sampleClip Clamp 1 performanceClip)
  anchor <- ok (captureContact first end sole)
  (atZero, _) <- ok (solveContact chain (ContactTarget anchor sole pole 0) later)
  (atHalf, half) <- ok (solveContact chain (ContactTarget anchor sole pole 0.5) later)
  (atFull, full) <- ok (solveContact chain (ContactTarget anchor sole pole 1) later)
  finalAnchor <- ok (captureContact atFull end sole)
  halfAnchor <- ok (captureContact atHalf end sole)
  pure
    ( atZero == later
        && nearV (translation finalAnchor) (translation anchor)
        && nearV (translation halfAnchor) (addV (translation anchor) (Vec3 0.2 0 0))
        && nearScalar (contactResidual full) 0
        && nearScalar (contactResidual half) 0
    )

limitedGaze :: Bool
limitedGaze = checked $ do
  rig <- limb 1 1
  let forward = Vec3 0 0 1
  aimed <- ok (aimBone end forward (GazeTarget (Vec3 9 0 0) 0.5 (pi / 3)) (restPose rig))
  world <- ok (worldPose aimed)
  gaze <- worldTransform world end
  pure (nearV (rotateV (rotation gaze) forward) (Vec3 0.5 0 (sqrt 0.75)))

gazeBoundaries :: Bool
gazeBoundaries = checked $ do
  rig <- limb 1 1
  let rest = restPose rig
      forward = Vec3 0 0 1
  turned <- ok (aimBone root forward (GazeTarget (Vec3 0 0 (-3)) 1 pi) rest)
  aimed <- localTransform turned root
  pure
    ( nearV (rotateV (rotation aimed) forward) (Vec3 0 0 (-1))
        && aimBone root forward (GazeTarget zeroV 1 pi) rest == Right rest
        && aimBone root forward (GazeTarget zeroV 1 4) rest == Left (InvalidAngularLimit 4)
    )

actionCues :: Bool
actionCues = checked $ do
  rig <- limb 1 1
  clip <- ok (mkClip rig (ClipId "speak") 1 [TranslationKeys root Linear [(0, zeroV), (1, Vec3 1 0 0)]])
  let start = TimedCue 0 (PlayMotion (clipId clip))
      voice = TimedCue 0.25 (PlayVoice (VoiceId "good-evening"))
      mark = TimedCue 0.25 (MotionMarker "turn")
      done = TimedCue 1 (MotionMarker "done")
  performing <- ok (mkPerformance clip [done, voice, start, mark])
  first <- ok (stepPerformance Nothing 0 performing)
  change <- ok (stepPerformance (Just 0) 0.25 performing)
  same <- ok (stepPerformance (Just 0.25) 0.25 performing)
  late <- ok (stepPerformance (Just 0.25) 1.2 performing)
  final <- localTransform (framePose late) root
  pure (map frameCues [first, change, same, late] == [[start], [voice, mark], [], [done]] && translation final == Vec3 1 0 0)

cueValidation :: Bool
cueValidation = checked $ do
  track <- ok (mkCueTrack 1 [TimedCue 0.5 (MotionMarker "signal")])
  pure
    ( mkCueTrack 1 [TimedCue 2 (MotionMarker "late")] == Left (InvalidCueTime 2)
        && mkCueTrack 1 [TimedCue 0 (PlayVoice (VoiceId " "))] == Left (BlankCueName (PlayVoice (VoiceId " ")))
        && cuesBetween (Just 1) 0.5 track == Left (ReversedCueInterval 1 0.5)
    )

root, middle, end :: BoneId
root = BoneId "root"
middle = BoneId "middle"
end = BoneId "end"

chain :: TwoLink
chain = TwoLink root middle end

at :: BoneId -> Maybe BoneId -> Vec3 -> BoneSpec
at bone parent position = BoneSpec bone parent (Transform position identityQ)

limb :: Double -> Double -> Maybe Rig
limb first second = ok $ mkRig
  [ at root Nothing zeroV
  , at middle (Just root) (Vec3 first 0 0)
  , at end (Just middle) (Vec3 second 0 0)
  ]

sampledLocal :: Playback -> Double -> Clip -> BoneId -> Maybe Transform
sampledLocal playback time clip bone = ok (sampleClip playback time clip) >>= (`localTransform` bone)

jointPoint :: Pose -> BoneId -> Maybe Vec3
jointPoint pose bone = do
  world <- ok (worldPose pose)
  translation <$> worldTransform world bone

nearScalar :: Double -> Double -> Bool
nearScalar a b = abs (a - b) < 1e-8

nearV :: Vec3 -> Vec3 -> Bool
nearV a b = nearScalar (lengthV (subV a b)) 0

ok :: Either a b -> Maybe b
ok = either (const Nothing) Just

checked :: Maybe Bool -> Bool
checked = maybe False id
