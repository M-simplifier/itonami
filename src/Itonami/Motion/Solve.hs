-- | Model-space limb IK, contact constraints and gaze.
module Itonami.Motion.Solve
  ( TwoLink (..)
  , IKTarget (..)
  , Reach (..)
  , IKResult (..)
  , SolveError (..)
  , solveTwoLink
  , ContactTarget (..)
  , ContactResult (..)
  , contactFrame
  , captureContact
  , solveContact
  , GazeTarget (..)
  , aimBone
  ) where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Itonami.Motion.Math
import Itonami.Motion.Rig

-- | The root, middle and endpoint of a direct chain such as hip, knee, ankle.
data TwoLink = TwoLink !BoneId !BoneId !BoneId
  deriving (Eq, Show)

data IKTarget = IKTarget
  { ikTargetPoint :: !Vec3
  , ikPolePoint :: !Vec3
  }
  deriving (Eq, Show)

data Reach = WithinReach | TooNear | TooFar
  deriving (Eq, Show)

-- | Range and final endpoint as measured in model space. Distances are metres.
data IKResult = IKResult
  { ikReach :: !Reach
  , ikMinimumReach :: !Double
  , ikMaximumReach :: !Double
  , ikRequestedDistance :: !Double
  , ikAchievedPoint :: !Vec3
  , ikResidual :: !Double
  }
  deriving (Eq, Show)

data SolveError
  = MissingSolveBone !BoneId
  | InvalidChain !TwoLink
  | DegenerateLink !BoneId !BoneId
  | InvalidIKTarget
  | InvalidPole
  | InvalidContactFrame
  | InvalidContactOffset
  | InvalidGazeAxis
  | InvalidGazePoint
  | InvalidAngularLimit !Double
  | InvalidSolveWeight !Double
  | UnrepresentableSolve
  | SolvePoseError !PoseError
  deriving (Eq, Show)

data ChainPose = ChainPose
  { rootLocal :: !Transform
  , middleLocal :: !Transform
  , endLocal :: !Transform
  , rootWorld :: !Transform
  , middleWorld :: !Transform
  , endWorld :: !Transform
  , upperLength :: !Double
  , lowerLength :: !Double
  }

-- | Turn the root and middle bones toward a target using the pole point to
-- choose the bend. Targets beyond the attainable distance produce a pose at
-- the nearest reachable distance and a 'Reach' diagnostic.
solveTwoLink :: TwoLink -> IKTarget -> Pose -> Either SolveError (Pose, IKResult)
solveTwoLink chain target pose = do
  joints <- readChain chain pose
  (solved, result, _) <- fitTwoLink chain joints target pose
  pure (solved, result)

readChain :: TwoLink -> Pose -> Either SolveError ChainPose
readChain chain@(TwoLink root middle end) pose = do
  base <- requireBone root (localTransform pose root)
  middleSpec <- requireBone middle (boneSpec (poseRig pose) middle)
  endSpec <- requireBone end (boneSpec (poseRig pose) end)
  unless (boneParent middleSpec == Just root && boneParent endSpec == Just middle) (Left (InvalidChain chain))
  joint <- requireBone middle (localTransform pose middle)
  tip <- requireBone end (localTransform pose end)
  let upper = lengthV (translation joint)
      lower = lengthV (translation tip)
  unless (upper > 0 && finite upper) (Left (DegenerateLink root middle))
  unless (lower > 0 && finite lower) (Left (DegenerateLink middle end))
  unless (finite (upper + lower)) (Left UnrepresentableSolve)
  world <- liftPose (worldPose pose)
  baseWorld <- requireBone root (worldTransform world root)
  jointWorld <- requireBone middle (worldTransform world middle)
  tipWorld <- requireBone end (worldTransform world end)
  pure (ChainPose base joint tip baseWorld jointWorld tipWorld upper lower)

fitTwoLink :: TwoLink -> ChainPose -> IKTarget -> Pose -> Either SolveError (Pose, IKResult, WorldPose)
fitTwoLink (TwoLink root middle end) joints (IKTarget goal pole) pose = do
  unless (finiteV goal) (Left InvalidIKTarget)
  unless (finiteV pole && finiteV poleOffset) (Left InvalidPole)
  unless (finite distance) (Left UnrepresentableSolve)
  rootTurn <- requireTurn (rotationBetween currentUpper wantedUpper)
  let aimedRoot = multiplyQ rootTurn (rotation (rootWorld joints))
      movedMiddle = multiplyQ rootTurn (rotation (middleWorld joints))
      movedLower = rotateV movedMiddle (translation (endLocal joints))
  middleTurn <- requireTurn (rotationBetween movedLower wantedLower)
  let aimedMiddle = multiplyQ middleTurn movedMiddle
      base = rootLocal joints
      joint = middleLocal joints
      baseRotation = inLocalFrame (rotation base) (rotation (rootWorld joints)) aimedRoot
      jointRotation = multiplyQ (inverseQ aimedRoot) aimedMiddle
  solved <- liftPose (setLocalTransforms [(root, base {rotation = baseRotation}), (middle, joint {rotation = jointRotation})] pose)
  world <- liftPose (worldPose solved)
  achieved <- translation <$> requireBone end (worldTransform world end)
  result <- measureIK joints goal achieved
  pure (solved, result, world)
  where
    position = translation (rootWorld joints)
    targetOffset = subV goal position
    poleOffset = subV pole position
    currentUpper = rotateV (rotation (rootWorld joints)) (translation (middleLocal joints))
    currentEnd = subV (translation (endWorld joints)) position
    aim = fromMaybe (Vec3 0 0 1) (normalizeV targetOffset <|> normalizeV currentEnd <|> normalizeV currentUpper)
    bend = fromMaybe (perpendicular aim) (projectDirection aim poleOffset <|> projectDirection aim currentUpper)
    distance = lengthV targetOffset
    (wantedUpper, wantedLower) = aimLinks (upperLength joints) (lowerLength joints) distance aim bend
    requireTurn = maybe (Left UnrepresentableSolve) Right

-- Compute directions in a root-relative plane. The smaller link determines
-- the shared height to retain precision when one segment is much shorter.
aimLinks :: Double -> Double -> Double -> Vec3 -> Vec3 -> (Vec3, Vec3)
aimLinks upper lower distance direction bend
  | distance >= upper + lower = (direction, direction)
  | distance == 0 && upper == lower = (bend, scaleV (-1) bend)
  | distance <= abs (upper - lower) =
      if upper > lower then (direction, scaleV (-1) direction) else (scaleV (-1) direction, direction)
  | otherwise =
      let halfDistance = distance / 2
          projection = ((upper - lower) / distance) * (upper / 2 + lower / 2)
          cosineA = clampCosine ((halfDistance + projection) / upper)
          cosineB = clampCosine ((halfDistance - projection) / lower)
          sine c = sqrt ((1 - c) * (1 + c))
          height = if upper <= lower then upper * sine cosineA else lower * sine cosineB
       in ( addV (scaleV cosineA direction) (scaleV (height / upper) bend)
          , subV (scaleV cosineB direction) (scaleV (height / lower) bend)
          )
  where
    clampCosine x = max (-1) (min 1 x)

measureIK :: ChainPose -> Vec3 -> Vec3 -> Either SolveError IKResult
measureIK joints goal achieved = do
  unless (finite distance && finite residual) (Left UnrepresentableSolve)
  let reach
        | distance < nearest = TooNear
        | distance > farthest = TooFar
        | otherwise = WithinReach
  pure (IKResult reach nearest farthest distance achieved residual)
  where
    distance = lengthV (subV goal (translation (rootWorld joints)))
    residual = lengthV (subV goal achieved)
    nearest = abs (upperLength joints - lowerLength joints)
    farthest = upperLength joints + lowerLength joints

-- Project a direction onto the plane orthogonal to a unit normal.
projectDirection :: Vec3 -> Vec3 -> Maybe Vec3
projectDirection normal heading = do
  unit <- normalizeV heading
  let projected = subV unit (scaleV (dotV unit normal) normal)
  if lengthV projected > 1e-12 then normalizeV projected else Nothing

-- | A desired model-space frame at the contact point. The point is given in
-- the endpoint's local space. The pole is in model space and weight in @[0,1]@.
data ContactTarget = ContactTarget
  { contactAnchor :: !Transform
  , contactOffset :: !Vec3
  , contactPole :: !Vec3
  , contactWeight :: !Double
  }
  deriving (Eq, Show)

data ContactResult = ContactResult
  { contactIK :: !IKResult
  , contactAchievedPoint :: !Vec3
  -- | Distance from the actual point to the weighted contact goal.
  , contactResidual :: !Double
  }
  deriving (Eq, Show)

-- | A contact frame with local +Y following the surface normal and local
-- +Z following the given heading projected onto the contact plane.
contactFrame :: Vec3 -> Vec3 -> Vec3 -> Either SolveError Transform
contactFrame position normal heading = do
  unless (finiteV position) (Left InvalidContactFrame)
  up <- requireDirection (normalizeV normal)
  forward <- requireDirection (projectDirection up heading)
  tilt <- requireDirection (rotationBetween (Vec3 0 1 0) up)
  let tiltedForward = rotateV tilt (Vec3 0 0 1)
      angle = atan2 (dotV up (crossV tiltedForward forward)) (dotV tiltedForward forward)
  yaw <- requireDirection (axisAngle up angle)
  pure (Transform position (multiplyQ yaw tilt))
  where
    requireDirection :: Maybe a -> Either SolveError a
    requireDirection = maybe (Left InvalidContactFrame) Right

-- | Capture an endpoint's current contact frame for reuse on later frames.
captureContact :: Pose -> BoneId -> Vec3 -> Either SolveError Transform
captureContact pose bone offset = do
  unless (finiteV offset) (Left InvalidContactOffset)
  world <- liftPose (worldPose pose)
  endpoint <- requireBone bone (worldTransform world bone)
  let position = transformPoint endpoint offset
  unless (finiteV position) (Left UnrepresentableSolve)
  pure (Transform position (rotation endpoint))

-- | Hold a local point of an endpoint to a model-space contact frame. The
-- solve blends contact position and orientation with the incoming pose, solves
-- for the joint pivot, and then sets the endpoint orientation.
solveContact :: TwoLink -> ContactTarget -> Pose -> Either SolveError (Pose, ContactResult)
solveContact chain@(TwoLink _ middle end) (ContactTarget anchor offset pole weight) pose = do
  checkWeight weight
  unless (finiteV (translation anchor)) (Left InvalidContactFrame)
  unless (finiteV offset) (Left InvalidContactOffset)
  unless (finiteV pole) (Left InvalidPole)
  joints <- readChain chain pose
  let tip = endWorld joints
      currentPoint = transformPoint tip offset
      weightedPoint = lerpV weight currentPoint (translation anchor)
      wantedRotation = slerp weight (rotation tip) (rotation anchor)
      goal = subV weightedPoint (rotateV wantedRotation offset)
      weightedPole = lerpV weight (translation (middleWorld joints)) pole
  unless (finiteV currentPoint && finiteV weightedPoint) (Left UnrepresentableSolve)
  if weight == 0
    then do
      result <- measureIK joints (translation tip) (translation tip)
      pure (pose, ContactResult result currentPoint 0)
    else do
      (solved, result, world) <- fitTwoLink chain joints (IKTarget goal weightedPole) pose
      parent <- requireBone middle (worldTransform world middle)
      let endpoint = (endLocal joints) {rotation = multiplyQ (inverseQ (rotation parent)) wantedRotation}
          achievedPoint = addV (ikAchievedPoint result) (rotateV wantedRotation offset)
          residual = lengthV (subV weightedPoint achievedPoint)
      unless (finite residual) (Left UnrepresentableSolve)
      planted <- liftPose (setLocalTransforms [(end, endpoint)] solved)
      pure (planted, ContactResult result achievedPoint residual)

-- | A model-space point, blend weight and maximum angular correction in radians.
data GazeTarget = GazeTarget
  { gazePoint :: !Vec3
  , gazeWeight :: !Double
  , gazeMaxRadians :: !Double
  }
  deriving (Eq, Show)

-- | Turn a bone's local forward vector toward a model-space point. Weight
-- scales the angular correction after it is limited. A coincident point
-- yields a zero correction.
aimBone :: BoneId -> Vec3 -> GazeTarget -> Pose -> Either SolveError Pose
aimBone bone axis (GazeTarget goal weight limit) pose = do
  checkWeight weight
  unless (0 <= limit && limit <= pi) (Left (InvalidAngularLimit limit))
  unless (finiteV goal) (Left InvalidGazePoint)
  localAxis <- maybe (Left InvalidGazeAxis) Right (normalizeV axis)
  world <- liftPose (worldPose pose)
  current <- requireBone bone (worldTransform world bone)
  let offset = subV goal (translation current)
  unless (finiteV offset) (Left UnrepresentableSolve)
  case normalizeV offset of
    Nothing -> pure pose
    Just desired -> do
      let currentAxis = rotateV (rotation current) localAxis
      (axisOfTurn, angle) <- maybe (Left UnrepresentableSolve) Right (rotationAxisAngle currentAxis desired)
      let applied = min limit angle * weight
      if applied == 0
        then pure pose
        else do
          turn <- maybe (Left UnrepresentableSolve) Right (axisAngle axisOfTurn applied)
          local <- requireBone bone (localTransform pose bone)
          let aimed = multiplyQ turn (rotation current)
              updated = local {rotation = inLocalFrame (rotation local) (rotation current) aimed}
          liftPose (setLocalTransforms [(bone, updated)] pose)

inLocalFrame :: Quaternion -> Quaternion -> Quaternion -> Quaternion
inLocalFrame local oldWorld newWorld = multiplyQ local (multiplyQ (inverseQ oldWorld) newWorld)

checkWeight :: Double -> Either SolveError ()
checkWeight weight = unless (0 <= weight && weight <= 1) (Left (InvalidSolveWeight weight))

requireBone :: BoneId -> Maybe a -> Either SolveError a
requireBone bone = maybe (Left (MissingSolveBone bone)) Right

liftPose :: Either PoseError a -> Either SolveError a
liftPose = either (Left . SolvePoseError) Right
