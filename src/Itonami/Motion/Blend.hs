-- | Pose composition and bind-relative retargeting.
module Itonami.Motion.Blend
  ( BoneMask
  , allBones
  , boneMask
  , subtreeMask
  , LayerMode (..)
  , Layer (..)
  , BlendError (..)
  , blendLayers
  , Retarget
  , RetargetError (..)
  , mkRetarget
  , retargetByName
  , retargetPose
  ) where

import Control.Monad (foldM, unless)
import qualified Data.Foldable as Foldable
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Itonami.Motion.Math
import Itonami.Motion.Rig

data BoneMask = AllBones | BoneMask !Rig !(Map.Map BoneId Double)
  deriving (Eq, Show)

allBones :: BoneMask
allBones = AllBones

-- | Each supplied bone weight is in @[0,1]@. Omitted bones have weight zero.
boneMask :: Rig -> [(BoneId, Double)] -> Either BlendError BoneMask
boneMask rig entries = BoneMask rig <$> foldM include Map.empty entries
  where
    include known (bone, weight)
      | Map.member bone known = Left (RepeatedMaskBone bone)
      | boneSpec rig bone == Nothing = Left (UnknownMaskBone bone)
      | not (validWeight weight) = Left (InvalidMaskWeight bone weight)
      | otherwise = Right (Map.insert bone weight known)

-- | Unit weight on the named bone and all its descendants.
subtreeMask :: Rig -> BoneId -> Either BlendError BoneMask
subtreeMask rig root = case boneSpec rig root of
  Nothing -> Left (UnknownMaskBone root)
  Just _ -> Right (BoneMask rig (Map.fromSet (const 1) selected))
  where
    selected = Foldable.foldl' include Set.empty (rigBones rig)
    include known (BoneSpec bone parent _)
      | bone == root || maybe False (`Set.member` known) parent = Set.insert bone known
      | otherwise = known

-- | Additive layers apply a delta measured against the supplied reference pose.
data LayerMode = Override | Additive !Pose
  deriving (Eq, Show)

data Layer = Layer
  { layerMode :: !LayerMode
  , layerWeight :: !Double
  , layerMask :: !BoneMask
  , layerPose :: !Pose
  }
  deriving (Eq, Show)

data BlendError
  = UnknownMaskBone !BoneId
  | RepeatedMaskBone !BoneId
  | InvalidMaskWeight !BoneId !Double
  | InvalidLayerWeight !Double
  | LayerRigMismatch
  | ReferenceRigMismatch
  | MaskRigMismatch
  | BlendPoseError !PoseError
  deriving (Eq, Show)

validWeight :: Double -> Bool
validWeight weight = 0 <= weight && weight <= 1

-- | Apply layers in input order. Each bone uses layer weight times mask
-- weight. An additive rotation composes the reference-relative delta in the
-- current bone's frame, and its translation delta uses parent space.
blendLayers :: Pose -> [Layer] -> Either BlendError Pose
blendLayers initial = foldM applyLayer initial
  where
    rig = poseRig initial
    applyLayer current (Layer mode weight mask target) = do
      unless (validWeight weight) (Left (InvalidLayerWeight weight))
      unless (poseRig target == rig) (Left LayerRigMismatch)
      case mode of
        Override -> pure ()
        Additive reference -> unless (poseRig reference == rig) (Left ReferenceRigMismatch)
      masked <- case mask of
        AllBones -> Right [(boneId bone, 1) | bone <- rigBones rig]
        BoneMask maskRig weights
          | maskRig == rig -> Right (Map.toAscList weights)
          | otherwise -> Left MaskRigMismatch
      let weights = [(bone, amount) | (bone, maskWeight) <- masked, let amount = weight * maskWeight, amount > 0]
      updates <- traverse (applyBone current mode target) weights
      either (Left . BlendPoseError) Right (setLocalTransforms updates current)
    applyBone current mode target (bone, weight) = do
      start <- require current bone
      end <- require target bone
      result <- case mode of
        Override -> pure (interpolateTransform weight start end)
        Additive reference -> additive weight start end <$> require reference bone
      pure (bone, result)
    require pose bone = maybe (Left (BlendPoseError (UnknownPoseBone bone))) Right (localTransform pose bone)

    additive weight base sample reference
      | sample == reference = base
      | otherwise =
          let positionDelta = subV (scaleV weight (translation sample)) (scaleV weight (translation reference))
              rotationDelta = multiplyQ (inverseQ (rotation reference)) (rotation sample)
           in Transform (addV (translation base) positionDelta) (multiplyQ (rotation base) (slerp weight identityQ rotationDelta))

data BoneTransfer = BoneTransfer
  { transferSource :: !BoneId
  , transferTarget :: !BoneId
  , sourceRest :: !Transform
  , targetRest :: !Transform
  , boneBasis :: !Quaternion
  , parentBasis :: !Quaternion
  , offsetRatio :: !Double
  }
  deriving (Eq, Show)

data Retarget = Retarget !Rig !Rig ![BoneTransfer]
  deriving (Eq, Show)

data RetargetError
  = InvalidRootTranslationScale !Double
  | MissingSourceBone !BoneId
  | MissingTargetBone !BoneId
  | RepeatedSourceBone !BoneId
  | RepeatedTargetBone !BoneId
  | InvalidOffsetRatio !BoneId !BoneId
  | RetargetRigMismatch
  | RetargetPoseError !PoseError
  deriving (Eq, Show)

-- | Pair source and target bones. The scale applies to root translation and
-- to mapped bones with zero-length source bind offsets. Other bones scale
-- their position deltas by the ratio of target and source bind offset lengths.
mkRetarget :: Double -> Rig -> Rig -> [(BoneId, BoneId)] -> Either RetargetError Retarget
mkRetarget rootScale source target mapping
  | not (finite rootScale) || rootScale < 0 = Left (InvalidRootTranslationScale rootScale)
  | otherwise = do
      sourceWorld <- liftPoseError (worldPose (restPose source))
      targetWorld <- liftPoseError (worldPose (restPose target))
      (_, _, transfers) <- foldM (build sourceWorld targetWorld) (Set.empty, Set.empty, []) mapping
      pure (Retarget source target (reverse transfers))
  where
    build sourceWorld targetWorld (sources, targets, transfers) (from, to) = do
      unless (Set.notMember from sources) (Left (RepeatedSourceBone from))
      unless (Set.notMember to targets) (Left (RepeatedTargetBone to))
      BoneSpec _ fromParent fromRest <- require (MissingSourceBone from) (boneSpec source from)
      BoneSpec _ toParent toRest <- require (MissingTargetBone to) (boneSpec target to)
      fromWorld <- require (MissingSourceBone from) (worldTransform sourceWorld from)
      toWorld <- require (MissingTargetBone to) (worldTransform targetWorld to)
      fromParentRotation <- parentRotation MissingSourceBone sourceWorld fromParent
      toParentRotation <- parentRotation MissingTargetBone targetWorld toParent
      let sourceLength = lengthV (translation fromRest)
          targetLength = lengthV (translation toRest)
          scale
            | fromParent == Nothing || toParent == Nothing || sourceLength == 0 = rootScale
            | otherwise = targetLength / sourceLength
          bones = multiplyQ (inverseQ (rotation toWorld)) (rotation fromWorld)
          parents = multiplyQ (inverseQ toParentRotation) fromParentRotation
          transfer = BoneTransfer from to fromRest toRest bones parents scale
      unless (finite scale) (Left (InvalidOffsetRatio from to))
      pure (Set.insert from sources, Set.insert to targets, transfer : transfers)
    parentRotation _ _ Nothing = Right identityQ
    parentRotation missing world (Just bone) = rotation <$> require (missing bone) (worldTransform world bone)
    require failure = maybe (Left failure) Right

-- | Build a mapping from the bone identifiers shared by both rigs.
retargetByName :: Double -> Rig -> Rig -> Either RetargetError Retarget
retargetByName rootScale source target = mkRetarget rootScale source target mapping
  where
    mapping = [(name, name) | BoneSpec name _ _ <- rigBones source, boneSpec target name /= Nothing]

-- | Transfer the animation relative to each rig's bind axes and proportions.
-- Target bones outside the mapping take their bind transforms.
retargetPose :: Retarget -> Pose -> Either RetargetError Pose
retargetPose (Retarget source target transfers) pose = do
  unless (poseRig pose == source) (Left RetargetRigMismatch)
  updates <- traverse move transfers
  liftPoseError (setLocalTransforms updates (restPose target))
  where
    move transfer = do
      let from = transferSource transfer
          to = transferTarget transfer
          bindFrom = sourceRest transfer
          bindTo = targetRest transfer
          basis = boneBasis transfer
      local <- maybe (Left (MissingSourceBone from)) Right (localTransform pose from)
      let positionDelta = subV (translation local) (translation bindFrom)
          moved
            | offsetRatio transfer == 0 = zeroV
            | otherwise = scaleV (offsetRatio transfer) (rotateV (parentBasis transfer) positionDelta)
          localDelta = multiplyQ (inverseQ (rotation bindFrom)) (rotation local)
          worldDelta = multiplyQ (multiplyQ basis localDelta) (inverseQ basis)
          result
            | local == bindFrom = bindTo
            | otherwise = Transform (addV (translation bindTo) moved) (multiplyQ (rotation bindTo) worldDelta)
      pure (to, result)

liftPoseError :: Either PoseError a -> Either RetargetError a
liftPoseError = either (Left . RetargetPoseError) Right
