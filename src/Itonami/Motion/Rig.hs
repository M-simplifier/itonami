-- | Validated bone hierarchies and local poses.
module Itonami.Motion.Rig
  ( BoneId (..)
  , BoneSpec (..)
  , Rig
  , RigError (..)
  , mkRig
  , rigBones
  , boneSpec
  , Pose
  , PoseError (..)
  , restPose
  , poseRig
  , localTransform
  , setLocalTransforms
  , WorldPose
  , worldPose
  , worldTransform
  , worldTransforms
  ) where

import Control.Monad (foldM, unless)
import Data.Char (isSpace)
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Itonami.Motion.Math

newtype BoneId = BoneId String
  deriving (Eq, Ord, Show)

-- | A named bone, its parent (if any), and its parent-relative bind transform.
data BoneSpec = BoneSpec
  { boneId :: !BoneId
  , boneParent :: !(Maybe BoneId)
  , boneRest :: !Transform
  }
  deriving (Eq, Show)

data Rig = Rig ![BoneSpec] !(Map.Map BoneId BoneSpec)
  deriving (Show)

instance Eq Rig where
  Rig _ left == Rig _ right = left == right

data RigError
  = BlankBoneId !BoneId
  | DuplicateBone !BoneId
  | MissingParent !BoneId !BoneId
  | InvalidBindTransform !BoneId
  -- | Bones unable to reach a root because of a cycle.
  | CyclicHierarchy ![BoneId]
  deriving (Eq, Show)

-- | Validate a forest of bones. Callers can supply them in any order.
mkRig :: [BoneSpec] -> Either RigError Rig
mkRig specs = do
  known <- foldM register Map.empty specs
  traverse_ (checkParent known) specs
  let children = foldr (\bone -> Map.insertWith (++) (boneParent bone) [bone]) Map.empty specs
      descendants = traverseBones children (Map.findWithDefault [] Nothing children)
  if length descendants == Map.size known
    then Right (Rig descendants known)
    else
      let visited = Set.fromList (map boneId descendants)
       in Left (CyclicHierarchy (Map.keys (Map.withoutKeys known visited)))
  where
    register known spec@(BoneSpec key@(BoneId name) _ bind)
      | all isSpace name = Left (BlankBoneId key)
      | Map.member key known = Left (DuplicateBone key)
      | not (finiteV (translation bind)) = Left (InvalidBindTransform key)
      | otherwise = Right (Map.insert key spec known)
    checkParent known (BoneSpec key parent _) = traverse_ check parent
      where
        check parentId = unless (Map.member parentId known) (Left (MissingParent key parentId))
    traverseBones _ [] = []
    traverseBones children (bone : pending) =
      bone : traverseBones children (Map.findWithDefault [] (Just (boneId bone)) children ++ pending)

-- | Parents precede their descendants. Roots and siblings retain input order.
rigBones :: Rig -> [BoneSpec]
rigBones (Rig ordered _) = ordered

boneSpec :: Rig -> BoneId -> Maybe BoneSpec
boneSpec (Rig _ known) key = Map.lookup key known

data Pose = Pose !Rig !(Map.Map BoneId Transform)
  deriving (Eq, Show)

data PoseError
  = UnknownPoseBone !BoneId
  | DuplicatePoseBone !BoneId
  | InvalidLocalTransform !BoneId
  | InvalidWorldTransform !BoneId
  deriving (Eq, Show)

restPose :: Rig -> Pose
restPose rig@(Rig _ known) = Pose rig (Map.map boneRest known)

poseRig :: Pose -> Rig
poseRig (Pose rig _) = rig

localTransform :: Pose -> BoneId -> Maybe Transform
localTransform (Pose _ locals) key = Map.lookup key locals

-- | Replace selected local transforms. An update is atomic on validation failure.
setLocalTransforms :: [(BoneId, Transform)] -> Pose -> Either PoseError Pose
setLocalTransforms updates (Pose rig locals) = do
  (changed, _) <- foldM apply (locals, Set.empty) updates
  pure (Pose rig changed)
  where
    apply (current, seen) (key, value)
      | Set.member key seen = Left (DuplicatePoseBone key)
      | Map.notMember key current = Left (UnknownPoseBone key)
      | not (finiteV (translation value)) = Left (InvalidLocalTransform key)
      | otherwise = Right (Map.insert key value current, Set.insert key seen)

newtype WorldPose = WorldPose (Map.Map BoneId Transform)
  deriving (Eq, Show)

-- | Accumulate local transforms in model space, with each root's local
-- transform measured from the model origin.
worldPose :: Pose -> Either PoseError WorldPose
worldPose pose@(Pose rig _) = WorldPose <$> foldM accumulate Map.empty (rigBones rig)
  where
    accumulate known (BoneSpec key parent _) = do
      local <- require key (localTransform pose key)
      global <- case parent of
        Nothing -> pure local
        Just parentId -> (`composeTransform` local) <$> require parentId (Map.lookup parentId known)
      if finiteV (translation global)
        then Right (Map.insert key global known)
        else Left (InvalidWorldTransform key)
    require key = maybe (Left (UnknownPoseBone key)) Right

worldTransform :: WorldPose -> BoneId -> Maybe Transform
worldTransform (WorldPose known) key = Map.lookup key known

-- | All world transforms in ascending order by bone identifier.
worldTransforms :: WorldPose -> [(BoneId, Transform)]
worldTransforms (WorldPose known) = Map.toAscList known
