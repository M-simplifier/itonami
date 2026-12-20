-- | Pure glTF 2.0 import for triangle geometry, skeletal animation and colors.
module Itonami.Asset
  ( Asset
  , AssetError(..)
  , describeAssetError
  , SkinInfo(..)
  , DrawPrimitive(..)
  , DrawVertex(..)
  , Material(..)
  , RGBA(..)
  , AlphaMode(..)
  , loadGLB
  , loadGLTF
  , assetRig
  , assetRestPose
  , assetNodes
  , assetSkins
  , assetAnimations
  , deformAsset
  , assetSummary
  , inspectGLB
  ) where

import Control.Monad (foldM, forM_, when, (>=>))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Foldable as Foldable
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import Itonami.Asset.Binary
import Itonami.Asset.Geometry
import Itonami.Asset.Schema
import Itonami.Json (J(..), decode)
import qualified Itonami.Motion as Motion
import Itonami.Motion (BoneId(..), Transform(..), Vec3)

-- | A validated glTF asset with a selected scene and imported motion clips.
data Asset = Asset
  { importedRig :: !Motion.Rig
  , importedNodes :: ![(BoneId, Maybe String)]
  , importedScales :: !(Map.Map BoneId Vec3)
  , importedSkins :: ![SkinInfo]
  , importedAnimations :: ![(String, Motion.Clip)]
  , importedInstances :: ![Instance]
  , importedMeshCount :: !Int
  , importedSceneCount :: !Int
  }

-- | The joint order used by JOINTS_0, with the optional common skeleton node.
data SkinInfo = SkinInfo
  { skinName :: !(Maybe String)
  , skinSkeleton :: !(Maybe BoneId)
  , skinJoints :: ![BoneId]
  } deriving (Eq, Show)

data Node = Node
  { nodeName :: !(Maybe String)
  , nodeRest :: !Transform
  , nodeScale :: !Vec3
  , nodeChildren :: ![Int]
  , nodeMesh :: !(Maybe Int)
  , nodeSkin :: !(Maybe Int)
  }

data Skin = Skin !SkinInfo ![(BoneId, Affine)]

data Instance = Instance !BoneId ![Primitive] !(Maybe Skin)

-- | Read a version-2 GLB with its resources embedded in the BIN chunk.
loadGLB :: BS.ByteString -> Either AssetError Asset
loadGLB bytes = do
  (json, bin) <- decodeGLB bytes
  loadDocument (Embedded bin) json

-- | Read UTF-8 .gltf JSON and one application-resolved byte string per buffer
-- declaration, in declaration order. This function performs no file or URI IO.
loadGLTF :: BS.ByteString -> [BS.ByteString] -> Either AssetError Asset
loadGLTF json buffers = loadDocument (Provided buffers) json

loadDocument :: BufferSource -> BS.ByteString -> Parsed Asset
loadDocument source json = do
  jsonText <- either (\_ -> invalid "Expected UTF-8 JSON.") Right (UTF8.decodeUtf8' json)
  document <- either invalid Right (decode (Text.unpack jsonText)) >>= object
  asset <- required "asset" object document
  version <- required "version" string asset
  minimumVersion <- optional "minVersion" string asset
  when (version /= "2.0" || maybe False (/= "2.0") minimumVersion) (unsupported "Expected glTF version 2.0.")
  extensions <- items "extensionsRequired" string document
  forM_ extensions $ \name -> when (name /= unlitExtension) (unsupported ("Required extension " ++ show name ++ "."))
  accessors <- decodeAccessors source document
  materials <- table <$> items "materials" parseMaterial document
  meshes <- table <$> items "meshes" (parseMesh accessors materials) document
  nodes <- table <$> items "nodes" parseNode document
  parents <- nodeParents nodes
  rig <- importRig nodes parents
  skins <- table <$> items "skins" (parseSkin accessors nodes parents) document
  instances <- importInstances nodes meshes skins
  (sceneCount, sceneNodes) <- selectScene document nodes parents
  let selected = catMaybes (map (`IM.lookup` instances) sceneNodes)
      visible = Set.fromList (map boneKey sceneNodes)
  forM_ selected (validateVisibleJoints visible)
  animations <- table <$> items "animations" object document
  clips <- traverse (uncurry (parseAnimation accessors nodes rig)) (IM.toAscList animations)
  let names = [(boneKey i, nodeName node) | (i,node) <- IM.toAscList nodes]
      scales = Map.fromList [(boneKey i, nodeScale node) | (i,node) <- IM.toAscList nodes]
  pure (Asset rig names scales [info | Skin info _ <- IM.elems skins] clips selected (IM.size meshes) sceneCount)

parseNode :: J -> Parsed Node
parseNode item = do
  fields <- object item
  rejectProperty "matrix" fields
  rejectProperty "weights" fields
  name <- optional "name" string fields
  position <- withDefault zero "translation" (numbers >=> vec3) fields
  rotation <- withDefault Motion.identityQ "rotation" (numbers >=> quaternion 0.002) fields
  scaling <- withDefault one "scale" (numbers >=> vec3) fields
  children <- withDefault [] "children" (array >=> traverse natural) fields
  mesh <- optional "mesh" natural fields
  skin <- optional "skin" natural fields
  pure (Node name (Transform position rotation) scaling children mesh skin)

quaternion :: Double -> [Double] -> Parsed Motion.Quaternion
quaternion tolerance [x,y,z,w] = do
  check (abs (x*x + y*y + z*z + w*w - 1) <= tolerance) "Expected a unit rotation quaternion."
  maybe (invalid "Invalid rotation quaternion.") Right (Motion.quaternion x y z w)
quaternion _ _ = invalid "Expected four quaternion components in XYZW order."

boneKey :: Int -> BoneId
boneKey i = BoneId ("node:" ++ show i)

nodeParents :: IM.IntMap Node -> Parsed (IM.IntMap Int)
nodeParents nodes = foldM addChildren IM.empty (IM.toAscList nodes)
  where
    addChildren known (parent, node) = foldM (addChild parent) known (nodeChildren node)
    addChild parent known child = do
      _ <- entry "child node" nodes child
      check (IM.notMember child known) "A node is listed as a child more than once."
      pure (IM.insert child parent known)

importRig :: IM.IntMap Node -> IM.IntMap Int -> Parsed Motion.Rig
importRig nodes parents = either (invalid . ("Invalid node hierarchy. " ++) . show) Right (Motion.mkRig specs)
  where
    specs =
      [ Motion.BoneSpec (boneKey i) (boneKey <$> IM.lookup i parents) (nodeRest node)
      | (i, node) <- IM.toAscList nodes
      ]

parseSkin :: Accessors -> IM.IntMap Node -> IM.IntMap Int -> J -> Parsed Skin
parseSkin accessors nodes parents item = do
  fields <- object item
  name <- optional "name" string fields
  joints <- required "joints" (array >=> traverse natural >=> nonEmpty) fields
  check (IS.size (IS.fromList joints) == length joints) "A skin must have unique joints."
  forM_ joints (entry "joint node" nodes)
  skeleton <- optional "skeleton" natural fields
  case skeleton of
    Nothing -> check (IS.size (IS.fromList (map rootOf joints)) == 1) "A skin's joints must share a root node."
    Just root -> do
      _ <- entry "skeleton node" nodes root
      check (all (hasAncestor root) joints) "The skeleton node must be an ancestor of every joint."
  inverseAccessor <- optional "inverseBindMatrices" natural fields
  inverseBinds <- case inverseAccessor of
    Nothing -> pure (replicate (length joints) identity)
    Just i -> do
      matrices <- floatingRows accessors i OtherValues [M4] [F32] >>= traverse fromColumnMajor
      check (length matrices >= length joints) "There must be an inverse-bind matrix for every joint."
      pure matrices
  let info = SkinInfo name (boneKey <$> skeleton) (map boneKey joints)
  pure (Skin info (zip (skinJoints info) inverseBinds))
  where
    rootOf node = maybe node rootOf (IM.lookup node parents)
    hasAncestor root node = node == root || maybe False (hasAncestor root) (IM.lookup node parents)

importInstances :: IM.IntMap Node -> IM.IntMap [Primitive] -> IM.IntMap Skin -> Parsed (IM.IntMap Instance)
importInstances nodes meshes skins = IM.mapMaybe id <$> IM.traverseWithKey toInstance nodes
  where
    toInstance i node = context ("node " ++ show i) $ case nodeMesh node of
      Nothing -> do
        check (nodeSkin node == Nothing) "A skinned node requires a mesh."
        pure Nothing
      Just index -> do
        primitives <- entry "mesh" meshes index
        skin <- traverse (entry "skin" skins) (nodeSkin node)
        forM_ skin $ \(Skin info _) -> validateSkinSlots (length (skinJoints info)) primitives
        pure (Just (Instance (boneKey i) primitives skin))

selectScene :: Object -> IM.IntMap Node -> IM.IntMap Int -> Parsed (Int, [Int])
selectScene document nodes parents = do
  scenes <- table <$> items "scenes" sceneRoots document
  requested <- optional "scene" natural document
  rootNodes <- case requested of
    Just i -> entry "scene" scenes i
    Nothing -> Right (maybe inferredRoots snd (IM.lookupMin scenes))
  pure (IM.size scenes, visit rootNodes)
  where
    inferredRoots = IM.keys (IM.difference nodes parents)
    sceneRoots item = do
      fields <- object item
      roots <- withDefault [] "nodes" (array >=> traverse natural) fields
      check (IS.size (IS.fromList roots) == length roots) "A scene repeats a root node."
      forM_ roots $ \root -> do
        _ <- entry "scene root node" nodes root
        check (IM.notMember root parents) "A scene can only reference parentless root nodes."
      pure roots
    visit [] = []
    visit (i:pending) = i : visit (maybe [] nodeChildren (IM.lookup i nodes) ++ pending)

validateVisibleJoints :: Set.Set BoneId -> Instance -> Parsed ()
validateVisibleJoints visible (Instance _ _ skin) = forM_ skin $ \(Skin info _) ->
  check (all (`Set.member` visible) (skinJoints info)) "A skinned mesh references joints outside its scene."

data Sampler = Sampler !Motion.Interpolation ![Double] !Double !Int

parseAnimation :: Accessors -> IM.IntMap Node -> Motion.Rig -> Int -> Object -> Parsed (String, Motion.Clip)
parseAnimation accessors nodes rig index fields = context ("animation " ++ show index) $ do
  name <- withDefault ("Animation " ++ show (index + 1)) "name" string fields
  samplers <- table <$> (items "samplers" (parseSampler accessors) fields >>= nonEmpty)
  channels <- items "channels" (parseChannel accessors nodes samplers) fields >>= nonEmpty
  let duration = Foldable.foldl' max 0 (map fst channels)
      identifier = Motion.ClipId ("animation:" ++ show index)
  clip <- either (invalid . ("Invalid animation tracks. " ++) . show) Right
    (Motion.mkClip rig identifier duration (map snd channels))
  pure (name, clip)

parseSampler :: Accessors -> J -> Parsed Sampler
parseSampler accessors item = do
  fields <- object item
  input <- required "input" natural fields
  output <- required "output" natural fields
  _ <- entry "animation output accessor" accessors output
  method <- withDefault "LINEAR" "interpolation" string fields
  interpolation <- case method of
    "STEP" -> pure Motion.Step
    "LINEAR" -> pure Motion.Linear
    _ -> unsupported ("Interpolation " ++ show method ++ ".")
  times <- concat <$> floatingRows accessors input OtherValues [Scalar] [F32]
  check (all (>= 0) times && and (zipWith (<) times (drop 1 times))) "Animation times must be nonnegative and strictly increasing."
  pure (Sampler interpolation times (Foldable.foldl' max 0 times) output)

parseChannel :: Accessors -> IM.IntMap Node -> IM.IntMap Sampler -> J -> Parsed (Double, Motion.Channel)
parseChannel accessors nodes samplers item = do
  fields <- object item
  Sampler interpolation times duration output <- required "sampler" natural fields >>= entry "sampler" samplers
  target <- required "target" object fields
  node <- required "node" natural target
  _ <- entry "animation target node" nodes node
  path <- required "path" string target
  let makeChannel create values = do
        check (length values == length times) "Input and output key counts differ."
        pure (duration, create (boneKey node) interpolation (zip times values))
  case path of
    "translation" -> floatingRows accessors output OtherValues [V3] [F32]
      >>= traverse vec3 >>= makeChannel Motion.TranslationKeys
    "rotation" -> floatingRows accessors output OtherValues [V4] [F32,SNorm8,UNorm8,SNorm16,UNorm16]
      >>= traverse (quaternion 0.03) >>= makeChannel Motion.RotationKeys
    _ -> unsupported ("Animation target path " ++ show path ++ ".")

-- | The imported rigid motion rig. Use 'assetNodes' for source display names and
-- 'deformAsset' to evaluate geometry with the asset's static node scales.
assetRig :: Asset -> Motion.Rig
assetRig = importedRig

-- | A pose using the glTF node translations and rotations.
assetRestPose :: Asset -> Motion.Pose
assetRestPose = Motion.restPose . assetRig

-- | Node IDs and optional display names, in file order. Node IDs are stable
-- within the asset even when the file has missing or duplicate display names.
assetNodes :: Asset -> [(BoneId, Maybe String)]
assetNodes = importedNodes

-- | Skin joint orders in file order.
assetSkins :: Asset -> [SkinInfo]
assetSkins = importedSkins

-- | Named motion clips in file order. Display names may repeat. Clip IDs are
-- stable within the asset and use the zero-based animation index.
assetAnimations :: Asset -> [(String, Motion.Clip)]
assetAnimations = importedAnimations

-- | Bake the selected scene to triangle streams in scene space. The pose can
-- come from an imported clip, a blend, an IK solve, or local rig edits.
-- Skinned positions use the weighted joint-world times inverse-bind matrices.
deformAsset :: Asset -> Motion.Pose -> Either AssetError [DrawPrimitive]
deformAsset asset pose = do
  when (Motion.poseRig pose /= assetRig asset) (Left PoseRigMismatch)
  worlds <- foldM accumulate Map.empty (Motion.rigBones (assetRig asset))
  concat <$> traverse (draw worlds) (importedInstances asset)
  where
    accumulate known (Motion.BoneSpec key parent _) = do
      local <- require key "pose bone" (Motion.localTransform pose key)
      localScale <- require key "node scale" (Map.lookup key (importedScales asset))
      let matrix = fromTRS local localScale
      world <- case parent of
        Nothing -> pure matrix
        Just parentKey -> (`compose` matrix) <$> require parentKey "parent transform" (Map.lookup parentKey known)
      when (not (isFiniteAffine world)) (Left (InvalidDeformation ("Node transform overflowed for " ++ show key ++ ".")))
      pure (Map.insert key world known)
    draw worlds (Instance key primitives skin) = do
      world <- require key "mesh transform" (Map.lookup key worlds)
      palette <- traverse (skinPalette worlds) skin
      traverse (drawPrimitive key world palette) primitives
    skinPalette worlds (Skin _ joints) = table <$> traverse (skinMatrix worlds) joints
    skinMatrix worlds (key, inverseBind) = do
      world <- require key "joint transform" (Map.lookup key worlds)
      let bound = compose world inverseBind
      when (not (isFiniteAffine bound)) (Left (InvalidDeformation ("Joint transform overflowed for " ++ show key ++ ".")))
      pure bound
    require key label = maybe (Left (InvalidDeformation ("Missing " ++ label ++ " for " ++ show key ++ "."))) Right

-- | JSON metadata for logging and command-line inspection. Geometry counts
-- describe instances in the selected scene.
assetSummary :: Asset -> J
assetSummary asset = Obj
  [ ("format", Str "glTF 2.0")
  , ("nodes", size (assetNodes asset))
  , ("meshes", Num (fromIntegral (importedMeshCount asset)))
  , ("scenes", Num (fromIntegral (importedSceneCount asset)))
  , ("meshInstances", size (importedInstances asset))
  , ("primitives", size primitives)
  , ("vertices", Num (sum [fromIntegral (length (sourceVertices primitive)) | primitive <- primitives]))
  , ("triangles", Num (sum [fromIntegral (length (sourceIndices primitive) `div` 3) | primitive <- primitives]))
  , ("skins", Arr (map skinSummary (assetSkins asset)))
  , ("animations", Arr (map clipSummary (assetAnimations asset)))
  ]
  where
    primitives = concat [shapes | Instance _ shapes _ <- importedInstances asset]
    size :: [a] -> J
    size = Num . fromIntegral . length
    nodeValue (BoneId name) = Str name
    skinSummary info = Obj
      [ ("name", maybe Null Str (skinName info))
      , ("skeleton", maybe Null nodeValue (skinSkeleton info))
      , ("joints", Arr (map nodeValue (skinJoints info)))
      ]
    clipSummary (name, clip) = case Motion.clipId clip of
      Motion.ClipId identifier -> Obj
        [ ("id", Str identifier)
        , ("name", Str name)
        , ("durationSeconds", Num (Motion.clipDuration clip))
        ]

-- | Read and summarize a GLB with a single textual diagnostic on failure.
inspectGLB :: BS.ByteString -> Either String J
inspectGLB = either (Left . describeAssetError) (Right . assetSummary) . loadGLB
