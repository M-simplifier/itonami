-- Mesh decoding and scene-space deformation for color-only glTF materials.
module Itonami.Asset.Geometry where

import Control.Monad (forM_, when, (>=>))
import qualified Data.Foldable as Foldable
import qualified Data.IntMap.Strict as IM
import Data.List (isPrefixOf, zipWith4)
import Data.Maybe (fromMaybe)
import Itonami.Asset.Binary
import Itonami.Asset.Schema
import Itonami.Json (J)
import Itonami.Motion (BoneId, Transform(..), Vec3(..), transformPoint)

-- | Linear-light RGB and alpha components in [0,1].
data RGBA = RGBA !Double !Double !Double !Double
  deriving (Eq, Show)

-- | Alpha handling for a primitive. 'Mask' carries the glTF alpha cutoff.
data AlphaMode = Opaque | Mask !Double | Blend
  deriving (Eq, Show)

-- | The constant parameters of an imported glTF material. Multiply the base
-- color by the vertex color to obtain the unlit color or the PBR base color.
data Material = Material
  { materialName :: !(Maybe String)
  , materialBaseColor :: !RGBA
  , materialMetallic :: !Double
  , materialRoughness :: !Double
  , materialEmissive :: !Vec3
  , materialAlphaMode :: !AlphaMode
  , materialDoubleSided :: !Bool
  , materialUnlit :: !Bool
  } deriving (Eq, Show)

-- | Deformed geometry in glTF scene space. A missing normal leaves the
-- choice of flat shading to the renderer.
data DrawVertex = DrawVertex
  { vertexPosition :: !Vec3
  , vertexNormal :: !(Maybe Vec3)
  , vertexColor :: !RGBA
  } deriving (Eq, Show)

-- | An instance of a material-bound triangle stream. Indices are zero-based
-- offsets into 'drawVertices' and are grouped into triples.
data DrawPrimitive = DrawPrimitive
  { drawNode :: !BoneId
  , drawVertices :: ![DrawVertex]
  , drawIndices :: ![Int]
  , drawMaterial :: !Material
  } deriving (Eq, Show)

data SourceVertex = SourceVertex !Vec3 !(Maybe Vec3) !RGBA !(Maybe [Influence])

data Influence = Influence !Int !Double

data Primitive = Primitive
  { sourceVertices :: ![SourceVertex]
  , sourceIndices :: ![Int]
  , sourceMaterial :: !Material
  }

white :: RGBA
white = RGBA 1 1 1 1

defaultMaterial :: Material
defaultMaterial = Material Nothing white 1 1 zero Opaque False False

unlitExtension :: String
unlitExtension = "KHR_materials_unlit"

parseMaterial :: J -> Parsed Material
parseMaterial value = do
  fields <- object value
  mapM_ (`rejectProperty` fields) ["normalTexture", "occlusionTexture", "emissiveTexture"]
  pbr <- withDefault [] "pbrMetallicRoughness" object fields
  mapM_ (`rejectProperty` pbr) ["baseColorTexture", "metallicRoughnessTexture"]
  extensions <- withDefault [] "extensions" object fields
  unlit <- maybe False (const True) <$> optional unlitExtension object extensions
  name <- optional "name" string fields
  color <- withDefault white "baseColorFactor" (numbers >=> rgba False) pbr
  metallic <- withDefault 1 "metallicFactor" (number >=> unitInterval) pbr
  roughness <- withDefault 1 "roughnessFactor" (number >=> unitInterval) pbr
  emissive <- withDefault zero "emissiveFactor" (numbers >=> color3) fields
  alphaName <- withDefault "OPAQUE" "alphaMode" string fields
  cutoff <- withDefault 0.5 "alphaCutoff" number fields
  check (cutoff >= 0) "alphaCutoff must be nonnegative."
  alphaMode <- case alphaName of
    "OPAQUE" -> Right Opaque
    "MASK" -> Right (Mask cutoff)
    "BLEND" -> Right Blend
    _ -> invalid "Unknown alphaMode."
  doubleSided <- withDefault False "doubleSided" boolean fields
  pure (Material name color metallic roughness emissive alphaMode doubleSided unlit)
  where
    color3 values = traverse unitInterval values >>= vec3

numbers :: J -> Parsed [Double]
numbers item = array item >>= traverse number

vec3 :: [Double] -> Parsed Vec3
vec3 [x,y,z] = Right (Vec3 x y z)
vec3 _ = invalid "Expected three components."

rgba :: Bool -> [Double] -> Parsed RGBA
rgba allowRGB values = case values of
  [r,g,b,a] -> RGBA <$> unitInterval r <*> unitInterval g <*> unitInterval b <*> unitInterval a
  [r,g,b] | allowRGB -> rgba False [r,g,b,1]
  _ -> invalid "Expected color components."

unitInterval :: Double -> Parsed Double
unitInterval n = do
  check (n >= 0 && n <= 1) "Expected a component in [0,1]."
  pure n

parseMesh :: Accessors -> IM.IntMap Material -> J -> Parsed [Primitive]
parseMesh accessors materials value = do
  fields <- object value
  rejectProperty "weights" fields
  items "primitives" (parsePrimitive accessors materials) fields >>= nonEmpty

parsePrimitive :: Accessors -> IM.IntMap Material -> J -> Parsed Primitive
parsePrimitive accessors materials value = do
  fields <- object value
  rejectProperty "targets" fields
  mode <- withDefault 4 "mode" natural fields
  when (mode /= 4) (unsupported "Only TRIANGLES primitives are supported.")
  attributes <- required "attributes" object fields
  positionIndex <- required "POSITION" natural attributes
  positions <- floatAttribute positionIndex [V3] >>= traverse vec3
  let count = length positions
  normals <- optional "NORMAL" natural attributes >>= optionalAttribute count "NORMAL" Nothing
    (\i -> floatAttribute i [V3] >>= traverse nonzeroNormal)
  colors <- optional "COLOR_0" natural attributes >>= optionalAttribute count "COLOR_0" white
    (\i -> floatingRows accessors i VertexAttribute [V3,V4] [F32,UNorm8,UNorm16] >>= traverse (rgba True))
  influences <- parseInfluences accessors count attributes
  mapM_ (unusedAttribute accessors) attributes
  indexAccessor <- optional "indices" natural fields
  indices <- case indexAccessor of
    Nothing -> Right [0 .. count - 1]
    Just i -> concat <$> unsignedRows accessors i TriangleIndices [Scalar] [U8,U16,U32]
  check (length indices `mod` 3 == 0) "Triangle indices must come in complete triples."
  check (all (< count) indices) "Triangle index is outside the vertex stream."
  material <- optional "material" natural fields >>= traverse (entry "material" materials)
  let vertices = zipWith4 SourceVertex positions normals colors influences
  pure (Primitive vertices indices (fromMaybe defaultMaterial material))
  where
    floatAttribute i shapes = floatingRows accessors i VertexAttribute shapes [F32]
    nonzeroNormal components = do
      vector <- vec3 components
      maybe (invalid "NORMAL contains a degenerate vector.") (Right . Just) (normalized vector)

optionalAttribute :: Int -> String -> a -> (Int -> Parsed [a]) -> Maybe Int -> Parsed [a]
optionalAttribute count label fallback decode index = case index of
  Nothing -> Right (replicate count fallback)
  Just i -> context label $ do
    values <- decode i
    check (length values == count) "Attribute count differs from POSITION."
    pure values

unusedAttribute :: Accessors -> (String, J) -> Parsed ()
unusedAttribute accessors (name, value)
  | name `elem` ["POSITION", "NORMAL", "COLOR_0", "JOINTS_0", "WEIGHTS_0"] = Right ()
  | name == "TANGENT" = validate [V4] [F32]
  | numbered "TEXCOORD_" = validate [V2] [F32,UNorm8,UNorm16]
  | numbered "COLOR_" = validate [V3,V4] [F32,UNorm8,UNorm16]
  | "_" `isPrefixOf` name = natural value >>= entry "accessor" accessors >> pure ()
  | otherwise = unsupported ("Vertex attribute " ++ show name ++ ".")
  where
    validate shapes encodings = natural value >>= \i -> validateAccessor accessors i VertexAttribute shapes encodings
    numbered prefix = prefix `isPrefixOf` name && case drop (length prefix) name of
      [] -> False
      digits -> all (\c -> c >= '0' && c <= '9') digits

parseInfluences :: Accessors -> Int -> Object -> Parsed [Maybe [Influence]]
parseInfluences accessors count attributes = do
  jointAccessor <- optional "JOINTS_0" natural attributes
  weightAccessor <- optional "WEIGHTS_0" natural attributes
  case (jointAccessor, weightAccessor) of
    (Nothing, Nothing) -> Right (replicate count Nothing)
    (Just ji, Just wi) -> do
      joints <- unsignedRows accessors ji VertexAttribute [V4] [U8,U16]
      weights <- floatingRows accessors wi VertexAttribute [V4] [F32,UNorm8,UNorm16]
      check (length joints == count && length weights == count) "Joint and weight counts must match POSITION."
      traverse normalizedInfluences (zip joints weights)
    _ -> invalid "A primitive must provide JOINTS_0 and WEIGHTS_0 together."
  where
    normalizedInfluences (joints, weights) = do
      let weightSum = sum weights
      check (all (\w -> w >= 0 && w <= 1) weights && weightSum > 0) "Expected nonnegative skin weights in [0,1] with positive sum."
      pure (Just (zipWith (\joint weight -> Influence joint (weight / weightSum)) joints weights))

validateSkinSlots :: Int -> [Primitive] -> Parsed ()
validateSkinSlots jointCount primitives = forM_ primitives $ \primitive ->
  forM_ (sourceVertices primitive) $ \(SourceVertex _ _ _ influences) -> case influences of
    Nothing -> invalid "A skinned primitive requires JOINTS_0 and WEIGHTS_0."
    Just weights -> check (all (\(Influence index _) -> index < jointCount) weights) "A vertex joint index is outside its skin's joint table."

-- Affine transforms preserve scale and shear induced by composing node TRS.
-- The first three vectors are the columns of the linear part.
data Affine = Affine !Vec3 !Vec3 !Vec3 !Vec3

identity :: Affine
identity = Affine (Vec3 1 0 0) (Vec3 0 1 0) (Vec3 0 0 1) zero

fromColumnMajor :: [Double] -> Parsed Affine
fromColumnMajor [a,b,c,0, d,e,f,0, g,h,i,0, x,y,z,1] =
  Right (Affine (Vec3 a b c) (Vec3 d e f) (Vec3 g h i) (Vec3 x y z))
fromColumnMajor _ = invalid "A skin inverse-bind matrix must have last row [0,0,0,1]."

fromTRS :: Transform -> Vec3 -> Affine
fromTRS (Transform origin rotation) (Vec3 sx sy sz) =
  Affine (rotate (Vec3 sx 0 0)) (rotate (Vec3 0 sy 0)) (rotate (Vec3 0 0 sz)) origin
  where
    rotate = transformPoint (Transform zero rotation)

compose :: Affine -> Affine -> Affine
compose outer (Affine x y z origin) =
  Affine (direction outer x) (direction outer y) (direction outer z) (point outer origin)

isFiniteAffine :: Affine -> Bool
isFiniteAffine (Affine x y z origin) = all finiteVector [x,y,z,origin]

direction :: Affine -> Vec3 -> Vec3
direction (Affine x y z _) (Vec3 u v w) = scale u x `plus` scale v y `plus` scale w z

point :: Affine -> Vec3 -> Vec3
point transform@(Affine _ _ _ origin) vector = origin `plus` direction transform vector

normalFrame :: Affine -> (Double, Affine)
normalFrame (Affine x y z _) =
  let largest = maximum [magnitude x, magnitude y, magnitude z]
      u = reduced largest x
      v = reduced largest y
      w = reduced largest z
      cx = cross v w
      cy = cross w u
      cz = cross u v
  in (dot u cx, Affine cx cy cz zero)
  where
    reduced largest (Vec3 u v w)
      | largest == 0 = zero
      | otherwise = Vec3 (u / largest) (v / largest) (w / largest)

normal :: Affine -> Vec3 -> Maybe Vec3
normal transform vector = case normalFrame transform of
  (0, _) -> Nothing
  (determinant, frame) -> normalized (scale (signum determinant) (direction frame vector))

zero, one :: Vec3
zero = Vec3 0 0 0
one = Vec3 1 1 1

plus :: Vec3 -> Vec3 -> Vec3
plus (Vec3 x y z) (Vec3 u v w) = Vec3 (x+u) (y+v) (z+w)

scale :: Double -> Vec3 -> Vec3
scale weight (Vec3 x y z) = Vec3 (weight*x) (weight*y) (weight*z)

cross :: Vec3 -> Vec3 -> Vec3
cross (Vec3 x y z) (Vec3 u v w) = Vec3 (y*w-z*v) (z*u-x*w) (x*v-y*u)

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 x y z) (Vec3 u v w) = x*u + y*v + z*w

magnitude :: Vec3 -> Double
magnitude (Vec3 x y z) = max (abs x) (max (abs y) (abs z))

normalized :: Vec3 -> Maybe Vec3
normalized vector@(Vec3 x y z)
  | not (finiteVector vector) || largest == 0 = Nothing
  | otherwise = Just (scale (1 / sqrt (dot reduced reduced)) reduced)
  where
    largest = magnitude vector
    reduced = Vec3 (x / largest) (y / largest) (z / largest)

finiteVector :: Vec3 -> Bool
finiteVector (Vec3 x y z) = all finite [x,y,z]

drawPrimitive :: BoneId -> Affine -> Maybe (IM.IntMap Affine) -> Primitive -> Parsed DrawPrimitive
drawPrimitive node transform palette primitive = do
  vertices <- traverse drawVertex (sourceVertices primitive)
  let indices = case palette of
        Nothing | fst (normalFrame transform) < 0 -> reverseTriangles (sourceIndices primitive)
        _ -> sourceIndices primitive
  pure (DrawPrimitive node vertices indices (sourceMaterial primitive))
  where
    drawVertex (SourceVertex input inputNormal color influences) = do
      deformed <- case (palette, influences) of
        (Nothing, _) -> Right transform
        (Just bones, Just weights) -> Foldable.foldl' addAffine (Affine zero zero zero zero)
          <$> traverse (weighted bones) weights
        (Just _, Nothing) -> Left (InvalidDeformation "Missing skin weights.")
      let output = point deformed input
      when (not (isFiniteAffine deformed && finiteVector output)) (Left (InvalidDeformation "A vertex transform overflowed."))
      pure (DrawVertex output (inputNormal >>= normal deformed) color)
    weighted bones (Influence i w) = case IM.lookup i bones of
      Just (Affine x y z origin) -> pure (Affine (scale w x) (scale w y) (scale w z) (scale w origin))
      Nothing -> Left (InvalidDeformation "Missing joint matrix.")
    addAffine (Affine x y z origin) (Affine u v w offset) =
      Affine (plus x u) (plus y v) (plus z w) (plus origin offset)
    reverseTriangles (a:b:c:rest) = a:c:b:reverseTriangles rest
    reverseTriangles rest = rest
