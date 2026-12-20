module AssetSpec (ioTests) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.List (find)
import Itonami.Asset
import Itonami.Json (J(..), decode, encode)
import qualified Itonami.Motion as Motion
import Itonami.Motion (Vec3(..))

ioTests :: IO [(String, Bool)]
ioTests = do
  fixture <- try @IOException (BS.readFile "examples/figure/lantern.glb")
  pure (staticTests ++ case fixture of
    Left _ -> [("asset example GLB is available", False)]
    Right bytes -> fixtureTests bytes)

staticTests :: [(String, Bool)]
staticTests =
  [ ("glTF supplied buffers, scene selection, nonuniform scale, reflection and vertex color", case transformedTriangle of
      Just ([DrawPrimitive node [a,b,c] indices material]) ->
        node == Motion.BoneId "node:1" && indices == [0,2,1]
          && nearVector (Vec3 5 6 5) (vertexPosition a)
          && nearVector (Vec3 3 6 5) (vertexPosition b)
          && nearVector (Vec3 5 9 9) (vertexPosition c)
          && maybe False (nearVector (Vec3 0 (-0.8) 0.6)) (vertexNormal a)
          && vertexColor a == RGBA 1 (128 / 255) 0 1
          && materialBaseColor material == RGBA 0.4 0.5 0.6 1
          && materialAlphaMode material == Mask 0.37
      _ -> False)
  , ("glTF validates caller-supplied buffer order and lengths",
      invalid (loadGLTF (jsonBytes staticDocument) (reverse staticBuffers)))
  , ("glTF rejects a triangle index outside the decoded vertices",
      invalid (loadGLTF (jsonBytes indexedDocument) (staticBuffers ++ [BS.pack [0,1,3]])))
  , ("GLB validates declared length and complete chunk headers", invalidContainer (loadGLB (BS.take 12 bareGLB)))
  , ("GLB accepts unknown chunks after JSON",
      right (loadGLB (container (glbChunk "JSON" ' ' bareJSON <> glbChunk "meta" '\0' BS.empty))))
  , ("GLB rejects duplicate JSON chunks", invalidContainer (loadGLB (container (glbChunk "JSON" ' ' bareJSON <> glbChunk "JSON" ' ' bareJSON))))
  , ("GLB rejects malformed UTF-8", invalid (loadGLB (container (glbChunk "JSON" ' ' (BS.pack [0x7b,0xc0,0x7d])))))
  , ("glTF rejects unsupported required extensions",
      unsupported (loadGLTF (jsonBytes (setField "extensionsRequired" (Arr [Str "KHR_draco_mesh_compression"]) staticDocument)) staticBuffers))
  ]
  where
    transformedTriangle = do
      asset <- either (const Nothing) Just (loadGLTF (jsonBytes staticDocument) staticBuffers)
      either (const Nothing) Just (deformAsset asset (assetRestPose asset))

fixtureTests :: BS.ByteString -> [(String, Bool)]
fixtureTests bytes =
  [ ("GLB example has a named two-joint rig and a two-second Signal clip", case loadGLB bytes of
      Right asset -> assetNodes asset == [(Motion.BoneId "node:0", Just "Root"), (Motion.BoneId "node:1", Just "Hinge"), (Motion.BoneId "node:2", Just "Lantern")]
        && map skinJoints (assetSkins asset) == [[Motion.BoneId "node:0", Motion.BoneId "node:1"]]
        && [(name, Motion.clipId clip, Motion.clipDuration clip) | (name, clip) <- assetAnimations asset] == [("Signal", Motion.ClipId "animation:0", 2)]
      Left _ -> False)
  , ("GLB rest pose and LINEAR quaternion track follow independent hinge coordinates", linearHinge bytes)
  , ("GLB partial weights blend the hinge and root across the collar", mixedInfluence bytes)
  , ("GLB STEP translation switches at the exact key", stepLift bytes)
  , ("GLB skinned world vertices use joint transforms even when the mesh node moves", movedMesh)
  , ("Asset rejects a pose from a different rig", differentRig)
  , ("GLB rejects a truncated BIN chunk", invalidContainer (loadGLB (BS.take (BS.length bytes - 1) bytes)))
  , ("GLB rejects an accessor with a huge count and a short view", invalid (withDocument (inItem "accessors" 0 (setField "count" (Num 1000000000)))))
  , ("GLB rejects a NaN vertex component", invalid (withBinary (\bin -> BS.pack [0,0,192,127] <> BS.drop 4 bin)))
  , ("GLB rejects vertices referring to absent joint slots", invalid (withDocument (inItem "skins" 0 (setField "joints" (Arr [Num 0])))))
  , ("GLB rejects a skeleton outside the joint hierarchy", invalid (withDocument (inItem "skins" 0 (setField "skeleton" (Num 2)))))
  , ("GLB rejects animation into an unknown node", invalid (withDocument (inItem "animations" 0 (inItem "channels" 0 (editField "target" (setField "node" (Num 99)))))))
  , ("GLB rejects cycles in the transform hierarchy", invalid (withDocument (inItem "nodes" 1 (setField "children" (Arr [Num 0])))))
  , ("GLB reports unsupported interpolation rather than sampling it",
      unsupported (withDocument (inItem "animations" 0 (inItem "samplers" 0 (setField "interpolation" (Str "CUBICSPLINE"))))))
  ]
  where
    withDocument update = case splitFixture bytes of
      Left reason -> Left (InvalidGLB reason)
      Right (json, binary) -> loadGLB (toGLB (update json) binary)
    withBinary update = case splitFixture bytes of
      Left reason -> Left (InvalidGLB reason)
      Right (json, binary) -> loadGLB (toGLB json (update binary))
    movedMesh = case (loadGLB bytes, withDocument (inItem "nodes" 2 (setField "translation" (Arr [Num 100,Num 20,Num 30])))) of
      (Right a, Right b) -> case (deformAsset a (assetRestPose a), deformAsset b (assetRestPose b)) of
        (Right before, Right after) -> before == after
        _ -> False
      _ -> False
    differentRig = case (loadGLB bytes, Motion.mkRig []) of
      (Right asset, Right rig) -> deformAsset asset (Motion.restPose rig) == Left PoseRigMismatch
      _ -> False

linearHinge :: BS.ByteString -> Bool
linearHinge bytes = maybe False check $ do
  before <- figureAt 0 bytes
  after <- figureAt 0.25 bytes
  (resting, bent) <- find (aboveTip . vertexPosition . fst) (zip before after)
  pure (resting, bent)
  where
    aboveTip (Vec3 _ y _) = y > 1.62
    check (resting, bent) = nearVector (bend (vertexPosition resting)) (vertexPosition bent)
      && case (vertexNormal resting, vertexNormal bent) of
           (Just restNormal, Just bentNormal) -> nearVector (rotate restNormal) bentNormal
           _ -> False

mixedInfluence :: BS.ByteString -> Bool
mixedInfluence bytes = maybe False check $ do
  before <- figureAt 0 bytes
  after <- figureAt 0.25 bytes
  fmap (\(a,b) -> (vertexPosition a,vertexPosition b)) (find (collar . vertexPosition . fst) (zip before after))
  where
    collar (Vec3 _ y _) = near y 0.76
    check (resting, actual) = nearVector (blend (64 / 255) resting (bend resting)) actual
    blend weight (Vec3 x y z) (Vec3 u v w) = Vec3 (mix x u) (mix y v) (mix z w)
      where mix start end = start + weight * (end - start)

stepLift :: BS.ByteString -> Bool
stepLift bytes = maybe False id $ do
  justBefore <- figureAt 0.74 bytes
  atKey <- figureAt 0.75 bytes
  (previous, current) <- find (onBase . vertexPosition . fst) (zip justBefore atKey)
  let Vec3 x y z = vertexPosition previous
  pure (nearVector (Vec3 x (y + 0.08) z) (vertexPosition current))
  where
    onBase (Vec3 _ y _) = near y 0

figureAt :: Double -> BS.ByteString -> Maybe [DrawVertex]
figureAt time bytes = do
  asset <- either (const Nothing) Just (loadGLB bytes)
  clip <- lookup "Signal" (assetAnimations asset)
  pose <- either (const Nothing) Just (Motion.sampleClip Motion.Clamp time clip)
  either (const Nothing) (Just . concatMap drawVertices) (deformAsset asset pose)

bend :: Vec3 -> Vec3
bend (Vec3 x y z) = let Vec3 u v w = rotate (Vec3 x (y - 0.8) z) in Vec3 u (v + 0.8) w

rotate :: Vec3 -> Vec3
rotate (Vec3 x y z) = Vec3 (cos angle * x - sin angle * y) (sin angle * x + cos angle * y) z
  where angle = -17.5 * pi / 180

nearVector :: Vec3 -> Vec3 -> Bool
nearVector (Vec3 x y z) (Vec3 u v w) = near x u && near y v && near z w

near :: Double -> Double -> Bool
near a b = abs (a - b) < 2e-6

staticDocument :: J
staticDocument = Obj
  [ ("asset", Obj [("version", Str "2.0")])
  , ("buffers", Arr [buffer "positions.bin" 36, buffer "normals-colors.bin" 48])
  , ("bufferViews", Arr [view 0 0 36, view 1 0 36, view 1 36 12])
  , ("accessors", Arr [accessor 0 5126 "VEC3" False, accessor 1 5126 "VEC3" False, accessor 2 5121 "VEC4" True])
  , ("materials", Arr [Obj [("alphaMode", Str "MASK"), ("alphaCutoff", Num 0.37),
        ("pbrMetallicRoughness", Obj [("baseColorFactor", Arr (map Num [0.4,0.5,0.6,1]))])]])
  , ("meshes", Arr [Obj [("primitives", Arr [Obj [("attributes", Obj [("POSITION", Num 0), ("NORMAL", Num 1), ("COLOR_0", Num 2)]), ("material", Num 0)]])]])
  , ("nodes", Arr [Obj [("children", Arr [Num 1]), ("translation", Arr (map Num [5,0,1])), ("scale", Arr (map Num [2,3,4]))],
        Obj [("mesh", Num 0), ("translation", Arr (map Num [0,2,1])), ("scale", Arr (map Num [-1,1,1]))], Obj [("mesh", Num 0)]])
  , ("scenes", Arr [Obj [("nodes", Arr [Num 2])], Obj [("nodes", Arr [Num 0])]])
  , ("scene", Num 1)
  ]
  where
    buffer uri size = Obj [("uri", Str uri), ("byteLength", Num size)]
    view index offset size = Obj [("buffer", Num index), ("byteOffset", Num offset), ("byteLength", Num size), ("target", Num 34962)]
    accessor viewIndex component shape normalized = Obj
      [("bufferView", Num viewIndex), ("componentType", Num component), ("type", Str shape), ("count", Num 3), ("normalized", Boolean normalized)]

staticBuffers :: [BS.ByteString]
staticBuffers =
  [ build (floats [0,0,0, 1,0,0, 0,1,1])
  , build (floats (concat (replicate 3 [0, -(sqrt 0.5), sqrt 0.5]))
      <> Builder.byteString (BS.pack [255,128,0,255, 255,255,255,255, 0,0,255,128]))
  ]
  where floats = foldMap Builder.floatLE

indexedDocument :: J
indexedDocument = inItem "meshes" 0 (inItem "primitives" 0 (setField "indices" (Num 3)))
  $ editField "accessors" (append (Obj [("bufferView", Num 3), ("componentType", Num 5121), ("type", Str "SCALAR"), ("count", Num 3)]))
  $ editField "bufferViews" (append (Obj [("buffer", Num 2), ("byteLength", Num 3), ("target", Num 34963)]))
  $ editField "buffers" (append (Obj [("uri", Str "indices.bin"), ("byteLength", Num 3)])) staticDocument
  where
    append item (Arr values) = Arr (values ++ [item])
    append _ other = other

inItem :: String -> Int -> (J -> J) -> J -> J
inItem key index update = editField key apply
  where
    apply (Arr entries) = Arr [if i == index then update value else value | (i,value) <- zip [0..] entries]
    apply value = value

setField :: String -> J -> J -> J
setField key value (Obj fields) = Obj ((key,value) : filter ((/= key) . fst) fields)
setField _ _ value = value

editField :: String -> (J -> J) -> J -> J
editField key update (Obj fields) = Obj [(name, if name == key then update value else value) | (name,value) <- fields]
editField _ _ value = value

splitFixture :: BS.ByteString -> Either String (J, BS.ByteString)
splitFixture bytes = do
  let jsonLength = BS.foldr (\byte count -> fromIntegral byte + 256 * count) 0 (BS.take 4 (BS.drop 12 bytes))
      (json, binChunk) = BS.splitAt jsonLength (BS.drop 20 bytes)
  document <- decode (Char8.unpack json)
  pure (document, BS.drop 8 binChunk)

toGLB :: J -> BS.ByteString -> BS.ByteString
toGLB document binary = container (glbChunk "JSON" ' ' (jsonBytes document) <> glbChunk "BIN\0" '\0' binary)

bareJSON :: BS.ByteString
bareJSON = jsonBytes (Obj [("asset", Obj [("version", Str "2.0")])])

bareGLB :: BS.ByteString
bareGLB = container (glbChunk "JSON" ' ' bareJSON)

container :: BS.ByteString -> BS.ByteString
container chunks = build (Builder.string8 "glTF" <> Builder.word32LE 2 <> Builder.word32LE (fromIntegral (12 + BS.length chunks)) <> Builder.byteString chunks)

glbChunk :: String -> Char -> BS.ByteString -> BS.ByteString
glbChunk tag pad bytes = build (Builder.word32LE (fromIntegral (BS.length padded)) <> Builder.string8 tag <> Builder.byteString padded)
  where padded = bytes <> Char8.replicate (negate (BS.length bytes) `mod` 4) pad

build :: Builder.Builder -> BS.ByteString
build = Lazy.toStrict . Builder.toLazyByteString

jsonBytes :: J -> BS.ByteString
jsonBytes = Char8.pack . encode

invalidContainer, invalid, unsupported, right :: Either AssetError a -> Bool
invalidContainer (Left (InvalidGLB _)) = True
invalidContainer _ = False
invalid (Left (InvalidGLTF _)) = True
invalid _ = False
unsupported (Left (UnsupportedGLTF _)) = True
unsupported _ = False
right (Right _) = True
right _ = False
