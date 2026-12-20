# Draw a glTF character with Itonami

The bundled [lantern](../examples/figure/lantern.glb) has a two-joint skin. Its `Signal` clip bends the shade around the hinge and lifts the body. Inspect the model and see the available clips from the repository root.

```sh
cabal run itonami -- model examples/figure/lantern.glb
```

Load the GLB once, keep the `Asset`, and sample the pose at your character's elapsed action time. `deformAsset` returns material-bound indexed triangles you can pass to a renderer. The example samples the bend at 0.5 seconds.

```haskell
import qualified Data.ByteString as BS
import Itonami.Asset
import Itonami.Motion (Playback(Clamp), sampleClip)

lanternFrame :: BS.ByteString -> Either String [DrawPrimitive]
lanternFrame bytes = do
  asset <- either (Left . describeAssetError) Right (loadGLB bytes)
  signal <- maybe (Left "Signal clip is missing.") Right
    (lookup "Signal" (assetAnimations asset))
  pose <- either (Left . show) Right (sampleClip Clamp 0.5 signal)
  either (Left . describeAssetError) Right (deformAsset asset pose)
```

Use `assetRestPose` to draw without sampling a clip. You can also pass a blended or edited pose built on `assetRig`. The draw streams are already in glTF scene space, with metres, right-handed coordinates, and +Y up. Apply your character's scene placement when you submit the triangles. Each primitive carries one material. Multiply `vertexColor` by `materialBaseColor` componentwise, then apply the material's alpha and lighting settings. Normals are optional. When the asset omits them or a transform collapses one, the renderer can calculate a flat normal for the triangle.

`assetNodes` lists node IDs and display names in file order, and `assetSkins` lists the joint IDs in skin order. IDs such as `node:1` are stable within a file, even if two nodes share a display name. Use an explicit bone mapping when retargeting between files. `assetAnimations` lists clips in file order with their display names. Their IDs use the zero-based animation index, such as `animation:0`. The rigid motion rig carries local translation and rotation. Asset deformation also applies the original static scale in each node's hierarchy.

## Export settings

- Use glTF 2.0 and export as a self-contained GLB. For a `.gltf` file, call `loadGLTF` with its UTF-8 JSON bytes and the resolved buffer bytes in declaration order. Each byte string must match its buffer's declared length. Your application supplies resource bytes from files or data URIs.
- Export triangles with local translation, rotation, and scale. The importer selects the declared scene, the first scene when none is declared, or all roots when the file has no scenes. Rigid mesh instances and skinned mesh instances both work.
- Use one `JOINTS_0` and `WEIGHTS_0` set per skinned primitive for up to four influences per vertex. Weights are normalized during import. Use affine `FLOAT` inverse-bind matrices or omit them for identity matrices. A node's skin and its joints must belong to the same scene as the mesh instance.
- Export translation and rotation tracks with `LINEAR` or `STEP` interpolation. Independent tracks can start at different times. The sampler holds each track's first and last values outside its keyed interval.
- Use factor-only materials with metallic, roughness, emissive and alpha settings or `KHR_materials_unlit`. `COLOR_0` supplies an optional per-vertex multiplier. The importer accepts interleaved vertex data with glTF alignment and unsigned 8-, 16-, or 32-bit triangle indices.

Unsupported inputs return a diagnostic, including textures, morph targets, sparse accessors, node matrices, scale animation, `CUBICSPLINE` tracks and required extensions other than `KHR_materials_unlit`. Optional extension data can supply a valid core glTF fallback. This API consumes mesh, skin, animation and material data. It leaves lights, cameras and renderer setup to the host.

The lantern figure and [its generator](../examples/figure/make_lantern.py) are original example assets distributed under the repository's MIT license. The generator uses the Python standard library.
