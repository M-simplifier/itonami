# Animate a character that responds to the scene

The lantern keeper leans across a gate to lift the latch. One boot stays planted, the head turns toward the visitor, and the action delivers a voice cue as the hand reaches the latch. [Example source](../examples/Motion.hs)

```sh
runghc -XGHC2021 -isrc examples/Motion.hs
```

```text
0.24s | boot drift 0.0000m | hand to latch 0.348m | gaze (-0.32, -0.02, +0.95)
0.53s | boot drift 0.0000m | hand to latch 0.000m | gaze (-0.34, -0.01, +0.94) | 0.38s "There you are."
0.73s | boot drift 0.0000m | hand to latch 0.000m | gaze (-0.35, -0.02, +0.94) | 0.55s latch-cleared
```

## Author a rig and clip

Import `Itonami.Motion`. `mkRig` accepts named bones in any order. A bone describes its optional parent and parent-relative bind transform. Use `restPose` for the complete bind pose and `setLocalTransforms` for sparse local edits. `worldPose` walks parents before children to build model-space transforms for rendering and socket placement.

Itonami uses a right-handed coordinate system with +Y up and +Z as the character's authored forward direction. Provide translations in metres, angles in radians, and key times in seconds. Transforms consist of translation and a unit rotation. `quaternion` takes XYZW components and normalizes them, and `axisAngle` takes an axis and an angle in radians. `composeTransform parent local` brings the local transform through its parent.

`mkClip` associates a name and a duration with a set of translation and rotation channels. Give each channel its own ordered key times. The clip uses each channel's first and last values outside its keyed interval and the bind value for omitted properties. A `Step` key takes effect at its timestamp. `Linear` interpolates positions linearly and rotations on the shortest arc. Use `sampleClip Clamp` for a one-shot and `sampleClip Loop` for a repeating cycle. A zero-duration clip represents a static pose.

```haskell
leanForward :: Either String Clip
leanForward = do
  let pelvis = BoneId "pelvis"
      bind = Vec3 0 0.95 0
  rig <- either (Left . show) Right
    (mkRig [BoneSpec pelvis Nothing (Transform bind identityQ)])
  either (Left . show) Right
    (mkClip rig (ClipId "lean") 0.8
      [TranslationKeys pelvis Linear [(0, bind), (0.8, Vec3 0 0.9 0.18)]])
```

## Combine poses and fit them to the character

Pass a base pose and an ordered list of layers to `blendLayers`. For a crossfade, use `Layer Override fade allBones nextPose`. To add a gesture over part of the body, choose a `subtreeMask` or give individual bones weights with `boneMask`. `Layer (Additive referencePose) intensity mask gesturePose` adds a translation difference in parent space and a rotation difference relative to the reference in bone space. The effective weight at each bone is the product of the layer weight and the mask weight. Weights range from zero to one.

For a second character, build a transfer once with `mkRetarget rootScale sourceRig targetRig bonePairs`. Pairs run from source to target. Use `retargetByName` when both rigs use shared identifiers. `retargetPose` transfers bind-relative deltas through each rig's bind axes. Root motion uses the supplied translation scale. Other offsets scale by their bind length ratio, with the root scale as the fallback for a zero-length source offset. Target bones outside the mapping take their bind transforms.

## Plant a foot, reach a target and turn the head

Run constraints on the final layered pose. Convert scene positions into model space first if the game places the character with a separate actor transform.

- Give `solveTwoLink` three consecutive joints and an `IKTarget` containing the target and pole points. The pole chooses the side of the bend. The `IKResult` reports the attainable distance range, the reach classification, the endpoint and its residual distance. A target beyond the range produces a pose at the nearest attainable distance.
- Use `captureContact` to remember a sole or palm frame from a pose, or create one with `contactFrame point normal heading` from a surface query. Give `solveContact` that frame, the sole or palm offset in the endpoint's local coordinates, a pole point and a weight. Its residual measures how closely the planted point matches the weighted goal. On sloped terrain, the contact frame orients the endpoint along the surface normal and heading.
- Call `aimBone head forward (GazeTarget lookAt weight limit)` to turn the supplied local forward axis toward a model-space point. `limit` caps the angular correction in radians before weight is applied.

Call `worldPose` after the solves. The constraint functions use the incoming pose, so apply overlapping constraints in the priority order of the scene.

## Let action playback deliver the cues

Attach motion, voice and marker cues to a clip with `mkPerformance`. On each update, `stepPerformance previous elapsed performance` returns the sampled pose and cues reached during the interval. Pass `Nothing` as the previous time on action start to include cues at time zero. After each update, retain the elapsed time and use it as the next interval's start. A time jump delivers all intervening cues in order, and a repeated elapsed time returns an empty cue list. The host uses the cue identifiers to play assets or trigger game events.

Use `mkCueTrack` and `cuesBetween` to drive the same event semantics from an action clock independent of a clip.
