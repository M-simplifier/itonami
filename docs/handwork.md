# Who is holding the bowl?

A potter finishes a bowl before the apprentice has cleared the shelf. The potter lowers it, waits, and lets go only after the apprentice has a grip. Jump straight to 2.375 seconds and both hands are on the rim.

Run the [complete example](../examples/Handwork.hs) from the **source** tree with GHC 9.6.7 or 9.14.1.

```sh
runghc -XGHC2021 -isrc examples/Handwork.hs
```

| Seconds | Work | Supporting hands | What changes |
| ---: | ---: | --- | --- |
| 0.625 | 50% | Potter's right | The bowl rises as the rim is smoothed. |
| 1.750 | 100% | Potter's right | The bowl stays at the offered height. |
| 2.125 | 100% | Potter's right | The apprentice reaches in, with weight 0.5. |
| 2.375 | 100% | Both | Each hand holds its own point on the same rim. |
| 2.625 | 100% | Apprentice's left | The potter withdraws, with weight 0.5. |
| 3.500 | 100% | Neither | The bowl rests on the shelf. |

## Drive the prop and both hands from one sample

Use `import qualified Itonami.Handwork as H` and `import qualified Itonami.Motion as M`. Choose your own hand keys. Two hands of one resident can have different keys.

```haskell
bowl = H.plan wheel
  [ H.Pick 0.25 PotterRight lipA
  , H.WorkTo 0.75 (pose (-0.28) 1) 1
  , H.Move 0.5 offer
  , H.WaitUntil (H.duration clear)
  , H.Pass 0.75 ApprenticeLeft lipB
  , H.Move 0.5 shelf
  , H.Place 0.25
  ]
```

1. Compile once. Handle `Left err` before scheduling. For `Right p`, sample `H.sample (now - startedAt) p` in seconds. Keep the start time and the resolved inputs, including the other worker's ready time, when unloading the scene.
2. Draw **one** prop at `H.objectPose f`. Use `H.progress f` to drive a change in the material or workpiece.
3. For each `g` in `H.grips f`, look up the free hand's position in world space by `H.gripHand g`. Its target is `M.lerpV (H.gripWeight g) free (H.gripPoint g)`. Convert that target into the rig's coordinate system before solving [IK](motion.md). A missing grip has zero weight. Keep sampling the underlying free pose throughout.
4. Read `H.holders f` for the hands supporting the prop. A weight of one can also occur at the first instant of withdrawal. Use `H.holding` for support. Keep inventory transfers and other one-time events in the game simulation. A frame can be sampled repeatedly or skipped.

## Find a height both hands can reach

`H.meet preferred giver taker` keeps the rotation and finds the closest feasible translation up to floating-point roundoff. Each `H.Reach shoulder radius local` gives a world-space shoulder, maximum extension in metres and a prop-local grip point. Use those same local points in `Pick` and `Pass`.

For a fixed rotation R, a grip on the prop can reach any translation inside the ball centred at `shoulder - R local` with the given radius. If the preferred translation falls outside the overlap, the nearest point lies on one sphere or their common circle. In the example a requested height of 1.35 m becomes about 1.23 m. With `Left (H.ApartBy gap)`, the two balls are separated by `gap` metres. Move a character closer, choose a different grip or change the angle and try again.

This solves maximum extension at the meeting pose. Check the whole motion, minimum reach, joint limits, balance, collisions and supports in the host game. `plan` accepts authored poses independently of `meet`.

## Timing and invariants

- A plan starts unheld at zero progress. It may end held. `Pick` needs a free prop. `Move`, `WorkTo`, `Pass` and `Place` need a holder. `Work` also works on a support. `Place` starts releasing at the current pose, so move onto the support first.
- Times are positive durations except for `WaitUntil`, a nonnegative deadline relative to the start. An elapsed deadline adds no time. `Hold` always adds its duration. Resolve a changing schedule in the game and rebuild with the new inputs if necessary.
- `Work` and `WorkTo` take an absolute progress target in [0, 1]. Progress cannot decrease. Pose, grip weights and work ease in and out with a cubic smoothstep. The prop stays still during pickup, handoff and release.
- A pass takes three equal intervals. The receiver joins, both hold, then the giver withdraws. The support list switches from giver to both to receiver at the two interior boundaries. No interval in the pass is unheld. Each grip point follows the prop's rotation and translation.
- Intervals include their start and exclude their end. Before zero and at NaN, sampling selects the start. From `H.duration p` on, sampling returns the final state. An empty plan is already finished. Construction takes linear time and space. Sampling uses a logarithmic lookup with no replay.
- Invalid step errors use zero-based indices. Times must be finite and each interval must advance the clock, including all three parts of a pass. Coordinates, local offsets and reach radii are finite and bounded in magnitude by 1e150 metres. Radii must be nonnegative.

Available in the Haskell library since 0.1.1.0. The town JSON format, command line and Studio workflow are unchanged. If your project pins `itonami ==0.1.0.0`, update the bound and the source revision together.
