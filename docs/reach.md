# When the hand falls three centimetres short

Noa wants the tide almanac. The first reach puts Noa's fingertips three centimetres from the book. The next plan starts with the stool. When the book is farther back, the same 12 cm stool cannot close the measured 16 cm gap, so Noa asks Ivo to slide the book forward.

Run [the Haskell example](../examples/Reach.hs) from the package directory.

```sh
runghc -Wall -Werror -isrc -XGHC2021 examples/Reach.hs
```

```text
Noa needs the tide almanac
  reach from the floor | hand gap 3.0 cm | fingertips fall short
  step onto the stool -> reach from the stool
  reach from the stool | hand gap 0.0 cm | book in hand
```

Each run uses the same goal and planning rules. The program checks the executed actions and the measured gaps against these four cases.

| What changes | First IK gap | What happens next |
| --- | --- | --- |
| Noa at the original shelf | 3.0 cm | Steps onto the stool, then reaches |
| Shoulder 6 cm higher, with the book in the same spot | 0.0 cm | Takes the book from the floor |
| Book 6 cm closer, with Noa's original rig | 0.0 cm | Takes the book from the floor |
| Book farther back, with Noa's original rig | 16.0 cm | Asks Ivo to slide the book forward, then reaches |

## Feed the physical result back into the plan

`resolve` poses a shoulder, elbow and fingertips and calls `Motion.solveTwoLink`. The returned `ikResidual` is the distance from the solved endpoint to the book. A gap of at most one millimetre confirms `BookInHand`. A larger gap becomes `Failed [Positive (ShortBy footing bookPlace gap)]`, where `gap` is rounded to millimetres. `recordOutcome` delivers the result to Mind before the next decision.

`opportunities` tracks a miss against the stance and book position that produced it. The planner can try again from a different stance or after the book moves. A stool shifts the shoulder upward by its height, so even the best alignment can close at most that much distance. The planning rule uses this bound, with a millimetre for rounding, to judge whether to try the stool. The following reach measures the new gap directly.

`play` executes the first action of each plan and replans from the confirmed result. The scene resolver applies the step as a change of footing and Ivo's reply as a change of book position. When adapting the example, report those effects when the platform and the other character actually move in the game, then call IK with the new positions.
