# The path ends where the call becomes audible

A runner starts at the shed. Every metre they listen for a call ten metres away. On a quiet day they stop at five metres. A headwind makes the same path three metres longer.

The [complete example](../integrations/ametsuchi/Quay.hs) combines Itonami with [Ametsuchi 0.2.0.0](https://github.com/M-simplifier/ametsuchi/releases/tag/v0.2.0.0). Its separate Cabal project pins the exact source commit. Run these commands from the source checkout. The first build needs Git and network access.

```sh
cd integrations/ametsuchi
cabal run itonami-quay
```

The threshold is 0.15. The game supplies a transmission factor of 1 or 0.55. `Mind.perceive` uses transmission divided by one plus distance for this unit call. We commit one `Trail.Step` on each real contact, including the first audible one. There is no authored endpoint. The second walk reinforces the old path. At second 30 the measured wear is 0.85 at the shed and 0.49 at the new tip. Recovery clears both by second 250.

The crate stands clear of the runner. From a different viewing line, `Placement.boxHit` finds it between a watcher and a flag. Move the crate and `Life.change` reports a newly visible flag. The crate also holds a footprint. Its key and local coordinates stay the same as the crate turns, moving the print from `(5.25,1.4,2)` to `(7,1.4,3.35)`. Trying to attach the print to the bank fails.

Both libraries leave the world rules with the game. Here the wind factor, attenuation by the crate, fixed step length and trail recovery are design choices. The example asserts the two stopping points, the view, the moved print and the wear values' ordering. [Ametsuchi contacts and recovery](https://github.com/M-simplifier/ametsuchi/blob/v0.2.0.0/docs/trails.md)
