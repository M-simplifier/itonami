# Why did one animal come back early?

In the [runnable example](../examples/Ecology.hs), an adult breaks away from the herd to tend a newborn. Clip the grass for three seconds and that same adult stays out with the others.

Run this from the source tree with GHC 9.6.7 or 9.14.1.

```sh
runghc -XGHC2021 -isrc examples/Ecology.hs
```

The first two samples jump straight to 46.875 seconds. Look for `AnimalId 37 1 0`.

| Grass at the birth opportunity | Present | Adult in slot 1 | Slot 0 |
| --- | ---: | --- | --- |
| 0.85 | 11 | `Return`, tending the child | Newborn, generation 1 |
| 0 from 45 to 48 seconds | 10 | `Roam` | Vacant |

A birth opportunity falls at 45 seconds. Removing grass after that decision changes later meals and leaves the birth intact. Try changing the start of the cut to 45.1 seconds.

## Put a flock on your clock

```haskell
import qualified Itonami.Ecology as E

pasture :: Double -> E.Habitat
pasture _ = E.Habitat 0.85 0.65 0.7

visit :: Double -> Either E.FlockError [E.Animal]
visit seconds = E.sample seconds pasture <$> E.flock E.Grazer 11 120 37
```

Construct the flock once with a kind, positive capacity, positive finite seconds per day and unique group key. Keep these four values stable for the lifetime of a save. Pass elapsed seconds since the first dawn. If the host starts at midnight, align its clock to dawn first.

`Habitat` takes short grass, wind strength and protective cover in that order. Values clamp to [0,1] and NaN becomes zero. The game supplies the history at the **requested** time. A constant function is right for a constant landscape. Returning today's weather for every past date will rewrite earlier decisions.

- `sample t field flock` returns occupied slots in order. Gaps are normal. Use `slot` to place an animal and `animalId` for its memories. The latter contains the group, slot and generation.
- `observe who t field flock` returns `Nothing` once that individual is gone. Its replacement has a different ID. The slot index in the returned list can change when a neighbour leaves.
- `parent` remembers the adult present at birth. `tending` identifies the child an adult is currently tending. Look up the matching ID in the same sample when drawing a pair.
- `chooseSite a [(key, habitat)]` ranks reachable patches for feeding, watching the wind or finding shelter. Put closer ones first to break ties. The result is a suggestion. The game owns movement between sites and any change to grass supplies.

## Show the decision

One day has 32 decision beats. `activity` changes at the start of a beat. Pose weights ease from the previous decision to the new one. Each channel is a fraction in [0,1].

| Read | What to show |
| --- | --- |
| `headDown`, `bite` | Lower the neck to the grass and move the jaw. `bite` is already weighted by the lowered head. |
| `doze`, `alert` | Relax the knees and eyelids, or turn the head and ears into the breeze. |
| `outing` | Follow an outward path as this rises and return as it falls. The game decides whether a creature walks, hops or flies. |
| `hunger`, `fatigue` | Show the cost of foraging or travel and the effect of eating and sleeping. |
| `stage`, `ageDays` | Distinguish arrival, youth, adulthood and departure. Use age for growth. |
| `body`, `glow` | Fade the silhouette in or out over two beats. Light peaks at the midpoint. Sample it as a continuous signal so repeated visits never double-trigger a burst. |

For the example herd, slot 0 begins watching at 18.75 seconds. Its departing light peaks at 37.5 seconds and the slot is empty at 41.25 seconds. The newborn's light peaks at 48.75 seconds. Going backwards through these instants recovers the same individuals and poses.

## What the two kinds do

**Grazer.** The first wind reading of at least 0.45 on beats 5 through 12 sends one call. The first slot can respond immediately and other pairs respond later. Only sufficiently fed, rested animals old enough to travel can set off. A parent stays near a new arrival for six beats, turning back early if necessary. Animals that missed the call stay behind. The herd sleeps from beat 25.

**Burrower.** Forage around dawn and dusk, sleep through beats 8 to 16, and retreat when exposed wind exceeds 0.58. Cover reduces exposure by up to 55%. Compare `Habitat 1 0.95 0` and `Habitat 1 0.95 1` on beat 5.

## How far back does a visit look?

These are short game lifetimes. Each slot has a staggered opportunity every three days for grazers or two days for burrowers. A deterministic threshold compares the resources at that instant with the needs of the incoming generation. Paired slots are half a cycle apart. A surviving adult can care for the newcomer. A vacant group can be repopulated from outside when food returns. This is an open population model.

An admitted animal accumulates hunger and fatigue one beat at a time. Hunger reaching one starts an irreversible departure. Otherwise the last three beats of the cycle cover departure and a vacant beat. No life crosses the next opportunity. Generations can skip numbers. The initial population has a well-fed, sheltered prehistory so a first visit can already find adults.

A sample rebuilds only the current lives and enough preceding time to identify their parents. It shares a window of at most 176 dated habitat readings for grazers or 128 for burrowers, independent of elapsed days. It never requests negative times or future weather. Negative or non-finite sample times select zero. A change entirely between beats can be missed. Use a clock with enough precision to distinguish beats.

Available in the Haskell library since 0.1.2.0. Existing project JSON, editors and CLI remain compatible. Update an exact Cabal bound and the pinned source revision together.
