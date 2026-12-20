# Find scenes in a rehearsal

Use `Itonami.Discovery` to find a handful of scenes in a long `Trace`. Read each result in the context of the project that produced it.

## Find a scene from the command line

The Bellwater project repeats every 120 ticks. Search three evenings and keep the reported resident and tick for inspection.

```sh
itonami discover examples/bellwater.json 360 blocks --min 3
itonami discover examples/bellwater.json 360 pairs --limit 3
itonami discover examples/bellwater.json 360 reads --who mara --limit 2
itonami explain examples/bellwater.json niko 32
```

Niko is turned away by the `cross-ferry` rule at ticks 32, 152 and 272. The first pair is Mara and Oren at the east landing from tick 44 to 45. Ivo's answer at tick 27 and Niko's attempt at tick 32 read effects of Mara's earlier-settled actions. Use `--offset` with `--limit` to read more results. `count` is the total number of matches, including those on other pages.

To see a route change, save this edit as `two-seats.edit.json`. It gives the ferry two seats on the first evening. When Oren moors at night, his rule restores one seat for the next day.

```json
[{"path":["facts","seats"],"was":1,"value":2}]
```

```sh
itonami apply examples/bellwater.json two-seats.edit.json two-seats.json
itonami discover two-seats.json 360 routes
```

The route result reports Niko on day 1, the second evening. He visits the bakery on the first evening and walks back from the quay on the second. `previous` and `current` report the leg count and up to the first eight legs and their event references.

## What the queries return

- `repeatedBlocks threshold trace` finds the same resident encountering a blocked rule repeatedly. It counts failed attempts across the whole trace, even if the resident succeeds in between. The minimum useful threshold is two. Groups with more blocks come first, and each group carries its attempts in trace order.
- `firstPrivateStays project trace` finds the first time each pair is alone together at a landmark. Each match is a maximal half-open interval `[stayFrom, stayUntil)`. Residents in transit are absent from both endpoints. At the tick a resident arrives and immediately sets off again, that resident never occupies the intermediate stop. An interval that remains open at the end of the run is reported through the last observed tick.
- `recordedReadsFrom resident trace` finds direct references from other residents’ decisions to this resident’s events. Both ends are `EventRef` values. A world requirement can read a write settled earlier in the same tick. The recorded dependency gives you a scene to inspect. Replay with a changed input to see whether the reader would have acted differently.
- `routeChanges project trace` compares adjacent complete days for each resident. The route is the ordered sequence of accepted movements between different landmarks, assigned to the day of departure. Compare the `legFrom` and `legTo` fields to see which stops changed. An empty route can mark a day at home.

Days are numbered from zero. Event references are `(time, residentId, ruleId)`. Use `Itonami.Observe.explain` to follow the recorded evidence for an event, including earlier events that the decision depended on in this run.

## Search from Haskell

Load `examples/bellwater.json` as a `Project` and give it to this function.

```haskell
import Itonami.Discovery
import Itonami.Project (Project, run)

readEvenings :: Project -> Either String ([RepeatedBlock], [PrivateStay], [RecordedRead], [RouteChange])
readEvenings project = do
  trace <- run project 240
  pure ( take 4 (repeatedBlocks 2 trace)
       , take 4 (firstPrivateStays project trace)
       , take 4 (recordedReadsFrom "mara" trace)
       , take 4 (routeChanges project trace)
       )
```

When Niko tries to board, look for the `cross-ferry` block. Mara took the last seat. The dependency between their same-tick events points to the seat count that Niko’s rule read. The ring also appears among Ivo’s recorded reads and leads to a separate scene at the east landing.

Choose a small limit for an API response and keep the event references for later inspection. Occupancy is calculated at arrival and departure boundaries. Route comparison works with days that have movement, plus the next day when needed to see a change to an empty route.
