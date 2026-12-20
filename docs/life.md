# A clock for the whole town

Use `Itonami.Life` in an existing game. Time is an integer in the unit you choose. All inputs and outputs are ordinary Haskell values.

```haskell
import qualified Itonami.Life as Life

today = Life.routine 24 [(7,"open"), (19,"close")]
-- The previous evening still applies at 02:00.
early = Life.at 2 <$> today  -- Right (Span (-5) 7 "close")
bells = Life.occasions 24 [7,19] 6 32  -- [(7,7),(19,19),(31,7)]
```

Check `occasions` over the interval `(previous,now]`, starting at -1 to include tick zero. Use `fraction` to sample a span. Changing the frame rate does not change the crossings. Record a dated observation with `learn`. Save the entries returned by `known` in the game's save format, then `restore` them. A delayed older observation cannot displace a newer one. For conflicting evidence and changing beliefs, see [Mind](mind.md).

`Life.step cast perceive intend settle apply world` asks every distinct actor to form an intention from the same snapshot. Pass just their perception to the decision rule. Resolve the whole set once, then apply the resulting events. `grant` accepts whole parties ordered by priority, waiting time and identity. For recurring queues use [Society](society.md). `change before after` gives the opportunities gained and lost.

## Direct a portable rehearsal

[FirstLight.hs](../examples/FirstLight.hs) builds a town in Haskell. The exact same `Project` can be exported with `projectJson`, opened in Studio and read back with `parseProject`. The portable language is deliberately finite. It uses integer knowledge, directed ties, shared facts and time windows. It cannot serialize arbitrary Haskell functions.

A run of `n` ticks includes decisions in `[0,n)`. Each decision follows these steps.

1. A free resident considers rules that match their origin, daily window, personal memory and outgoing relationships. Each rule can be attempted once per day. Highest priority wins, then smallest rule ID.
2. Resolve the proposals against the shared facts in descending priority and ascending resident ID. An unmet world requirement costs one tick and records a blocked attempt. A successful attempt applies all effects at departure. The next decision is at or after `end`.
3. A call reaches other residents within the radius using their interpolated positions at departure. A listener can first act on it at the next tick. Reconsider only actors involved in this round or newly informed by it. Others keep their next appointment.

A full day is `period` ticks. The clock wraps for rule eligibility. Memory, resources and relationships continue. Set explicit reset effects when the fiction calls for them. Repeatedly contested resources need a priority policy in this language. Use `Itonami.Society.Allocation` for a queue that ages across departures.

```haskell
import Itonami.Project

splitRun p = do
  start <- begin p
  morning <- advanceTo 30 start
  options <- inspectAt "ivo" morning
  dinner <- advanceTo 80 morning
  pure (options, snapshot dinner)
```

An earlier checkpoint stays valid. Advancing it to the same final tick in several jumps produces the same trace. Keep the project and elapsed tick to replay a portable run. A trace records results and read dependencies. The game's save schema must also retain any interactions supplied by the host.

Use `Itonami.Observe` to compose `acts`, `hears`, `visits` and `blocked` with `within` or `before`. A match records concrete events. `discover` returns matches, `preserve` keeps the first, and `search` tests named variations while keeping invalid projects distinct from empty results. `explain` follows recorded dependencies. Rerun a changed project before attributing an outcome to a specific edit.

## Generate a city and keep your favourite people

`populate seed ids build` gives each resident a stable draw per named field. A new clothing draw leaves the work shift alone. `retain ids old regenerated` keeps those residents in full and refuses to silently drop a missing identity. `relocate` changes one landmark and validates the resulting town.

```sh
ghc -O2 -rtsopts -isrc -XGHC2021 examples/City.hs -o City
./City verify
./City +RTS -s
```

On a Windows x64 run with GHC 9.14.1, generating 10,000 workers and replaying one 86,400-tick day with 20,000 commutes took 0.231 s elapsed. GHC reported 23,429,768 bytes maximum residency and 53 MiB total memory in use. The verification mode also reverses cast order and splits time at tick 24,372, checking the entire resulting trace. These are two shifts per resident, with no local broadcasts, rendering or pathfinding. A broadcast checks every resident. Measure the actual mix in your game.

The portable interpreter limits a rehearsal to one million ticks, 100,000 attempts and one million signal deliveries. The cast limit is 10,000 with 200,000 rules in total. Use shorter scenes for interactive review. The [Studio guide](studio.md) lists additional browser limits.
