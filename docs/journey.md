# Planning walks, ferries and meetings

Two residents agree to meet in the square and take the last boat to an island.
They can reach the quay by crossing a bridge. When that bridge moves, their
walk takes five ticks longer and the boat has already left. A delay to the
last boat makes the new route possible, with a later arrival at the picnic.

[Run the complete example](../examples/LastBoat.hs) from the repository root.

```shell
runghc -XGHC2021 -isrc examples/LastBoat.hs
```

| What changed | The party's shared journey |
|---|---|
| Original bridge | Meet at tick 18, board at 22, reach the island at 27 |
| Bridge moved | Reach the quay at 26, after the last departure |
| Last boat delayed | Board at 26 and reach the island at 31, after the original deadline |
| Picnic moved to tick 32 | Everyone makes it in time |

## Plan one journey

Use your own location and travel-mode types. Places need an `Ord` instance.
Each link has a stable ID and connects two places in one direction.

```haskell
import Itonami.Journey

main :: IO ()
main =
  case buildNetwork ["home", "quay", "island"] [lane, boat] of
    Left problem -> print problem
    Right world ->
      case planJourney world defaultPolicy (Request "home" "island" 17 (Just 35) 1) of
        Left reason -> print reason
        Right plan -> print (journeyArrival plan, sampleJourney 23 plan)
  where
    lane = Link (LinkId "lane") "home" "quay" "walk" (OnDemand 4) normalService
    boat = Link (LinkId "ferry") "quay" "island" "boat" (Every 10 40 15 8) normalService
```

The resident walks from tick 17 to 21, boards at 25, and reaches the island
at 33. Sampling tick 23 returns `WaitingAt "quay" 25`. At tick 25, the boat leg
starts at progress zero. Its `legLink` and the fraction from `Traveling` let the
game place the resident along its own path geometry.

Use the same integer tick unit across a network. Ready times and arrival
deadlines are inclusive. A zero-leg journey reaches its own origin at the
ready tick.

## Model a service and update it while the game runs

- `OnDemand duration` is useful for walking, flying, or any movement that can
  start when the traveler is ready.
- `Every first last interval duration` generates departures at `first` and each
  interval up to the inclusive nominal bound `last`. A delay can move the actual
  last departure past that bound.
- `Timetable [Departure scheduled duration delay seats]` supports different
  travel times, delays, and available seats for each run. A passenger can wait
  for an express that overtakes an earlier boat. Scheduled ticks identify runs
  within a link.

Put changes in the link's `ServiceState` and call `putLink` to produce a new
snapshot. A traversal must fit outside the half-open intervals in
`closedWindows`. The planner checks seats against both `availableSeats` on the
link and any per-run capacity. `Nothing` means unrestricted capacity. The game
owns reservations, boarding, and updates to the remaining-seat counts.
`delayDepartures` shifts scheduled departures, and `delayTravel` adds to
traversal duration. For `Timetable`, each run's delay also shifts its departure.

Keep the same link ID when retiming a service or moving a bridge. Use
`removeLink` to take a connection out of the network. With `inspectJourney`,
the game can check passages in a stored journey against a new snapshot and
decide whether to plan again from the resident's current place and tick.
The result identifies vanished or changed links, removed runs, blocked passages,
and adjusted times.

`MissedDeadline` supplies the earliest possible arrival when a journey would
work with more time. `Unreachable` supplies obstructions from the places the
traveler reached, such as a prohibition, a full boat, or no remaining departures.
A disconnected origin can have an empty list of obstructions.

## Use the game's rules and preferences

In a `Policy`, write `useLink` as a function of the link and the resident's
attributes. Return `Forbid` to rule out a link. `Permit extraTicks penalty`
allows the connection with nonnegative added travel time and preference cost.

Choose `Soonest` to minimize arrival time, `LeastPenalty` to minimize accumulated
penalty before comparing arrival, or `TimePlusPenalty` to give each unit of
penalty the same weight as one tick. A deadline applies in every order.
For example, a game can give roads a lower penalty when one resident dislikes
boat travel, or permit no boat travel for a different resident.

Build the network once and share it across queries. Repeating departures are
found by arithmetic, and walking and repeating services skip over entire
closures. Explicit timetables are indexed by actual departure. `Soonest` keeps
one best arrival at each place. The other orders also keep later arrivals when
their lower penalty could improve the final route. Equal choices are
deterministic for the same snapshot and policy.

## Meet and continue together

Pass a nonempty group of `Traveler person origin ready policy` values to
`planParty` with `Meeting place time destination deadline`. The group forms at
the requested tick if everyone can make it. With no requested tick, the group
forms as soon as all members can reach the place. Travelers can use that
meeting time as a deadline for their preferred approach.

The shared journey takes the largest added travel time from any member and
requires everybody to allow each link. It checks enough seats for the whole
party. Use `planPartyWith` to choose a shared route order that considers the
sum of member penalties. With `sampleParty` you can follow a single member
through their approach, the wait at the meeting place, and the shared route.
