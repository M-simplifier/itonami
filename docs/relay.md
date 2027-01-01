# Follow one mailbag across midnight

At 00:02 the post office opens one bag. Upriver, two couriers have their
hands on a second bag. At the depot someone is packing a third. Which one
left at 23:40?

Run [the night mail example](../examples/Relay.hs) from the source root.

```sh
runghc -XGHC2021 -isrc examples/Relay.hs
```

## Give the bag a number

Pick one integer unit for the whole service. Here a tick is a minute.
Bag zero leaves at minute 1420 (23:40). A bag leaves every 30 minutes.
We can see each bag from ten minutes before departure through minute 54
of its trip. Keep counting past midnight.

```haskell
import qualified Itonami.Relay as R

main :: IO ()
main = do
  service <- either (fail . show) pure (R.relay 1420 30 (-10) 55)
  print (R.active 1442 service)
```

| Bag | Departure | Age at 00:02 | What we see |
| ---: | ---: | ---: | --- |
| −1 | 23:10 | 52 | The post office opens the bag. |
| 0 | 23:40 | 22 | Both couriers hold the bag. |
| 1 | 00:10 | −8 | The depot is packing the bag. |

Keep the **service identifier and serial** together in a save or on a prop.
Use the same schedule and clock origin on reload. At 00:32, `R.latest 1472 service`
gives bag 1, but `R.track 0 1472 service` still finds bag 0, now 52 minutes old.
At 00:35 it returns `Nothing`. Keep using the original key for any later record
of delivery. The bag keeps its number when the carrier changes.

## Choose the clock for the question

- **Which bags are here?** Use `active` on arrival, reload or rewind. It solves
  `begin <= now - epoch - serial * period < end` for the range of serials
  and visits only those bags, oldest first. The schedule extends both ways
  from the epoch. Filter serials if your service has a first or last departure.
- **Which bag just left?** `latest` returns the last release at or before
  the tick, even outside the observation window. `releasedAt` gives the
  absolute departure tick for any serial. The period must be positive and
  the window must have `begin < end`.
- **What happened between frames?** `R.crossings [22,52] 1439 1442 service`
  gives `[(1442, R.Load (-1) 52), (1442, R.Load 0 22)]`. The interval
  excludes its start and includes its end. Events at the same tick appear
  oldest bag first. A repeated age counts once. Ages outside the window
  are ignored. A pause or rewind yields no events. Advancing again will
  report those events again. For a seek, use `active` and reset the previous
  tick to the new time to avoid replaying effects.

Use [Handwork](handwork.md) to place the couriers' hands. Match the release
and contact clocks at their boundaries, particularly if a pose uses floating
point seconds. A shared grip still has one bag to draw. The example assigns
the actions to the ages. The host owns movement, interruptions and any actual
delays. [Journey](journey.md) handles routes and seat limits.

## Design references

[OpenTTD's cargo packets](https://docs.openttd.org/source/d8/dad/cargopacket_8cpp_source)
keep origin and time in transit with the cargo. [Factorio's transport belts](https://www.factorio.com/blog/post/fff-176)
use relative distances to avoid updating every item. Here a serial and the
service clock suffice to reconstruct a bag's age on demand.

[The tropical and zonotopal geometry of periodic timetables](https://arxiv.org/pdf/2204.13501)
describes integer offsets across periods. Keeping the full age alongside its
phase preserves both events at 00:02. [Connection Scan Algorithm](https://arxiv.org/pdf/1703.05997)
organizes connections by time while retaining trip identity. Relay uses that
distinction to order events on a single recurring service.
