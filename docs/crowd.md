# Forty thousand passengers at one station

At Gullbridge, a family of four arrives with the first crowd. In [the simulation](../examples/Crowd.hs) they board together at minute 72 on a regular day. On a day with three cancellations and a short train, they board at minute 90.

Each party submits one `Claim` for all its seats. Every scheduled departure runs `allocate`, carrying its returned `FairQueue` into the next departure. A cancellation supplies zero seats. Parties arriving in a later wave include lower keys than the older crowd, so key order alone would admit them too early.

The example checks that every departure divides the arrivals and previous queue into intact parties, that used and empty seats sum to the train's capacity, and that reversing submissions produces the same full result. A scalar seat counter independently checks boarding in order of arrival. Within an arrival wave, parties are considered in key order. An older bundle that exceeds the seats left yields to the next feasible bundle.

| Same 40,000 arrivals | Seats offered | Boarded | Waiting at closing | Person-minutes on platform |
| --- | ---: | ---: | ---: | ---: |
| Regular | 43,224 | 40,000 | 0 | 1,946,082 |
| Disrupted | 36,920 | 36,920 | 3,080 in 1,232 parties | 2,510,286 |

Platform time counts six minutes for every passenger waiting between consecutive departures. The simulation closes with the last departure.

## Run and measure

From the project root, create `.work/crowd` and build the standalone example.

```sh
ghc -isrc -XGHC2021 -O2 -rtsopts -outputdir .work/crowd -o .work/crowd/crowd.exe examples/Crowd.hs
./.work/crowd/crowd.exe +RTS -s
```

These Windows x86-64 measurements cover both 24-departure scenarios, the reversed-input replay of each departure, and the reference checks.

| GHC | RTS elapsed | Heap allocation | Peak live heap | RTS memory in use |
| --- | ---: | ---: | ---: | ---: |
| 9.14.1 | 0.751–1.214 s across three runs | 1,538,239,264 B | 4,034,992 B | 16 MiB |
| 9.6.7 | 1.012 s in one run | 1,647,219,848 B | 4,215,272 B | 18 MiB |

All four runs produced identical station reports. Cumulative heap allocation tracks the work of building and discarding queues over the day. Peak live heap tracks the retained working set sampled by the garbage collector.
