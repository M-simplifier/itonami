# Bellwater

『鐘の渡し』。水車小屋から粉を運ぶマラを追い、対岸の窓に灯りがともるところまで見届けてください。

Mara has a sack of flour for Ivo's bakery. She rings the bell as she passes it. Ivo listens from the east landing, where he can hear her over the water. Downstream, at the quay, Oren has room for one passenger.

## Rehearse the evening

Open the Studio with both versions of the town loaded.

```sh
itonami review examples/bellwater.json 120 bellwater.html examples/delayed.json
```

Open `bellwater.html` and play the scene. Focus on Mara at the bell, then watch the ferry and the bakery window. The comparison uses the same town with a single change. Mara takes 26 ticks to carry the sack to the bell, up from 12.

| Watch | Bellwater | Delayed sack |
| --- | --- | --- |
| The bell | At 26, Ivo hears it from the east landing. He calls back at 27. | At 40, Ivo has already walked back to the bakery, outside the radius of the call. |
| The last seat | At 32, Mara takes the seat and Niko takes his spare wick home. | At 32, Niko takes the seat. Mara misses the boat and crosses the stone bridge at 53. |
| The bakery window | At 38, Ivo lights it to welcome the incoming ferry. | At 60, Ivo lights it with the spare wick Niko brought over. |
| The supper tin | Tess sees the light and sets out at 42. They share supper at 55. | Tess tries the window again at 64 and sets out at 65. They share supper at 75. |

In both versions, Mara delivers the flour and Tess carries her empty tin home. Read the timeline through tick 119 to see the ferry moored and the bakery dark. A fresh day starts at tick 120, with the deliveries and friendships recorded from the evening before.

## Try a small edit

- Give the boat two seats by setting `facts.seats` to `2`. Run the first evening and inspect the departures at tick 32.
- Set Ivo's outgoing `friend` tie with Mara to `0`. Scrub through ticks 26 and 27 and check when hearing the bell turns into an answer.
- Move Ivo's listening spot by editing the coordinates of `landing`. The 37-metre call is measured from the bell to each resident's position at the moment Mara rings.

Download the edited project from the Studio to replay it on the command line.

```sh
itonami run bellwater-edit.json 120
```

`itonami run` writes a JSON trace of what each resident attempted, where they went, and who heard them. A blocked attempt records the first unmet requirement. The summary holds the world facts, resident memories, and directed ties at the end of the run.

## Run the browser rehearsal tests

```sh
node test/rehearsal.cjs
node test/rehearsal.cjs path/to/itonami
```

Pass the built CLI to check the shared trace fields against Haskell across the two evenings, a moving-listener fixture, and seeded random projects.
