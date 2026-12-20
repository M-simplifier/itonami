# Play a Character Studio recipe in Haskell

A Character Studio export directs one resident's performance for one activity.
Keep the recipe JSON, its GLB model and its WAV recording together in your asset
catalog. Itonami evaluates the pose and scene-space triangles alongside a
time-aligned voice take.

## Inspect the lantern performance

Run this from the repository root.

```console
cabal run itonami -- performance examples/figure/lantern.json examples/figure/lantern.glb 0.5 examples/voice/ferry-answer.wav
```

The sample selects the `Signal` clip, turns the body, adjusts the lantern hinge,
and applies an amber tint. At 0.5 seconds the report shows the sampled
animation time, triangle counts, deformed bounds and the first vertex's position
and final base color. The voice has reached 0.25 seconds of its recording
because its onset is 0.25 seconds into the action. Set `voice` to `null` to
make an unvoiced recipe and omit the WAV argument.

## Use the evaluated frame in a game

`decodeRecipe` checks the exported JSON value, and `encodeRecipe` writes it
back as a version-1 recipe. The host can use `recipeModelFile` and
`recipeVoiceFile` as asset catalog keys. Pass the resolved bytes to
`preparePerformance`. It checks the GLB's source indices and decodes the
optional WAV. Keep the prepared value while sampling successive frames.

```haskell
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Itonami.Json (J)
import Itonami.Performance

prepareCharacter :: J -> ByteString -> Maybe ByteString -> Either String PreparedPerformance
prepareCharacter json model recording = do
  recipe <- first show (decodeRecipe json)
  first show (preparePerformance recipe model recording)
```

`samplePerformance elapsed prepared` gives a complete frame at a nonnegative
elapsed time in seconds. Submit `frameGeometry` as indexed triangle streams.
`framePose` contains the edited node transforms on the imported rig.
Its `frameMotionSeconds` holds at the clip's duration once the animation ends.
The base color of each primitive already includes the recipe's linear tint.
Multiply that base color by the vertex color for rendering, as with other
[imported assets](asset.md).

If a project drives the scene, call `sampleEvent secondsPerTick currentTick event prepared`
for its active activity. The recipe's `resident` and `cue` match the successful
event's resident and stable rule ID. Use a fractional `currentTick` for smooth
sampling between scheduler ticks. At half a second per tick, one tick after the
start of Ivo's `answer-bell` rule samples the same frame as the command above.
The event stops yielding the performance at its exclusive end tick.

`performanceVoice` exposes the prepared [voice placement](voice.md) with the
recording, onset and playback gain. Use it with the host's audio device or with
`Itonami.Voice.renderAudition`. `frameVoice` reports when the voice is waiting,
playing or finished. While playing it gives the recording's position in
seconds and a mouth-openness signal. The signal uses 40 ms RMS windows and
linear interpolation between markers.

## Recipe fields

Every field shown in [lantern.json](../examples/figure/lantern.json) is required.

| Field | Value |
| --- | --- |
| `version` | `1` |
| `resident`, `cue` | Project IDs for the resident and activity rule |
| `model` | Portable GLB basename |
| `animation` | Zero-based source animation index, or `null` for the rest pose |
| `tint` | `#RRGGBB`. Components divided by 255 multiply the material's linear base RGB |
| `body` | Euler angles that rotate the whole model around the scene origin |
| `bones` | Array of `{"node": index, "rotate": [x,y,z]}`. Each source node may occur once |
| `voice` | `{"file": basename, "start": seconds, "gain": linearGain}` or `null`. Start is in [0, 3600] and gain in [0, 2] |

Asset basenames use up to 128 Unicode scalar characters and end with
`.glb` or `.wav` as appropriate. The extension is case-insensitive.
Path separators, control characters and Windows device names are invalid.

Both rotation fields use degrees in [-180, 180]. They compose rotations about
X, then Y, then Z. Each node adjustment is post-multiplied on its sampled local
rotation so the pivot stays fixed. The body rotation also turns translations
on the rig's root nodes. Voice plays once over the half-open interval from
its onset to its end. Its offset and duration are independent of clip duration.
