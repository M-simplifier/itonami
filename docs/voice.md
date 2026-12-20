# Record and audition NPC voices

Listen to [Across the Water](../examples/voice/across-the-water.wav). The lookout
calls, waits, and hears the ferryman answer. The two source takes are available
as [lookout-call.wav](../examples/voice/lookout-call.wav) and
[ferry-answer.wav](../examples/voice/ferry-answer.wav).

[The Haskell example](../examples/Voice.hs) synthesizes both wordless voices,
imports them as PCM, selects takes from a bank, and renders the exchange with
short reflections. It prints the scene times of the two hand-authored gestures.
The original generated samples are covered by the [project license](../LICENSE).

```sh
runghc -XGHC2021 -isrc examples/Voice.hs voice-preview
```

Run this from the repository root and open `voice-preview/across-the-water.wav`
in an audio player. Choose a different output directory to render another copy.

## Use your recording in a scene

Give each take a name, the audio for that recording, and its markers. Two takes
under the same key can have different timings. The key identifies the speaker,
cue, persona, and intention. A different intention can select a different set
of takes for the same speaker and cue.

```haskell
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Itonami.Voice

recordedTake :: String -> BS.ByteString -> Either VoiceError VoiceTake
recordedTake name bytes = do
  clip <- first VoiceAudioError (decodeWav bytes)
  mouth <- envelopeMarkers 0.025 clip
  mkVoiceTake name clip mouth

preview :: BS.ByteString -> BS.ByteString -> Either VoiceError BS.ByteString
preview callBytes replyBytes = do
  call <- recordedTake "across-the-dock" callBytes
  reply <- recordedTake "on-my-way" replyBytes
  let lookout = VoiceKey "lookout" "call" "eager" "ask-if-nearby"
      ferry = VoiceKey "ferry" "reply" "easygoing" "coming-over"
  bank <- mkVoiceBank [(lookout, call), (ferry, reply)]

  (opener, state) <- selectTake RoundRobin lookout 0 bank (initialVoiceState 42)
  firstLine <- placeVoice 0 defaultPlayback opener
  let gap = 0.26
  (response, _) <- selectTake (Cooldown 1.5) ferry (placementEnd firstLine + gap) bank state
  let replySound = defaultPlayback
        { playbackGain = 0.9, playbackPitch = 0.96, fadeOutSeconds = 0.03 }
  secondLine <- placeAfter firstLine gap replySound response
  encodeWav <$> renderAudition 48000 Stereo [firstLine, secondLine]
```

Write the result with `BS.writeFile` and play the WAV. To overlap two takes,
give each an absolute start time with `placeVoice` and pass both placements to
the same `renderAudition` call. The scene begins at time zero, with silence
until the first take. Pitch is a playback-rate multiplier, so a pitch of `2`
raises the voice an octave and halves its duration. Fades use playback seconds.
When a pair of loud takes overlaps, lower their gains to leave headroom.

`RoundRobin` starts each key at a seed-dependent offset and cycles through its
takes in the order supplied to `mkVoiceBank`. `Cooldown seconds` begins at the
same cursor and skips any take played within the cooldown window, including
takes played through `RoundRobin`. When every take is cooling down you get
`TakesCoolingDown`, and can retry later with your existing state. Keep the
returned state after a successful selection. Lookup is exact and times must
move forward or stay equal within each key. For a new scene clock, initialize a
new state. Use your own cue logic to choose a fallback key on `MissingVoiceKey`.

## Time mouth shapes and gestures

Use `envelopeMarkers` for a quick mouth-opening curve from the recording, or
give `mkVoiceTake` markers you have placed by hand. A `Mouth 0.12 0.7` opens
the mouth to 70% at 120 ms. `Gesture 0.25 "wave"` gives your animator a named
event at 250 ms. Add manual gestures to an envelope with ordinary list
concatenation. To trigger a gesture on each rising accent, use
`envelopeGestures windowSeconds threshold gestureName clip`.

`placementMarkers` gives the markers in scene seconds after adjusting for pitch
and placement. Use the placement and its `placementPlayback` settings to
schedule audio in your game. Interpolate between the mouth markers in your
animation system and dispatch named gestures to the character playing the take.

## PCM settings

Import accepts little-endian RIFF WAV in 8-, 16-, 24-, and 32-bit integer PCM,
including the PCM extensible format. Choose mono or stereo and a sample rate up
to 384 kHz. Each clip or complete audition can contain up to 16 million
interleaved samples. `encodeWav` writes 16-bit PCM. Use `encodeWavWith` to set a
different width. For procedural voices, `mkAudioClip` accepts finite samples
from -1 to 1 in interleaved channel order.

The offline mix uses linear interpolation for pitch and sample-rate changes,
rounds placement starts to output frames, averages stereo when rendering to
mono, and duplicates mono into both channels for stereo. It clips only after
mixing the takes. `wavSummary` reports the imported sample rate, channels,
bit depth, frames, duration, and peak sample amplitude as JSON.
