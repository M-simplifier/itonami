module VoiceSpec (tests) where

import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Either (isLeft)
import Data.List (sort)
import Data.Word (Word16)
import Itonami.Json (J(..))
import Itonami.Voice

tests :: [(String, Bool)]
tests =
  [ ("voice decodes independent signed little-endian PCM", independentPcm)
  , ("voice PCM depths and channel layouts round-trip", pcmRoundTrips)
  , ("voice unsigned PCM8 rounds and pads odd data", pcm8Padding)
  , ("voice accepts padded unknown chunks and extensions", ancillaryChunks)
  , ("voice accepts extensible integer PCM", extensiblePcm)
  , ("voice rejects incomplete and contradictory WAV chunks", malformedWavs)
  , ("voice rejects unsupported and empty audio", unsupportedAudio)
  , ("voice creates finite complete interleaved frames", validClipChecks)
  , ("voice summarizes usable WAV metadata", summary)
  , ("voice keys speaker, cue, persona and intention independently", exactVoiceKeys)
  , ("voice bank rejects duplicate names within a key", duplicateTakeChecks)
  , ("voice round-robin covers every take before repeating", roundRobinChecks)
  , ("voice cooldown skips recent takes and retries at expiry", cooldownChecks)
  , ("voice derives alternating openness and gesture accents", envelopeChecks)
  , ("voice validates and stably sorts manual timing", validateMarkers)
  , ("voice retimes mouth and gesture markers with pitch and gap", relativeTiming)
  , ("voice auditions scheduled silence, pitch and interpolation", pitchedAudition)
  , ("voice auditions overlapping fades and gain", fadedAudition)
  , ("voice resamples without changing native frame count", frameCounts)
  , ("voice audition duplicates mono and folds stereo", channelConversion)
  , ("voice saturates after summing large opposing voices", auditionClipping)
  , ("voice rejects invalid placement and oversized audition", invalidPlacement)
  ]

independentPcm :: Bool
independentPcm = case decodeWav signedFixture of
  Right clip -> audioSampleRate clip == 22050 && audioChannels clip == Mono
    && audioFrames clip == 3 && audioSamples clip == [1 / 32768, -1, 32767 / 32768]
  Left _ -> False

pcmRoundTrips :: Bool
pcmRoundTrips = and
  [ case mkAudioClip 44100 layout samples of
      Left _ -> False
      Right clip -> decodeWav (encodeWavWith depth clip) == Right clip
  | depth <- [Pcm8, Pcm16, Pcm24, Pcm32]
  , layout <- [Mono, Stereo]
  ]
  where
    samples = [-1, 0, 0.5, -0.125, 0.9921875, -0.9921875]

pcm8Padding :: Bool
pcm8Padding = case mkAudioClip 8000 Mono [1] of
  Left _ -> False
  Right clip ->
    let bytes = encodeWavWith Pcm8 clip
    in BS.length bytes == 46 && BS.drop 44 bytes == BS.pack [255, 0]
      && fmap audioSamples (decodeWav bytes) == Right [127 / 128]

ancillaryChunks :: Bool
ancillaryChunks =
  let withExtraChunks = wave (chunk "JUNK" (BS.pack [255]) <> pcmData <> chunk "LIST" BS.empty
        <> chunk "fmt " (pcmFormat 1 <> BS.pack [0, 0]))
  in decodeWav withExtraChunks == decodeWav signedFixture

extensiblePcm :: Bool
extensiblePcm = decodeWav bytes == decodeWav signedFixture
  where
    pcmGuid = BS.pack [1, 0, 0, 0, 0, 0, 16, 0, 128, 0, 0, 170, 0, 56, 155, 113]
    format = pcmFormat 0xfffe <> BS.pack [22, 0, 16, 0, 4, 0, 0, 0] <> pcmGuid
    bytes = wave (chunk "fmt " format <> pcmData)

malformedWavs :: Bool
malformedWavs = all (isLeft . decodeWav)
  [ BS.take (BS.length signedFixture - 1) signedFixture
  , signedFixture <> BS.pack [0]
  , wave (chunk "fmt " (BS.take 15 (pcmFormat 1)) <> pcmData)
  , wave (chunk "fmt " (pcmFormat 1 <> BS.pack [1, 0]) <> pcmData)
  , wave (chunk "fmt " (overwrite 8 [0, 0, 0, 0] (pcmFormat 1)) <> pcmData)
  , wave (chunk "fmt " (overwrite 12 [4, 0] (pcmFormat 1)) <> pcmData)
  , wave (chunk "fmt " (pcmFormat 1) <> chunk "data" (BS.pack [0]))
  , wave (chunk "fmt " (pcmFormat 1) <> pcmData <> pcmData)
  , wave (chunk "fmt " (pcmFormat 1) <> chunk "fmt " (pcmFormat 1) <> pcmData)
  , wave (chunk "fmt " (pcmFormat 1))
  , wave (chunk "fmt " (pcmFormat 1) <> Char8.pack "JUNK\1\0\0\0X")
  , wave (chunk "fmt " (pcmFormat 1) <> Char8.pack "data\255\255\255\255")
  ]
  where
    overwrite offset bytes target = BS.take offset target <> BS.pack bytes <> BS.drop (offset + length bytes) target

unsupportedAudio :: Bool
unsupportedAudio =
  decodeWav (wave (chunk "fmt " (pcmFormat 3) <> pcmData)) == Left (UnsupportedWav "expected integer PCM")
  && decodeWav (wave (chunk "fmt " (pcmFormat 1) <> chunk "data" BS.empty)) == Left EmptyAudio

validClipChecks :: Bool
validClipChecks = mkAudioClip 0 Mono [0] == Left (InvalidSampleRate 0)
  && mkAudioClip 8 Mono [] == Left EmptyAudio
  && mkAudioClip 8 Stereo [0.5] == Left (IncompleteFrame Stereo)
  && mkAudioClip 8 Mono [0, 0 / 0] == Left (InvalidSample 1)
  && mkAudioClip 8 Mono [2] == Left (InvalidSample 0)

summary :: Bool
summary = wavSummary signedFixture == Right (Obj
  [ ("sampleRate", Num 22050)
  , ("channels", Num 1)
  , ("bitsPerSample", Num 16)
  , ("frames", Num 3)
  , ("seconds", Num (3 / 22050))
  , ("peak", Num 1)
  ])

primaryKey :: VoiceKey
primaryKey = VoiceKey "lookout" "call" "lively" "ask-if-nearby"

exactVoiceKeys :: Bool
exactVoiceKeys = isTrue $ do
  primary <- simpleTake "main"
  variants <- traverse simpleTake ["speaker", "cue", "persona", "intention"]
  let otherKeys = [primaryKey {voiceSpeaker = "ferry"}, primaryKey {voiceCue = "reply"},
        primaryKey {voicePersona = "soft"}, primaryKey {voiceIntention = "warn"}]
      entries = (primaryKey, primary) : zip otherKeys variants
  bank <- mkVoiceBank entries
  let choose key = fmap (takeName . fst) (selectTake RoundRobin key 0 bank (initialVoiceState 0))
  names <- traverse (choose . fst) entries
  pure (names == map (takeName . snd) entries
    && choose (primaryKey {voiceCue = "hum"}) == Left (MissingVoiceKey (primaryKey {voiceCue = "hum"})))

duplicateTakeChecks :: Bool
duplicateTakeChecks = isTrue $ do
  take' <- simpleTake "same-name"
  let alternate = primaryKey {voiceIntention = "warn"}
      blank = primaryKey {voiceCue = " "}
  _ <- mkVoiceBank [(primaryKey, take'), (alternate, take')]
  pure (mkVoiceBank [(primaryKey, take'), (primaryKey, take')] == Left (DuplicateTake primaryKey "same-name")
    && mkVoiceBank [(blank, take')] == Left (BlankKeyField blank))

roundRobinChecks :: Bool
roundRobinChecks = isTrue $ do
  takes <- traverse simpleTake ["A", "B", "C"]
  bank <- mkVoiceBank [(primaryKey, take') | take' <- takes]
  let sample seed = chooseSix bank (initialVoiceState seed) [0..5]
  chosen <- sample 25
  repeated <- sample 25
  different <- sample 26
  let (firstCycle, secondCycle) = splitAt 3 chosen
  pure (sort firstCycle == ["A", "B", "C"] && firstCycle == secondCycle
    && chosen == repeated && take 1 chosen /= take 1 different)
  where
    chooseSix _ _ [] = Right []
    chooseSix bank state (time:rest) = do
      (take', next) <- selectTake RoundRobin primaryKey time bank state
      remaining <- chooseSix bank next rest
      pure (takeName take' : remaining)

cooldownChecks :: Bool
cooldownChecks = isTrue $ do
  takes <- traverse simpleTake ["A", "B"]
  bank <- mkVoiceBank [(primaryKey, take') | take' <- takes]
  let choose = selectTake (Cooldown 0.1) primaryKey
  (firstTake, state1) <- choose 4 bank (initialVoiceState 1)
  (secondTake, state2) <- choose 4.02 bank state1
  (repeated, _) <- choose 4.1 bank state2
  pure (takeName firstTake /= takeName secondTake && repeated == firstTake
    && choose 4.05 bank state2 == Left (TakesCoolingDown primaryKey)
    && choose 4.01 bank state2 == Left (SelectionTimeWentBack primaryKey 4.02 4.01)
    && selectTake (Cooldown (-1)) primaryKey 4 bank state2 == Left (InvalidCooldown (-1)))

envelopeChecks :: Bool
envelopeChecks = isTrue $ do
  clip <- fromSamples 4 Mono [0, 0, 0.5, 0.5, 0, 0, 0.5, 0.5]
  mouth <- envelopeMarkers 0.5 clip
  accents <- envelopeGestures 0.5 0.8 "nod" clip
  pure (mouth == [Mouth 0 0, Mouth 0.25 0, Mouth 0.75 1, Mouth 1.25 0, Mouth 1.75 1, Mouth 2 0]
    && accents == [Gesture 0.75 "nod", Gesture 1.75 "nod"])

validateMarkers :: Bool
validateMarkers = isTrue $ do
  clip <- fromSamples 2 Mono [0.5, -0.5]
  let mid = Mouth 0.5 0.8
      tilt = Gesture 0.5 "tilt"
      end = Mouth 1 0
      illegal = [Mouth 0.5 2, Mouth (-1) 0, Gesture 0.5 " ", Gesture 1.01 "late"]
  take' <- mkVoiceTake "lean" clip [end, mid, tilt]
  pure (takeMarkers take' == [mid, tilt, end]
    && all (\marker -> mkVoiceTake "lean" clip [marker] == Left (InvalidMarker marker)) illegal)

relativeTiming :: Bool
relativeTiming = isTrue $ do
  clip <- fromSamples 2 Mono [0.5, -0.5]
  take' <- mkVoiceTake "answer" clip [Gesture 0 "face", Mouth 0.5 0.5, Mouth 1 0]
  lead <- placeVoice 1.25 (defaultPlayback {playbackPitch = 2}) take'
  reply <- placeAfter lead 0.25 defaultPlayback take'
  pure (placementEnd lead == 1.75 && placementStart reply == 2 && placementEnd reply == 3
    && placementMarkers lead == [Gesture 1.25 "face", Mouth 1.5 0.5, Mouth 1.75 0]
    && placementMarkers reply == [Gesture 2 "face", Mouth 2.5 0.5, Mouth 3 0])

pitchedAudition :: Bool
pitchedAudition = isTrue $ do
  clip <- fromSamples 4 Mono [0, 0.25, 0.5, -0.5]
  take' <- mkVoiceTake "pitch" clip []
  fast <- placeVoice 0.5 (defaultPlayback {playbackPitch = 2}) take'
  slow <- placeVoice 0 (defaultPlayback {playbackPitch = 0.5}) take'
  quick <- renderAudition 4 Mono [fast]
  stretched <- renderAudition 4 Mono [slow]
  pure (audioSamples quick == [0, 0, 0, 0.5]
    && audioSamples stretched == [0, 0.125, 0.25, 0.375, 0.5, 0, -0.5, -0.5])

fadedAudition :: Bool
fadedAudition = isTrue $ do
  clip <- fromSamples 4 Mono [1, 1, 1, 1]
  take' <- mkVoiceTake "fade" clip []
  firstVoice <- placeVoice 0 (defaultPlayback {playbackGain = 0.5, fadeInSeconds = 0.5, fadeOutSeconds = 0.5}) take'
  secondVoice <- placeVoice 0.5 (defaultPlayback {playbackGain = 0.25}) take'
  mix <- renderAudition 4 Mono [firstVoice, secondVoice]
  pure (audioSamples mix == [0, 0.25, 0.5, 0.25, 0.25, 0.25])

frameCounts :: Bool
frameCounts = isTrue $ do
  clip <- fromSamples 44100 Mono [0.5, 0.25, 0]
  take' <- mkVoiceTake "three-frames" clip []
  voice <- placeVoice 0 defaultPlayback take'
  doubled <- renderAudition 88200 Mono [voice]
  native <- renderAudition 44100 Mono [voice]
  pure (audioFrames doubled == 6 && native == clip)

channelConversion :: Bool
channelConversion = isTrue $ do
  clip <- fromSamples 2 Stereo [1, -1, -0.5, 1]
  stereo <- mkVoiceTake "stereo" clip [] >>= placeVoice 0 defaultPlayback
  mono <- renderAudition 2 Mono [stereo]
  placement <- mkVoiceTake "mono" mono [] >>= placeVoice 0 defaultPlayback
  stereoAgain <- renderAudition 2 Stereo [placement]
  pure (audioSamples mono == [0, 0.25] && audioSamples stereoAgain == [0, 0, 0.25, 0.25])

auditionClipping :: Bool
auditionClipping = isTrue $ do
  upper <- fromSamples 1 Mono [1]
  lower <- fromSamples 1 Mono [-1]
  let playback = defaultPlayback {playbackGain = 1e308}
  loud <- mkVoiceTake "upper" upper [] >>= placeVoice 0 playback
  opposite <- mkVoiceTake "lower" lower [] >>= placeVoice 0 playback
  silent <- renderAudition 1 Mono [loud, loud, opposite, opposite]
  clipped <- renderAudition 1 Mono [loud, loud]
  pure (audioSamples silent == [0] && audioSamples clipped == [1])

invalidPlacement :: Bool
invalidPlacement = isTrue $ do
  take' <- simpleTake "call"
  let infinite = 1 / 0
      badPitch = defaultPlayback {playbackPitch = -1}
      badGain = defaultPlayback {playbackGain = infinite}
  future <- placeVoice 1e12 defaultPlayback take'
  pure (placeVoice 0 badPitch take' == Left (InvalidVoicePitch (-1))
    && placeVoice 0 badGain take' == Left (InvalidVoiceGain infinite)
    && renderAudition 48000 Stereo [future] == Left (VoiceAudioError AudioTooLong)
    && renderAudition 48000 Stereo [] == Left EmptyAudition)

simpleTake :: String -> Either VoiceError VoiceTake
simpleTake name = fromSamples 4 Mono [0.5, -0.5, 0.25, 0] >>= \clip -> mkVoiceTake name clip []

fromSamples :: Int -> ChannelLayout -> [Double] -> Either VoiceError AudioClip
fromSamples rate layout = first VoiceAudioError . mkAudioClip rate layout

isTrue :: Either VoiceError Bool -> Bool
isTrue = either (const False) id

signedFixture :: BS.ByteString
signedFixture = wave (chunk "fmt " (pcmFormat 1) <> pcmData)

pcmFormat :: Word16 -> BS.ByteString
pcmFormat formatCode = strictBuilder (Builder.word16LE formatCode) <> BS.pack
  [1, 0, 34, 86, 0, 0, 68, 172, 0, 0, 2, 0, 16, 0]

pcmData :: BS.ByteString
pcmData = chunk "data" (BS.pack [1, 0, 0, 128, 255, 127])

wave :: BS.ByteString -> BS.ByteString
wave bytes = chunk "RIFF" (Char8.pack "WAVE" <> bytes)

chunk :: String -> BS.ByteString -> BS.ByteString
chunk name bytes = Char8.pack name <> strictBuilder (Builder.word32LE (fromIntegral (BS.length bytes)))
  <> bytes <> if odd (BS.length bytes) then BS.singleton 0 else BS.empty

strictBuilder :: Builder.Builder -> BS.ByteString
strictBuilder = Lazy.toStrict . Builder.toLazyByteString
