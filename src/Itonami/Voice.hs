-- | Import recorded or procedural voices, choose a take, and audition a scene.
-- All times use seconds. The host owns file access and real-time playback.
module Itonami.Voice
  ( AudioClip
  , ChannelLayout(..)
  , PcmDepth(..)
  , PcmError(..)
  , mkAudioClip
  , audioSampleRate
  , audioChannels
  , audioFrames
  , audioDuration
  , audioSamples
  , audioPeak
  , decodeWav
  , encodeWav
  , encodeWavWith
  , wavSummary
  , VoiceError(..)
  , VoiceKey(..)
  , VoiceMarker(..)
  , markerTime
  , envelopeMarkers
  , envelopeGestures
  , VoiceTake
  , mkVoiceTake
  , takeName
  , takeAudio
  , takeMarkers
  , VoiceBank
  , mkVoiceBank
  , SelectionStrategy(..)
  , VoiceState
  , initialVoiceState
  , selectTake
  , VoicePlayback(..)
  , defaultPlayback
  , VoicePlacement
  , placeVoice
  , placeAfter
  , placementStart
  , placementEnd
  , placementPlayback
  , placementTake
  , placementMarkers
  , renderAudition
  ) where

import Control.Monad (foldM, forM_, unless, when)
import Data.Array.ST (newArray, readArray, runSTUArray, writeArray)
import qualified Data.Array.Unboxed as Array
import Data.Bifunctor (first)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Char (isSpace, ord)
import Data.List (find, sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Itonami.Json (J(..))
import Itonami.Voice.Pcm

-- | Inspect a WAV for use in a tool or build script. Amplitudes are normalized
-- against digital full scale and time is reported in seconds.
wavSummary :: BS.ByteString -> Either String J
wavSummary wav = do
  (depth, clip) <- first show (decodeWavDetails wav)
  pure (Obj
    [ ("sampleRate", Num (fromIntegral (audioSampleRate clip)))
    , ("channels", Num (fromIntegral (channelCount (audioChannels clip))))
    , ("bitsPerSample", Num (fromIntegral (pcmBits depth)))
    , ("frames", Num (fromIntegral (audioFrames clip)))
    , ("seconds", Num (audioDuration clip))
    , ("peak", Num (audioPeak clip))
    ])

-- | An exact lookup in a voice bank. Values are supplied by the game's cast
-- and dialogue system. Each field must contain a non-space character.
data VoiceKey = VoiceKey
  { voiceSpeaker :: !String
  , voiceCue :: !String
  , voicePersona :: !String
  , voiceIntention :: !String
  } deriving (Eq, Ord, Show)

-- | Mouth openness in [0, 1], or a named gesture for the host to trigger. Both
-- constructors take time in seconds as their first argument.
data VoiceMarker = Mouth !Double !Double | Gesture !Double !String
  deriving (Eq, Show)

markerTime :: VoiceMarker -> Double
markerTime (Mouth time _) = time
markerTime (Gesture time _) = time

data VoiceError
  = VoiceAudioError !PcmError
  | BlankTakeName
  | InvalidMarker !VoiceMarker
  | BlankKeyField !VoiceKey
  | DuplicateTake !VoiceKey !String
  | MissingVoiceKey !VoiceKey
  | InvalidSelectionTime !Double
  | SelectionTimeWentBack !VoiceKey !Double !Double  -- ^ Previous time, requested time.
  | InvalidCooldown !Double
  | TakesCoolingDown !VoiceKey
  | InvalidEnvelopeWindow !Double
  | InvalidEnvelopeThreshold !Double
  | BlankGestureName
  | InvalidVoiceStart !Double
  | InvalidVoiceGap !Double
  | InvalidVoiceGain !Double
  | InvalidVoicePitch !Double
  | InvalidFadeIn !Double
  | InvalidFadeOut !Double
  | UnrepresentableVoiceEnd
  | EmptyAudition
  deriving (Eq, Show)

-- | A checked recording or generated voice, with source-relative markers.
data VoiceTake = VoiceTake !String !AudioClip ![VoiceMarker] deriving (Eq, Show)

takeName :: VoiceTake -> String
takeName (VoiceTake name _ _) = name

takeAudio :: VoiceTake -> AudioClip
takeAudio (VoiceTake _ clip _) = clip

takeMarkers :: VoiceTake -> [VoiceMarker]
takeMarkers (VoiceTake _ _ markers) = markers

-- | Allow markers from the start through the end of the clip. Markers with
-- the same time preserve their original order.
mkVoiceTake :: String -> AudioClip -> [VoiceMarker] -> Either VoiceError VoiceTake
mkVoiceTake name clip markers = do
  unless (hasName name) (Left BlankTakeName)
  forM_ markers $ \marker -> do
    let time = markerTime marker
        validValue = case marker of
          Mouth _ openness -> openness >= 0 && openness <= 1
          Gesture _ label -> hasName label
    unless (time >= 0 && time <= audioDuration clip && validValue) (Left (InvalidMarker marker))
  pure (VoiceTake name clip (sortOn markerTime markers))

-- | Derive mouth timing from RMS amplitude in consecutive windows. A window's
-- midpoint has openness @min 1 (2 * rms)@, using samples from all channels.
-- Initial and terminal markers close the mouth.
envelopeMarkers :: Double -> AudioClip -> Either VoiceError [VoiceMarker]
envelopeMarkers window clip@(AudioClip hz layout frames samples) = do
  unless (positiveFinite window) (Left (InvalidEnvelopeWindow window))
  pure (Mouth 0 0 : windowsFrom 0)
  where
    rate = fromIntegral hz
    channels = channelCount layout
    width = max 1 (round (min (fromIntegral frames) (window * rate)))
    windowsFrom !start
      | start == frames = [Mouth (audioDuration clip) 0]
      | otherwise =
          let end = min frames (start + width)
              center = fromIntegral (start + end) / (2 * rate)
              meanSquare = squares (start * channels) (end * channels) 0
                / fromIntegral ((end - start) * channels)
          in Mouth center (min 1 (2 * sqrt meanSquare)) : windowsFrom end
    squares !index !end !total
      | index == end = total
      | otherwise =
          let sample = samples Array.! index
          in squares (index + 1) end (total + sample * sample)

-- | Emit a named gesture each time an envelope rises through the requested
-- openness threshold. The threshold is in (0, 1].
envelopeGestures :: Double -> Double -> String -> AudioClip -> Either VoiceError [VoiceMarker]
envelopeGestures window threshold label clip = do
  unless (threshold > 0 && threshold <= 1) (Left (InvalidEnvelopeThreshold threshold))
  unless (hasName label) (Left BlankGestureName)
  rises False <$> envelopeMarkers window clip
  where
    rises _ [] = []
    rises wasOpen (Mouth time openness : rest)
      | isOpen && not wasOpen = Gesture time label : rises isOpen rest
      | otherwise = rises isOpen rest
      where isOpen = openness >= threshold
    rises wasOpen (Gesture _ _ : rest) = rises wasOpen rest

newtype VoiceBank = VoiceBank (Map.Map VoiceKey (NonEmpty VoiceTake))
  deriving (Eq, Show)

-- | Collect takes in authoring order for each key. Take names must be unique
-- within a key. A name may be reused for a different key.
mkVoiceBank :: [(VoiceKey, VoiceTake)] -> Either VoiceError VoiceBank
mkVoiceBank entries = VoiceBank . Map.map NonEmpty.reverse <$> foldM addTake Map.empty entries
  where
    addTake bank (key, take') = do
      unless (all hasName (keyFields key)) (Left (BlankKeyField key))
      case Map.lookup key bank of
        Just takes | any ((== takeName take') . takeName) takes -> Left (DuplicateTake key (takeName take'))
        _ -> Right (Map.insertWith (<>) key (take' :| []) bank)

-- | Round-robin uses a seed-dependent starting point for each key. With
-- cooldown, ineligible takes are skipped until they have recovered.
data SelectionStrategy = RoundRobin | Cooldown !Double deriving (Eq, Show)

data History = History !Int !Double !(Map.Map String Double) deriving (Eq, Show)

-- | The cursor and last-play times for each key. Keep the returned value
-- between selections to preserve variation and cooldown.
data VoiceState = VoiceState !Word64 !(Map.Map VoiceKey History) deriving (Eq, Show)

initialVoiceState :: Word64 -> VoiceState
initialVoiceState seed = VoiceState seed Map.empty

-- | Select one take at a nonnegative scene time. Times must be nondecreasing
-- within each key. A failed request leaves the caller's state available for
-- retry. The seed, bank, strategy, and sequence of requests determine the result.
selectTake :: SelectionStrategy -> VoiceKey -> Double -> VoiceBank -> VoiceState
  -> Either VoiceError (VoiceTake, VoiceState)
selectTake strategy key now (VoiceBank bank) (VoiceState seed histories) = do
  unless (nonnegativeFinite now) (Left (InvalidSelectionTime now))
  gap <- case strategy of
    RoundRobin -> Right 0
    Cooldown seconds -> seconds <$ unless (nonnegativeFinite seconds) (Left (InvalidCooldown seconds))
  takes <- maybe (Left (MissingVoiceKey key)) Right (Map.lookup key bank)
  let count = NonEmpty.length takes
      initial = History (seededOffset seed key count) 0 Map.empty
      History cursor latest played = Map.findWithDefault initial key histories
  when (now < latest) (Left (SelectionTimeWentBack key latest now))
  let (before, after) = splitAt (cursor `rem` count) (zip [0..] (NonEmpty.toList takes))
      ready (_, take') = case Map.lookup (takeName take') played of
        Just lastTime -> gap == 0 || (now > lastTime && now >= lastTime + gap)
        Nothing -> True
  case find ready (after ++ before) of
    Nothing -> Left (TakesCoolingDown key)
    Just (index, take') ->
      let updated = History ((index + 1) `rem` count) now (Map.insert (takeName take') now played)
      in Right (take', VoiceState seed (Map.insert key updated histories))

keyFields :: VoiceKey -> [String]
keyFields (VoiceKey speaker cue persona intention) = [speaker, cue, persona, intention]

seededOffset :: Word64 -> VoiceKey -> Int -> Int
seededOffset seed key count = fromIntegral ((seed + keyHash) `rem` fromIntegral count)
  where
    keyHash = List.foldl' fieldHash 14695981039346656037 (keyFields key)
    fieldHash previous field = mixWord (List.foldl' mixChar previous field) 0x110000
    mixChar value character = mixWord value (fromIntegral (ord character))
    mixWord value next = (value `xor` next) * 1099511628211

-- | Linear gain, pitch ratio, and fade lengths in playback seconds. Pitch 2
-- plays one octave up at twice the speed. Overlapping fades multiply.
data VoicePlayback = VoicePlayback
  { playbackGain :: !Double
  , playbackPitch :: !Double
  , fadeInSeconds :: !Double
  , fadeOutSeconds :: !Double
  } deriving (Eq, Show)

defaultPlayback :: VoicePlayback
defaultPlayback = VoicePlayback 1 1 0 0

data VoicePlacement = VoicePlacement !Double !Double !VoicePlayback !VoiceTake
  deriving (Eq, Show)

placementStart :: VoicePlacement -> Double
placementStart (VoicePlacement start _ _ _) = start

placementEnd :: VoicePlacement -> Double
placementEnd (VoicePlacement start duration _ _) = start + duration

placementPlayback :: VoicePlacement -> VoicePlayback
placementPlayback (VoicePlacement _ _ playback _) = playback

placementTake :: VoicePlacement -> VoiceTake
placementTake (VoicePlacement _ _ _ take') = take'

-- | Schedule a take at an absolute scene time. Playback parameters and the
-- resulting time range are checked before placement.
placeVoice :: Double -> VoicePlayback -> VoiceTake -> Either VoiceError VoicePlacement
placeVoice start playback take' = do
  unless (nonnegativeFinite start) (Left (InvalidVoiceStart start))
  unless (nonnegativeFinite (playbackGain playback)) (Left (InvalidVoiceGain (playbackGain playback)))
  unless (positiveFinite (playbackPitch playback)) (Left (InvalidVoicePitch (playbackPitch playback)))
  unless (nonnegativeFinite (fadeInSeconds playback)) (Left (InvalidFadeIn (fadeInSeconds playback)))
  unless (nonnegativeFinite (fadeOutSeconds playback)) (Left (InvalidFadeOut (fadeOutSeconds playback)))
  let duration = audioDuration (takeAudio take') / playbackPitch playback
      end = start + duration
  unless (positiveFinite end && end > start) (Left UnrepresentableVoiceEnd)
  pure (VoicePlacement start duration playback take')

-- | Start a take after the preceding placement ends plus a nonnegative gap.
placeAfter :: VoicePlacement -> Double -> VoicePlayback -> VoiceTake -> Either VoiceError VoicePlacement
placeAfter previous gap playback take' = do
  unless (nonnegativeFinite gap) (Left (InvalidVoiceGap gap))
  placeVoice (placementEnd previous + gap) playback take'

-- | Convert source marker times to absolute scene time using playback pitch.
placementMarkers :: VoicePlacement -> [VoiceMarker]
placementMarkers (VoicePlacement start _ playback take') = map move (takeMarkers take')
  where
    at time = start + time / playbackPitch playback
    move (Mouth time openness) = Mouth (at time) openness
    move (Gesture time label) = Gesture (at time) label

data RenderTrack = RenderTrack !Int !Int !VoicePlayback !AudioClip

-- | Mix placements into one clip, starting at scene time zero. Clip starts are
-- rounded to the nearest output frame. The mixer uses linear interpolation,
-- duplicates mono into stereo, and averages stereo into mono. Gain and fades
-- apply per take. The completed mix clips at full scale.
renderAudition :: Int -> ChannelLayout -> [VoicePlacement] -> Either VoiceError AudioClip
renderAudition _ _ [] = Left EmptyAudition
renderAudition rate layout placements = do
  first VoiceAudioError (checkSampleRate rate)
  tracks <- traverse prepare placements
  let frames = List.foldl' (\lastEnd (RenderTrack start length' _ _) -> max lastEnd (start + length')) 0 tracks
  count <- first VoiceAudioError (checkAudioSize layout (toInteger frames))
  pure (AudioClip rate layout frames (mixTracks rate layout count tracks))
  where
    prepare (VoicePlacement start _ playback take') = do
      let clip = takeAudio take'
          startAtRate = start * fromIntegral rate
          lengthAtRate = fromIntegral (audioFrames clip) * fromIntegral rate
            / fromIntegral (audioSampleRate clip) / playbackPitch playback
      when (isInfinite startAtRate || isInfinite lengthAtRate) (Left (VoiceAudioError AudioTooLong))
      let startFrame = round startAtRate :: Integer
          frameCount = max 1 (ceiling lengthAtRate) :: Integer
      _ <- first VoiceAudioError (checkAudioSize layout (startFrame + frameCount))
      pure (RenderTrack (fromInteger startFrame) (fromInteger frameCount) playback clip)

mixTracks :: Int -> ChannelLayout -> Int -> [RenderTrack] -> Array.UArray Int Double
mixTracks rate layout count tracks = runSTUArray $ do
  output <- newArray (0, count - 1) 0
  forM_ tracks $ \(RenderTrack start frames playback (AudioClip inputRate inputLayout inputFrames samples)) -> do
    let source = case (inputLayout, layout) of
          (Mono, _) -> \frame _ -> samples Array.! frame
          (Stereo, Mono) -> \frame _ -> (samples Array.! (2 * frame) + samples Array.! (2 * frame + 1)) * 0.5
          (Stereo, Stereo) -> \frame channel -> samples Array.! (2 * frame + channel)
        sourceStep = fromIntegral inputRate / fromIntegral rate * playbackPitch playback
        trackGain = playbackGain playback / gainScale
        loop !offset
          | offset == frames = pure ()
          | otherwise = do
              let position
                    | offset == 0 = 0
                    | otherwise = min (fromIntegral (inputFrames - 1)) (fromIntegral offset * sourceStep)
                  before = floor position
                  after = min (inputFrames - 1) (before + 1)
                  fraction = position - fromIntegral before
                  attack = fade (fadeInSeconds playback) offset
                  release = fade (fadeOutSeconds playback) (frames - offset - 1)
                  amplitude = trackGain * attack * release
              forM_ [0 .. outputChannels - 1] $ \channel -> do
                let firstSample = source before channel
                    lastSample = source after channel
                    sample = firstSample * (1 - fraction) + lastSample * fraction
                    index = (start + offset) * outputChannels + channel
                old <- readArray output index
                writeArray output index (old + sample * amplitude)
              loop (offset + 1)
    loop 0
  let finish !index
        | index == count = pure ()
        | otherwise = do
            sample <- readArray output index
            writeArray output index (max (-1) (min 1 (sample * gainScale)))
            finish (index + 1)
  finish 0
  pure output
  where
    outputChannels = channelCount layout
    -- Keep the intermediate sum finite even for overlapping takes with very
    -- large gains. Restore the scale once, before saturation.
    gainScale = List.foldl' (\peak (RenderTrack _ _ playback _) -> max peak (playbackGain playback)) 1 tracks
    fade duration frame
      | duration == 0 = 1
      | otherwise = min 1 (fromIntegral frame / fromIntegral rate / duration)

hasName :: String -> Bool
hasName = any (not . isSpace)

nonnegativeFinite :: Double -> Bool
nonnegativeFinite value = value >= 0 && not (isInfinite value)

positiveFinite :: Double -> Bool
positiveFinite value = value > 0 && not (isInfinite value)
