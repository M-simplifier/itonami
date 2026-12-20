-- | Two original, wordless voices calling across the water. Run with
-- @runghc -XGHC2021 -isrc examples/Voice.hs [output-directory]@.
module Main (main) where

import Control.Monad (forM_)
import Data.Bifunctor (first)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.List as List
import Data.Word (Word32)
import Itonami.Voice
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))

main :: IO ()
main = do
  args <- getArgs
  destination <- case args of
    [] -> pure "voice-preview"
    [directory] -> pure directory
    _ -> die "Usage: runghc -XGHC2021 -isrc examples/Voice.hs [output-directory]"
  (call, answer, audition) <- either (die . show) pure scene
  createDirectoryIfMissing True destination
  forM_ [("lookout-call.wav", takeAudio (placementTake call)),
         ("ferry-answer.wav", takeAudio (placementTake answer)),
         ("across-the-water.wav", audition)] $ \(file, clip) -> do
    let path = destination </> file
    BS.writeFile path (encodeWav clip)
    putStrLn path
  forM_ [("Lookout", call), ("Ferry", answer)] $ \(speaker, placement) ->
    forM_ [ (seconds, name) | Gesture seconds name <- placementMarkers placement ] $ \(seconds, name) ->
      putStrLn (speaker ++ " gestures at " ++ show seconds ++ " s: " ++ name)

scene :: Either VoiceError (VoicePlacement, VoicePlacement, AudioClip)
scene = do
  let lookout = VoiceKey "lookout" "call" "lively" "ask-if-nearby"
      ferry = VoiceKey "ferry" "reply" "easygoing" "coming-over"
  callA <- makeTake "upward-call" 117 0 (Gesture 0.14 "lean forward") callPhrase
  callB <- makeTake "shorter-call" 994 (-14) (Gesture 0.10 "tilt head") callPhrase
  answerA <- makeTake "warm-answer" 527 0 (Gesture 0.18 "lift hand") answerPhrase
  answerB <- makeTake "soft-answer" 660 (-9) (Gesture 0.23 "lift hand") answerPhrase
  bank <- mkVoiceBank [(lookout, callA), (lookout, callB), (ferry, answerA), (ferry, answerB)]
  let callTime = 0.06
      pause = 0.26
      callSound = defaultPlayback {playbackGain = 0.88, fadeInSeconds = 0.010, fadeOutSeconds = 0.03}
      answerSound = defaultPlayback {playbackGain = 0.94, playbackPitch = 0.96, fadeOutSeconds = 0.03}
  (callTake, state) <- selectTake RoundRobin lookout callTime bank (initialVoiceState 2026)
  call <- placeVoice callTime callSound callTake
  (answerTake, _) <- selectTake (Cooldown 1.5) ferry (placementEnd call + pause) bank state
  answer <- placeAfter call pause answerSound answerTake
  -- Two quiet reflections let the listener hear where one call ends and the
  -- other begins without obscuring the dry performances.
  let reflection = defaultPlayback {playbackGain = 0.11, fadeInSeconds = 0.04, fadeOutSeconds = 0.14}
  callEcho <- placeVoice (placementStart call + 0.077) reflection callTake
  answerEcho <- placeVoice (placementStart answer + 0.094) reflection answerTake
  audition <- renderAudition sampleRate Mono [call, callEcho, answer, answerEcho]
  pure (call, answer, audition)

makeTake :: String -> Word32 -> Double -> VoiceMarker -> [(Syllable, Double)] -> Either VoiceError VoiceTake
makeTake name seed shift gesture phrase = do
  let samples = concat
        [ voicedSyllable (seed + index) shift syllable ++ replicate (frameCount gap) 0
        | (index, (syllable, gap)) <- zip [0..] phrase
        ]
  source <- first VoiceAudioError (mkAudioClip sampleRate Mono samples)
  imported <- first VoiceAudioError (decodeWav (encodeWav source))
  mouth <- envelopeMarkers 0.025 imported
  mkVoiceTake name imported (gesture : mouth)

data Vowel = Vowel !Double !Double

data Syllable = Syllable
  { syllableSeconds :: !Double
  , startPitch :: !Double
  , turnPitch :: !Double
  , endPitch :: !Double
  , startVowel :: !Vowel
  , endVowel :: !Vowel
  , breath :: !Double
  }

callPhrase :: [(Syllable, Double)]
callPhrase =
  [ (Syllable 0.196 286 332 314 (Vowel 485 1320) (Vowel 325 1020) 0.072, 0.053)
  , (Syllable 0.291 317 431 406 (Vowel 420 1460) (Vowel 310 2060) 0.080, 0.068)
  ]

answerPhrase :: [(Syllable, Double)]
answerPhrase =
  [ (Syllable 0.176 144 169 152 (Vowel 318 930) (Vowel 365 1150) 0.050, 0.037)
  , (Syllable 0.323 165 182 123 (Vowel 478 1360) (Vowel 312 940) 0.062, 0.104)
  ]

sampleRate :: Int
sampleRate = 24000

frameCount :: Double -> Int
frameCount seconds = round (seconds * fromIntegral sampleRate)

voicedSyllable :: Word32 -> Double -> Syllable -> [Double]
voicedSyllable seed transpose syllable = List.zipWith4 voiced fractions frequencies phases breathSignal
  where
    frames = frameCount (syllableSeconds syllable)
    fractions = [fromIntegral index / fromIntegral (frames - 1) | index <- [0 .. frames - 1]]
    frequencies = map pitchAt fractions
    phases = List.scanl' (\phase hz -> phase + 2 * pi * hz / fromIntegral sampleRate) 0.17 frequencies
    noise = map whiteNoise (iterate (\word -> 1664525 * word + 1013904223) seed)
    breathSignal = List.scanl' (\filtered sample -> filtered + 0.31 * (sample - filtered)) 0
      (zipWith (-) noise (drop 1 noise))

    pitchAt amount = transpose + contour + vibrato
      where
        turnTime = 0.52
        contour
          | amount < turnTime = glide (startPitch syllable) (turnPitch syllable) (amount / turnTime)
          | otherwise = glide (turnPitch syllable) (endPitch syllable) ((amount - turnTime) / (1 - turnTime))
        vibrato = 3.5 * sin (2 * pi * 5.3 * syllableSeconds syllable * amount) * sin (pi * amount)

    voiced amount hz phase air = 0.71 * envelope * (0.84 * tanh body + aspiration * air)
      where
        Vowel fromFirst fromSecond = startVowel syllable
        Vowel toFirst toSecond = endVowel syllable
        firstFormant = glide fromFirst toFirst amount
        secondFormant = glide fromSecond toSecond amount
        body = 0.47 * sin phase + sum
          [ (0.58 * resonance frequency firstFormant 176
             + 0.30 * resonance frequency secondFormant 274
             + 0.09 * resonance frequency 2670 420)
            * sin (harmonic * phase + 0.16 * harmonic) / sqrt harmonic
          | harmonic <- [1 .. 18]
          , let frequency = harmonic * hz
          ]
        envelope = smooth (amount / 0.14) * smooth ((1 - amount) / 0.24)
          * (0.82 + 0.18 * sin (pi * amount))
        aspiration = breath syllable * (0.35 + 0.65 * cos (pi * amount) ^ (2 :: Int))

glide :: Double -> Double -> Double -> Double
glide start end amount = start + (end - start) * smooth amount

smooth :: Double -> Double
smooth amount = bounded * bounded * (3 - 2 * bounded)
  where bounded = max 0 (min 1 amount)

resonance :: Double -> Double -> Double -> Double
resonance hz center width = exp (-0.5 * ((hz - center) / width) ^ (2 :: Int))

whiteNoise :: Word32 -> Double
whiteNoise word = fromIntegral (word `shiftR` 16) / 32768 - 1
