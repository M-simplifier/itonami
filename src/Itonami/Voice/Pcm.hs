module Itonami.Voice.Pcm
  ( AudioClip(..)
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
  , decodeWavDetails
  , encodeWav
  , encodeWavWith
  , channelCount
  , pcmBits
  , checkSampleRate
  , checkAudioSize
  ) where

import Control.Monad (unless, when)
import Data.Array.ST (newArray_, runSTUArray, writeArray)
import qualified Data.Array.Unboxed as Array
import Data.Bits ((.|.), shiftL, shiftR, testBit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Int (Int16, Int32, Int64)
import qualified Data.List as List
import Data.Word (Word16, Word32)

-- | Samples in a stereo frame are stored left, then right.
data ChannelLayout = Mono | Stereo deriving (Eq, Show)

-- | Integer PCM container widths. PCM8 WAV stores unsigned samples.
data PcmDepth = Pcm8 | Pcm16 | Pcm24 | Pcm32 deriving (Eq, Show)

-- | Errors from constructing a clip or reading a WAV container.
data PcmError
  = InvalidSampleRate !Int
  | EmptyAudio
  | AudioTooLong
  | IncompleteFrame !ChannelLayout
  | InvalidSample !Int  -- ^ Zero-based interleaved sample index.
  | InvalidWav !String
  | UnsupportedWav !String
  deriving (Eq, Show)

-- | A nonempty, normalized, interleaved audio buffer at a fixed sample rate.
data AudioClip = AudioClip !Int !ChannelLayout !Int !(Array.UArray Int Double)
  deriving (Eq)

instance Show AudioClip where
  showsPrec precedence clip = showParen (precedence > 10) $
    showString "AudioClip " . shows (audioSampleRate clip) . showChar ' ' .
    shows (audioChannels clip) . showChar ' ' . shows (audioFrames clip)

channelCount :: ChannelLayout -> Int
channelCount Mono = 1
channelCount Stereo = 2

pcmBits :: PcmDepth -> Int
pcmBits Pcm8 = 8
pcmBits Pcm16 = 16
pcmBits Pcm24 = 24
pcmBits Pcm32 = 32

-- | Frame rate in Hz.
audioSampleRate :: AudioClip -> Int
audioSampleRate (AudioClip sampleRate _ _ _) = sampleRate

audioChannels :: AudioClip -> ChannelLayout
audioChannels (AudioClip _ layout _ _) = layout

audioFrames :: AudioClip -> Int
audioFrames (AudioClip _ _ frames _) = frames

-- | The number of frames divided by the sample rate, in seconds.
audioDuration :: AudioClip -> Double
audioDuration clip = fromIntegral (audioFrames clip) / fromIntegral (audioSampleRate clip)

-- | Read the interleaved samples in the range [-1, 1].
audioSamples :: AudioClip -> [Double]
audioSamples (AudioClip _ _ _ samples) = Array.elems samples

-- | Maximum absolute sample amplitude relative to digital full scale.
audioPeak :: AudioClip -> Double
audioPeak = List.foldl' (\peak sample -> max peak (abs sample)) 0 . audioSamples

maxSampleCount :: Int
maxSampleCount = 16000000

checkSampleRate :: Int -> Either PcmError ()
checkSampleRate sampleRate = when (sampleRate < 1 || sampleRate > 384000) $
  Left (InvalidSampleRate sampleRate)

checkAudioSize :: ChannelLayout -> Integer -> Either PcmError Int
checkAudioSize layout frames
  | frames <= 0 = Left EmptyAudio
  | sampleCount > toInteger maxSampleCount = Left AudioTooLong
  | otherwise = Right (fromInteger sampleCount)
  where
    sampleCount = frames * toInteger (channelCount layout)

-- | Construct a clip from whole frames of finite samples in the range [-1, 1].
-- Sample rates from 1 to 384000 Hz and up to 16 million interleaved samples are
-- supported. Use 'decodeWav' for existing PCM data.
mkAudioClip :: Int -> ChannelLayout -> [Double] -> Either PcmError AudioClip
mkAudioClip sampleRate layout samples = do
  checkSampleRate sampleRate
  count <- checkSamples 0 samples
  let (frames, remainder) = count `quotRem` channelCount layout
  unless (remainder == 0) (Left (IncompleteFrame layout))
  AudioClip sampleRate layout frames (Array.listArray (0, count - 1) samples)
    <$ checkAudioSize layout (toInteger frames)
  where
    checkSamples !index [] = Right index
    checkSamples !index (sample:rest)
      | index >= maxSampleCount = Left AudioTooLong
      | not (sample >= -1 && sample <= 1) = Left (InvalidSample index)
      | otherwise = checkSamples (index + 1) rest

data Format = Format !Int !ChannelLayout !PcmDepth !Int

-- | Read one little-endian RIFF/WAVE with mono or stereo integer PCM. Unknown
-- chunks are skipped, including their required padding. Files with incomplete
-- frames or conflicting header sizes are rejected.
decodeWav :: BS.ByteString -> Either PcmError AudioClip
decodeWav = fmap snd . decodeWavDetails

decodeWavDetails :: BS.ByteString -> Either PcmError (PcmDepth, AudioClip)
decodeWavDetails wave = do
  unless (BS.length wave >= 12 && tagAt wave 0 "RIFF" && tagAt wave 8 "WAVE") $
    Left (InvalidWav "expected a little-endian RIFF/WAVE header")
  unless (toInteger (le32 wave 4) + 8 == toInteger (BS.length wave)) $
    Left (InvalidWav "RIFF size does not match file length")
  (Format rate layout depth alignment, bytes) <- scanChunks wave 12 Nothing Nothing
  let (frames, remainder) = BS.length bytes `quotRem` alignment
  unless (remainder == 0) (Left (IncompleteFrame layout))
  count <- checkAudioSize layout (toInteger frames)
  pure (depth, AudioClip rate layout frames (decodeSamples depth count bytes))

scanChunks :: BS.ByteString -> Int -> Maybe Format -> Maybe BS.ByteString
  -> Either PcmError (Format, BS.ByteString)
scanChunks wave !offset format samples
  | offset == BS.length wave = do
      pcm <- maybe (Left (InvalidWav "missing fmt chunk")) Right format
      bytes <- maybe (Left (InvalidWav "missing data chunk")) Right samples
      pure (pcm, bytes)
  | BS.length wave - offset < 8 = Left (InvalidWav "truncated chunk header")
  | paddedSize > toInteger (BS.length wave - payloadStart) =
      Left (InvalidWav "chunk crosses RIFF boundary or is missing padding")
  | tagAt wave offset "fmt " = case format of
      Just _ -> Left (InvalidWav "multiple fmt chunks")
      Nothing -> do
        parsed <- parseFormat payload
        scanChunks wave nextOffset (Just parsed) samples
  | tagAt wave offset "data" = case samples of
      Just _ -> Left (InvalidWav "multiple data chunks")
      Nothing -> scanChunks wave nextOffset format (Just payload)
  | otherwise = scanChunks wave nextOffset format samples
  where
    size = toInteger (le32 wave (offset + 4))
    paddedSize = size + size `rem` 2
    payloadStart = offset + 8
    payload = BS.take (fromInteger size) (BS.drop payloadStart wave)
    nextOffset = payloadStart + fromInteger paddedSize

parseFormat :: BS.ByteString -> Either PcmError Format
parseFormat bytes = do
  unless (BS.length bytes >= 16) (Left (InvalidWav "short fmt chunk"))
  when (BS.length bytes > 16) $ do
    unless (BS.length bytes >= 18) (Left (InvalidWav "missing fmt extension length"))
    unless (18 + fromIntegral (le16 bytes 16) <= BS.length bytes) $
      Left (InvalidWav "fmt extension crosses chunk boundary")
  case le16 bytes 0 of
    1 -> pure ()
    0xfffe -> validateExtensible bytes
    _ -> Left (UnsupportedWav "expected integer PCM")
  layout <- case le16 bytes 2 of
    1 -> Right Mono
    2 -> Right Stereo
    _ -> Left (UnsupportedWav "expected mono or stereo")
  let rate = toInteger (le32 bytes 4)
  when (rate > toInteger (maxBound :: Int)) (Left (InvalidWav "sample rate does not fit Int"))
  checkSampleRate (fromInteger rate)
  depth <- case le16 bytes 14 of
    8 -> Right Pcm8
    16 -> Right Pcm16
    24 -> Right Pcm24
    32 -> Right Pcm32
    _ -> Left (UnsupportedWav "expected 8-, 16-, 24-, or 32-bit PCM")
  let alignment = channelCount layout * (pcmBits depth `quot` 8)
  unless (le16 bytes 12 == fromIntegral alignment) (Left (InvalidWav "incorrect block alignment"))
  unless (toInteger (le32 bytes 8) == rate * toInteger alignment) $
    Left (InvalidWav "incorrect byte rate")
  pure (Format (fromInteger rate) layout depth alignment)

validateExtensible :: BS.ByteString -> Either PcmError ()
validateExtensible bytes = do
  unless (BS.length bytes >= 40 && le16 bytes 16 >= 22) $
    Left (InvalidWav "short extensible PCM format")
  let pcmGuid = BS.pack [1, 0, 0, 0, 0, 0, 16, 0, 128, 0, 0, 170, 0, 56, 155, 113]
  unless (BS.take 16 (BS.drop 24 bytes) == pcmGuid) (Left (UnsupportedWav "expected extensible integer PCM"))
  let validBits = le16 bytes 18
  unless (validBits > 0 && validBits <= le16 bytes 14) $
    Left (InvalidWav "invalid PCM valid-bit count")

tagAt :: BS.ByteString -> Int -> String -> Bool
tagAt bytes offset name = BS.take 4 (BS.drop offset bytes) == Char8.pack name

le16 :: BS.ByteString -> Int -> Word16
le16 bytes offset = fromIntegral (BS.index bytes offset)
  .|. (fromIntegral (BS.index bytes (offset + 1)) `shiftL` 8)

le24 :: BS.ByteString -> Int -> Word32
le24 bytes offset = fromIntegral (le16 bytes offset)
  .|. (fromIntegral (BS.index bytes (offset + 2)) `shiftL` 16)

le32 :: BS.ByteString -> Int -> Word32
le32 bytes offset = le24 bytes offset
  .|. (fromIntegral (BS.index bytes (offset + 3)) `shiftL` 24)

decodeSamples :: PcmDepth -> Int -> BS.ByteString -> Array.UArray Int Double
decodeSamples depth count bytes = runSTUArray $ do
  samples <- newArray_ (0, count - 1)
  let loop !index
        | index == count = pure ()
        | otherwise = do
            writeArray samples index (readSample index)
            loop (index + 1)
  loop 0
  pure samples
  where
    -- Frame alignment and chunk bounds have already been checked.
    readSample = case depth of
      Pcm8 -> \index -> (fromIntegral (BS.index bytes index) - 128) / 128
      Pcm16 -> \index -> fromIntegral (fromIntegral (le16 bytes (index * 2)) :: Int16) / 32768
      Pcm24 -> \index ->
        let raw = fromIntegral (le24 bytes (index * 3)) :: Int32
            signed = if testBit raw 23 then raw - 16777216 else raw
        in fromIntegral signed / 8388608
      Pcm32 -> \index -> fromIntegral (fromIntegral (le32 bytes (index * 4)) :: Int32) / 2147483648

-- | Export a standard 16-bit integer PCM WAV.
encodeWav :: AudioClip -> BS.ByteString
encodeWav = encodeWavWith Pcm16

-- | Export to the requested integer PCM width. Samples round to the nearest
-- integer, with ties to even. Positive full scale is clamped to the largest
-- positive sample for that width.
encodeWavWith :: PcmDepth -> AudioClip -> BS.ByteString
encodeWavWith depth clip = Lazy.toStrict (Builder.toLazyByteString wav)
  where
    layout = audioChannels clip
    rate = audioSampleRate clip
    alignment = channelCount layout * (pcmBits depth `quot` 8)
    byteCount = audioFrames clip * alignment
    padding = byteCount `rem` 2
    wav = Builder.string8 "RIFF" <> Builder.word32LE (fromIntegral (36 + byteCount + padding))
      <> Builder.string8 "WAVEfmt " <> Builder.word32LE 16
      <> Builder.word16LE 1 <> Builder.word16LE (fromIntegral (channelCount layout))
      <> Builder.word32LE (fromIntegral rate) <> Builder.word32LE (fromIntegral (rate * alignment))
      <> Builder.word16LE (fromIntegral alignment) <> Builder.word16LE (fromIntegral (pcmBits depth))
      <> Builder.string8 "data" <> Builder.word32LE (fromIntegral byteCount)
      <> foldMap (encodeSample depth) (audioSamples clip)
      <> if padding == 0 then mempty else Builder.word8 0

encodeSample :: PcmDepth -> Double -> Builder.Builder
encodeSample depth sample = case depth of
  Pcm8 -> Builder.word8 (fromIntegral (quantize 128 + 128))
  Pcm16 -> Builder.int16LE (fromIntegral (quantize 32768))
  Pcm24 ->
    let packed = quantize 8388608
    in Builder.word16LE (fromIntegral packed) <> Builder.word8 (fromIntegral (packed `shiftR` 16))
  Pcm32 -> Builder.int32LE (fromIntegral (quantize 2147483648))
  where
    quantize :: Int64 -> Int64
    quantize scale = min (scale - 1) (round (sample * fromIntegral scale))
