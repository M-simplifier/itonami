-- GLB framing and glTF buffer/accessor bounds checks.
module Itonami.Asset.Binary
  ( BufferSource(..)
  , Accessors
  , Shape(..)
  , Encoding(..)
  , AccessorUse(..)
  , decodeGLB
  , decodeAccessors
  , validateAccessor
  , floatingRows
  , unsignedRows
  ) where

import Control.Monad (when)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import Itonami.Asset.Schema
import Itonami.Json (J)

data BufferSource = Embedded (Maybe BS.ByteString) | Provided [BS.ByteString]

-- | JSON chunk and optional BIN chunk, still including their padding.
decodeGLB :: BS.ByteString -> Parsed (BS.ByteString, Maybe BS.ByteString)
decodeGLB bytes = do
  magic <- headerWord bytes 0
  version <- headerWord bytes 4
  size <- headerWord bytes 8
  requireGLB (magic == 0x46546C67) "Expected glTF magic."
  requireGLB (version == 2) "Expected GLB version 2."
  requireGLB (toInteger size == toInteger (BS.length bytes)) "Header length differs from the input length."
  (tag, json, rest) <- chunk (BS.drop 12 bytes)
  requireGLB (tag == jsonTag) "The first chunk must contain JSON."
  case BS.null rest of
    True -> pure (json, Nothing)
    False -> do
      (nextTag, payload, next) <- chunk rest
      if nextTag == binTag
        then tailChunks next >> pure (json, Just payload)
        else tailChunks rest >> pure (json, Nothing)
  where
    jsonTag = 0x4E4F534A
    binTag = 0x004E4942
    tailChunks remaining
      | BS.null remaining = Right ()
      | otherwise = do
          (tag, _, next) <- chunk remaining
          requireGLB (tag /= jsonTag && tag /= binTag) "Duplicate or out-of-order JSON/BIN chunk."
          tailChunks next

chunk :: BS.ByteString -> Parsed (Word32, BS.ByteString, BS.ByteString)
chunk bytes = do
  size <- headerWord bytes 0
  tag <- headerWord bytes 4
  requireGLB (size `mod` 4 == 0) "Chunks must be padded to four bytes."
  let rest = BS.drop 8 bytes
  requireGLB (toInteger size <= toInteger (BS.length rest)) "Chunk length exceeds the input."
  let (payload, tailBytes) = BS.splitAt (fromIntegral size) rest
  pure (tag, payload, tailBytes)

headerWord :: BS.ByteString -> Int -> Parsed Word32
headerWord bytes offset = maybe (Left (InvalidGLB "Truncated header.")) Right (readWordLE 4 bytes offset)

requireGLB :: Bool -> String -> Parsed ()
requireGLB accepted reason = when (not accepted) (Left (InvalidGLB reason))

data View = View
  { viewBytes :: !BS.ByteString
  , viewOffset :: !Int
  , viewStride :: !(Maybe Int)
  , viewTarget :: !(Maybe Int)
  }

data Shape = Scalar | V2 | V3 | V4 | M4
  deriving (Eq, Show)

data Encoding
  = F32 | U8 | U16 | U32 | UNorm8 | UNorm16 | SNorm8 | SNorm16 | S8 | S16
  deriving (Eq, Show)

data AccessorUse = VertexAttribute | TriangleIndices | OtherValues
  deriving (Eq)

data Accessor = Accessor
  { accessorView :: !View
  , accessorOffset :: !Int
  , accessorStride :: !Int
  , accessorCount :: !Int
  , accessorShape :: !Shape
  , accessorEncoding :: !Encoding
  }

type Accessors = IM.IntMap Accessor

decodeAccessors :: BufferSource -> Object -> Parsed Accessors
decodeAccessors source document = do
  declarations <- items "buffers" bufferDeclaration document
  buffers <- table <$> resolveBuffers source declarations
  views <- table <$> items "bufferViews" (parseView buffers) document
  table <$> items "accessors" (parseAccessor views) document
  where
    bufferDeclaration item = do
      fields <- object item
      size <- required "byteLength" natural fields
      check (size > 0) "A buffer must contain bytes."
      uri <- optional "uri" string fields
      pure (size, uri)

resolveBuffers :: BufferSource -> [(Int, Maybe String)] -> Parsed [BS.ByteString]
resolveBuffers (Embedded bin) declarations = case (bin, declarations) of
  (Nothing, []) -> Right []
  (Just bytes, [(size, Nothing)]) -> do
    let padding = BS.length bytes - size
    check (padding >= 0 && padding <= 3) "BIN chunk length differs from buffers[0].byteLength by more than padding."
    check (BS.all (== 0) (BS.drop size bytes)) "BIN chunk must be padded with zero bytes."
    pure [BS.take size bytes]
  _ | any (isJust . snd) declarations ->
        unsupported "GLB supports a single embedded buffer. Use loadGLTF to supply resource bytes."
    | otherwise -> invalid "Expected exactly one buffer declaration for a BIN chunk."
resolveBuffers (Provided bytes) declarations = do
  check (length bytes == length declarations) "Provide one byte string per buffer declaration."
  traverse supplied (zip declarations bytes)
  where
    supplied ((_, Nothing), _) = invalid "A .gltf buffer requires a uri."
    supplied ((size, Just _), bytesForBuffer) = do
      check (BS.length bytesForBuffer == size) "A supplied buffer length differs from its declared byteLength."
      pure bytesForBuffer

parseView :: IM.IntMap BS.ByteString -> J -> Parsed View
parseView buffers value = do
  fields <- object value
  buffer <- required "buffer" natural fields >>= entry "buffer" buffers
  offset <- withDefault 0 "byteOffset" natural fields
  size <- required "byteLength" natural fields
  stride <- optional "byteStride" natural fields
  target <- optional "target" natural fields
  check (size > 0 && toInteger offset + toInteger size <= toInteger (BS.length buffer)) "The buffer view exceeds its buffer."
  check (maybe True (\n -> n >= 4 && n <= 252 && n `mod` 4 == 0) stride) "byteStride must be a multiple of four in [4,252]."
  check (maybe True (`elem` [34962, 34963]) target) "Unknown buffer-view target."
  pure (View (BS.take size (BS.drop offset buffer)) offset stride target)

parseAccessor :: IM.IntMap View -> J -> Parsed Accessor
parseAccessor views value = do
  fields <- object value
  rejectProperty "sparse" fields
  viewIndex <- optional "bufferView" natural fields
    >>= maybe (unsupported "Accessors without buffer views.") Right
  view <- entry "bufferView" views viewIndex
  offset <- withDefault 0 "byteOffset" natural fields
  count <- required "count" natural fields
  shapeName <- required "type" string fields
  shape <- case shapeName of
    "SCALAR" -> Right Scalar
    "VEC2" -> Right V2
    "VEC3" -> Right V3
    "VEC4" -> Right V4
    "MAT4" -> Right M4
    _ -> unsupported ("Accessor type " ++ show shapeName ++ ".")
  glComponent <- required "componentType" natural fields
  normalized <- withDefault False "normalized" boolean fields
  encoding <- parseEncoding glComponent normalized
  when (shape == M4 && encoding /= F32) (unsupported "MAT4 requires FLOAT components.")
  let unit = componentSize encoding
      size = unit * components shape
      stride = fromMaybe size (viewStride view)
      absoluteOffset = toInteger (viewOffset view) + toInteger offset
      end = toInteger offset + toInteger (count - 1) * toInteger stride + toInteger size
  check (offset `mod` unit == 0 && absoluteOffset `mod` toInteger unit == 0) "Misaligned accessor byte offset."
  check (stride >= size && stride `mod` unit == 0) "Accessor element does not fit in its stride."
  check (count > 0 && end <= toInteger (BS.length (viewBytes view))) "The accessor exceeds its buffer view or has no elements."
  pure (Accessor view offset stride count shape encoding)

parseEncoding :: Int -> Bool -> Parsed Encoding
parseEncoding component normalized = case (component, normalized) of
  (5120, False) -> Right S8
  (5120, True) -> Right SNorm8
  (5121, False) -> Right U8
  (5121, True) -> Right UNorm8
  (5122, False) -> Right S16
  (5122, True) -> Right SNorm16
  (5123, False) -> Right U16
  (5123, True) -> Right UNorm16
  (5125, False) -> Right U32
  (5126, False) -> Right F32
  _ -> invalid "Unknown componentType or invalid normalized flag."

componentSize :: Encoding -> Int
componentSize encoding = case encoding of
  F32 -> 4
  U32 -> 4
  U16 -> 2
  UNorm16 -> 2
  S16 -> 2
  SNorm16 -> 2
  U8 -> 1
  UNorm8 -> 1
  S8 -> 1
  SNorm8 -> 1

components :: Shape -> Int
components shape = case shape of
  Scalar -> 1
  V2 -> 2
  V3 -> 3
  V4 -> 4
  M4 -> 16

validateAccessor :: Accessors -> Int -> AccessorUse -> [Shape] -> [Encoding] -> Parsed ()
validateAccessor accessors i use shapes encodings = do
  _ <- checkedAccessor accessors i use shapes encodings
  pure ()

checkedAccessor :: Accessors -> Int -> AccessorUse -> [Shape] -> [Encoding] -> Parsed Accessor
checkedAccessor accessors i use shapes encodings = context ("accessor " ++ show i) $ do
  accessor <- entry "accessor" accessors i
  check (accessorShape accessor `elem` shapes) "Unexpected accessor type."
  check (accessorEncoding accessor `elem` encodings) "Unexpected component format."
  let view = accessorView accessor
  case use of
    VertexAttribute -> do
      check (accessorOffset accessor `mod` 4 == 0 && accessorStride accessor `mod` 4 == 0) "Vertex elements must be aligned to four bytes within a buffer view."
      check (maybe True (== 34962) (viewTarget view)) "Expected a vertex-attribute buffer view."
    TriangleIndices -> do
      check (viewStride view == Nothing) "Triangle indices must be tightly packed."
      check (maybe True (== 34963) (viewTarget view)) "Expected an index buffer view."
    OtherValues -> do
      check (viewStride view == Nothing && viewTarget view == Nothing) "Skin and animation accessors require ordinary, tightly packed buffer views."
  pure accessor

floatingRows :: Accessors -> Int -> AccessorUse -> [Shape] -> [Encoding] -> Parsed [[Double]]
floatingRows accessors i use shapes encodings = do
  accessor <- checkedAccessor accessors i use shapes encodings
  rows accessor toDouble
  where
    toDouble encoding raw = case encoding of
      F32 -> let value = castWord32ToFloat raw in do
        check (not (isNaN value || isInfinite value)) "An accessor contains a non-finite FLOAT."
        pure (realToFrac value)
      UNorm8 -> pure (fromIntegral raw / 255)
      UNorm16 -> pure (fromIntegral raw / 65535)
      SNorm8 -> pure (max (-1) (fromIntegral (signed 128 raw) / 127))
      SNorm16 -> pure (max (-1) (fromIntegral (signed 32768 raw) / 32767))
      _ -> invalid "Expected a float or normalized integer."
    signed :: Integer -> Word32 -> Integer
    signed pivot raw = let value = toInteger raw in if value < pivot then value else value - 2 * pivot

unsignedRows :: Accessors -> Int -> AccessorUse -> [Shape] -> [Encoding] -> Parsed [[Int]]
unsignedRows accessors i use shapes encodings = do
  accessor <- checkedAccessor accessors i use shapes encodings
  rows accessor $ \encoding raw -> do
    let value = toInteger raw
        restartIndex = (1 `shiftL` (8 * componentSize encoding)) - 1
    check (value <= toInteger (maxBound :: Int)) "An unsigned component exceeds Int range."
    when (use == TriangleIndices) (check (value < restartIndex) "Triangle index uses the reserved primitive restart value.")
    pure (fromIntegral raw)

rows :: Accessor -> (Encoding -> Word32 -> Parsed a) -> Parsed [[a]]
rows accessor convert = traverse readRow [0 .. accessorCount accessor - 1]
  where
    encoding = accessorEncoding accessor
    unit = componentSize encoding
    bytes = viewBytes (accessorView accessor)
    readRow row = traverse (readComponent row) [0 .. components (accessorShape accessor) - 1]
    readComponent row component = do
      let offset = accessorOffset accessor + row * accessorStride accessor + component * unit
      raw <- maybe (invalid "Truncated accessor element.") Right (readWordLE unit bytes offset)
      convert encoding raw

readWordLE :: Int -> BS.ByteString -> Int -> Maybe Word32
readWordLE size bytes offset = loop 0 0
  where
    loop i result
      | i == size = Just result
      | otherwise = do
          byte <- BS.indexMaybe bytes (offset + i)
          loop (i + 1) (result .|. (fromIntegral byte `shiftL` (8 * i)))
