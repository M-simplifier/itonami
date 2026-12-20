-- Checked interchange with Character Studio.
module Itonami.Performance.Recipe where

import Control.Monad (foldM, when)
import Data.Char (digitToInt, isControl, isHexDigit, toLower)
import Data.List (dropWhileEnd, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Itonami.Asset (RGBA(..))
import Itonami.Json (J(..))
import qualified Itonami.Motion as Motion

data Recipe = Recipe
  { residentKey :: !String
  , cueKey :: !String
  , modelFile :: !String
  , animationIndex :: !(Maybe Int)
  , tint :: !Tint
  , body :: !Rotation
  , boneEdits :: ![BoneEdit]
  , voiceLink :: !(Maybe VoiceLink)
  } deriving (Eq, Show)

data Tint = Tint !String !RGBA deriving (Eq, Show)
data Rotation = Rotation !Motion.Vec3 !Motion.Quaternion deriving (Eq, Show)
data BoneEdit = BoneEdit !Int !Rotation deriving (Eq, Show)
data VoiceLink = VoiceLink !String !Double !Double deriving (Eq, Show)

-- | The field path and condition that prevented loading a recipe.
data RecipeError
  = MissingField !String
  | UnknownField !String
  | DuplicateField !String
  | InvalidField !String !String
  | UnsupportedVersion !Double
  | DuplicateBoneEdit !Int
  deriving (Eq, Show)

describeRecipeError :: RecipeError -> String
describeRecipeError failure = case failure of
  MissingField path -> "Missing recipe field " ++ show path ++ "."
  UnknownField path -> "Unknown recipe field " ++ show path ++ "."
  DuplicateField path -> "Duplicate recipe field " ++ show path ++ "."
  InvalidField path expected -> "Recipe field " ++ show path ++ " expects " ++ expected ++ "."
  UnsupportedVersion value -> "Unsupported recipe version " ++ show value ++ ". Expected version 1."
  DuplicateBoneEdit node -> "Recipe 'bones' repeats node " ++ show node ++ "."

-- | Validate a version-1 recipe. Its referenced asset indices and voice are
-- checked separately when the host supplies the binary files.
decodeRecipe :: J -> Either RecipeError Recipe
decodeRecipe value = do
  values <- fields "" ["version", "resident", "cue", "model", "animation", "tint", "body", "bones", "voice"] value
  let get key parse = getField values key parse
  get "version" versionOne
  Recipe
    <$> get "resident" projectId
    <*> get "cue" projectId
    <*> get "model" (fileName ".glb")
    <*> get "animation" (nullable index)
    <*> get "tint" tintValue
    <*> get "body" rotationValue
    <*> get "bones" editsValue
    <*> get "voice" (nullable voiceValue)

-- | Emit all fields of the portable recipe. Property order is canonical,
-- with source rotation edits, spelling and filenames preserved.
encodeRecipe :: Recipe -> J
encodeRecipe recipe = Obj
  [ ("version", Num 1)
  , ("resident", Str (residentKey recipe))
  , ("cue", Str (cueKey recipe))
  , ("model", Str (modelFile recipe))
  , ("animation", maybe Null (Num . fromIntegral) (animationIndex recipe))
  , ("tint", case tint recipe of Tint name _ -> Str name)
  , ("body", rotationJson (body recipe))
  , ("bones", Arr (map editJson (boneEdits recipe)))
  , ("voice", maybe Null voiceJson (voiceLink recipe))
  ]
  where
    rotationJson (Rotation (Motion.Vec3 x y z) _) = Arr (map Num [x,y,z])
    editJson (BoneEdit node delta) = Obj [("node", Num (fromIntegral node)), ("rotate", rotationJson delta)]
    voiceJson (VoiceLink name start gain) = Obj [("file", Str name), ("start", Num start), ("gain", Num gain)]

type FieldParser a = String -> J -> Either RecipeError a

data Fields = Fields !String !(Map.Map String J)

fields :: String -> [String] -> J -> Either RecipeError Fields
fields path names (Obj pairs) = Fields path <$> foldM insert Map.empty pairs
  where
    insert table (key, value)
      | key `notElem` names = Left (UnknownField (propertyPath path key))
      | Map.member key table = Left (DuplicateField (propertyPath path key))
      | otherwise = Right (Map.insert key value table)
fields path _ _ = Left (InvalidField (if null path then "recipe" else path) "an object")

getField :: Fields -> String -> FieldParser a -> Either RecipeError a
getField (Fields path table) key parse = case Map.lookup key table of
  Nothing -> Left (MissingField qualifiedKey)
  Just value -> parse qualifiedKey value
  where
    qualifiedKey = propertyPath path key

propertyPath :: String -> String -> String
propertyPath "" key = key
propertyPath path key = path ++ "." ++ key

versionOne :: FieldParser ()
versionOne _ (Num 1) = Right ()
versionOne _ (Num value) = Left (UnsupportedVersion value)
versionOne path _ = Left (InvalidField path "version 1")

nullable :: FieldParser a -> FieldParser (Maybe a)
nullable _ _ Null = Right Nothing
nullable parse path value = Just <$> parse path value

projectId :: FieldParser String
projectId _ (Str key@(first:rest))
  | asciiLetter first && length rest < 96 && all valid rest = Right key
  where
    asciiLetter c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')
    valid c = asciiLetter c || ('0' <= c && c <= '9') || c `elem` "_./-"
projectId path _ = Left (InvalidField path "a project ID (ASCII letter, then up to 95 letters, digits, or _./-)")

fileName :: String -> FieldParser String
fileName suffix _ (Str name)
  | length name > length suffix
  , length name <= 128
  , suffix `isSuffixOf` map asciiLower name
  , all portable name
  , not (reserved (map asciiLower (dropWhileEnd (== ' ') (takeWhile (/= '.') name)))) = Right name
  where
    asciiLower c
      | 'A' <= c && c <= 'Z' = toLower c
      | otherwise = c
    portable c = not (isControl c || ('\xD800' <= c && c <= '\xDFFF') || c `elem` "/\\<>:\"|?*")
    reserved stem = stem `elem` ["con", "prn", "aux", "nul"] || case splitAt 3 stem of
      (prefix, [n]) -> prefix `elem` ["com", "lpt"] && n `elem` "123456789¹²³"
      _ -> False
fileName suffix path _ = Left (InvalidField path ("a portable " ++ suffix ++ " basename"))

bounded :: Int -> Int -> FieldParser Double
bounded lower upper _ (Num n) | fromIntegral lower <= n && n <= fromIntegral upper = Right n
bounded lower upper path _ = Left (InvalidField path ("a number between " ++ show lower ++ " and " ++ show upper))

index :: FieldParser Int
index _ (Num n)
  | 0 <= n, n <= 1000000000, (whole, 0) <- properFraction n = Right whole
index path _ = Left (InvalidField path "an integer index between 0 and 1000000000")

tintValue :: FieldParser Tint
tintValue _ (Str hex@['#',r1,r2,g1,g2,b1,b2])
  | all isHexDigit [r1,r2,g1,g2,b1,b2] =
      Right (Tint hex (RGBA (component r1 r2) (component g1 g2) (component b1 b2) 1))
  where
    component hi lo = fromIntegral (16 * digitToInt hi + digitToInt lo) / 255
tintValue path _ = Left (InvalidField path "an RGB hexadecimal color (#RRGGBB)")

rotationValue :: FieldParser Rotation
rotationValue path (Arr [a,b,c]) = do
  x <- angle 0 a
  y <- angle 1 b
  z <- angle 2 c
  let around axis degrees = Motion.axisAngle axis (degrees * pi / 180)
      composed = do
        qx <- around (Motion.Vec3 1 0 0) x
        qy <- around (Motion.Vec3 0 1 0) y
        qz <- around (Motion.Vec3 0 0 1) z
        pure (qz `Motion.multiplyQ` (qy `Motion.multiplyQ` qx))
  case composed of
    Just q -> Right (Rotation (Motion.Vec3 x y z) q)
    Nothing -> Left (InvalidField path "finite Euler angles in degrees")
  where
    angle n = bounded (-180) 180 (elementPath path n)
rotationValue path _ = Left (InvalidField path "three Euler angles [x,y,z] in degrees")

editsValue :: FieldParser [BoneEdit]
editsValue path (Arr entries) = do
  edits <- traverse parseEdit (zip [0..] entries)
  _ <- foldM unique Set.empty edits
  pure edits
  where
    parseEdit (n, value) = do
      values <- fields (elementPath path n) ["node", "rotate"] value
      BoneEdit <$> getField values "node" index <*> getField values "rotate" rotationValue
    unique seen (BoneEdit node _) = do
      when (Set.member node seen) (Left (DuplicateBoneEdit node))
      pure (Set.insert node seen)
editsValue path _ = Left (InvalidField path "an array of bone edits")

elementPath :: String -> Int -> String
elementPath path n = path ++ "[" ++ show n ++ "]"

voiceValue :: FieldParser VoiceLink
voiceValue path value = do
  values <- fields path ["file", "start", "gain"] value
  VoiceLink <$> getField values "file" (fileName ".wav")
            <*> getField values "start" (bounded 0 3600)
            <*> getField values "gain" (bounded 0 2)
