-- Internal validation shared by the glTF readers.
module Itonami.Asset.Schema where

import Control.Monad (when)
import qualified Data.IntMap.Strict as IM
import Itonami.Json (J(..))

-- | Failure at the container, document, or pose boundary.
data AssetError
  = InvalidGLB String
  | InvalidGLTF String
  | UnsupportedGLTF String
  | PoseRigMismatch
  | InvalidDeformation String
  deriving (Eq, Show)

-- | A diagnostic suitable for a command-line client.
describeAssetError :: AssetError -> String
describeAssetError problem = case problem of
  InvalidGLB reason -> "Invalid GLB. " ++ reason
  InvalidGLTF reason -> "Invalid glTF. " ++ reason
  UnsupportedGLTF reason -> "Unsupported glTF. " ++ reason
  PoseRigMismatch -> "The pose belongs to a different rig."
  InvalidDeformation reason -> "Cannot deform this pose. " ++ reason

type Parsed a = Either AssetError a

type Object = [(String, J)]

context :: String -> Parsed a -> Parsed a
context label result = case result of
  Left (InvalidGLTF reason) -> invalid (label ++ ". " ++ reason)
  Left (UnsupportedGLTF reason) -> unsupported (label ++ ". " ++ reason)
  _ -> result

invalid :: String -> Parsed a
invalid = Left . InvalidGLTF

unsupported :: String -> Parsed a
unsupported = Left . UnsupportedGLTF

check :: Bool -> String -> Parsed ()
check accepted reason = when (not accepted) (invalid reason)

object :: J -> Parsed Object
object (Obj fields) = Right fields
object _ = invalid "Expected an object."

array :: J -> Parsed [J]
array (Arr values) = Right values
array _ = invalid "Expected an array."

string :: J -> Parsed String
string (Str value) = Right value
string _ = invalid "Expected a string."

number :: J -> Parsed Double
number (Num value) | finite value = Right value
number _ = invalid "Expected a finite number."

natural :: J -> Parsed Int
natural value = do
  n <- number value
  let (whole, fraction) = properFraction n :: (Integer, Double)
      maximumField = min 4294967295 (toInteger (maxBound :: Int))
  check (whole >= 0 && whole <= maximumField && fraction == 0) "Expected an unsigned integer."
  pure (fromInteger whole)

boolean :: J -> Parsed Bool
boolean (Boolean value) = Right value
boolean _ = invalid "Expected a Boolean."

required :: String -> (J -> Parsed a) -> Object -> Parsed a
required key parse fields = context key $
  maybe (invalid "Missing property.") parse (lookup key fields)

optional :: String -> (J -> Parsed a) -> Object -> Parsed (Maybe a)
optional key parse fields = context key (traverse parse (lookup key fields))

withDefault :: a -> String -> (J -> Parsed a) -> Object -> Parsed a
withDefault fallback key parse fields = maybe fallback id <$> optional key parse fields

rejectProperty :: String -> Object -> Parsed ()
rejectProperty key fields = when (any ((== key) . fst) fields) (unsupported key)

items :: String -> (J -> Parsed a) -> Object -> Parsed [a]
items key parse fields = do
  values <- withDefault [] key array fields
  traverse (\(i, item) -> context (key ++ "[" ++ show i ++ "]") (parse item)) (zip [0 :: Int ..] values)

nonEmpty :: [a] -> Parsed [a]
nonEmpty values = do
  check (not (null values)) "Expected a nonempty array."
  pure values

table :: [a] -> IM.IntMap a
table = IM.fromDistinctAscList . zip [0..]

entry :: String -> IM.IntMap a -> Int -> Parsed a
entry kind values i = maybe (invalid (kind ++ " index " ++ show i ++ " is out of range.")) Right (IM.lookup i values)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)
