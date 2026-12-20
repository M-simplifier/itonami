-- | Portable project input and trace output. A parsed project and a project
-- assembled with Haskell constructors pass the same semantic validation.
module Itonami.Project.Codec (parseProject, projectJson, traceJson, eventJson, validate) where

import Control.Monad (foldM, unless, when)
import Data.Char (isHexDigit, ord)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Itonami.Json (J(..))
import Itonami.Project.Types

-- | Read a version 1 project, applying defaults to omitted properties.
parseProject :: J -> Either String Project
parseProject value = do
  let path = "project"
  props <- objectAt ["version", "title", "period", "facts", "places", "ties", "residents"] path value
  schemaVersion <- required path props "version" integerAt
  unless (schemaVersion == 1) (invalid (field path "version") "expected project format version 1")
  day <- required path props "period" integerAt
  project <- Project
    <$> defaulted path props "title" stringAt ""
    <*> pure day
    <*> defaulted path props "facts" valuesAt Map.empty
    <*> required path props "places" (arrayAt parsePlace)
    <*> defaulted path props "ties" (arrayAt parseTie) []
    <*> required path props "residents" (arrayAt (parseResident day))
  validate project
  pure project

parsePlace :: Decoder Place
parsePlace path value = do
  props <- objectAt ["id", "name", "x", "y", "kind"] path value
  ident <- required path props "id" stringAt
  Place ident
    <$> defaulted path props "name" stringAt ident
    <*> required path props "x" numberAt
    <*> required path props "y" numberAt
    <*> defaulted path props "kind" stringAt "house"

parseTie :: Decoder Tie
parseTie path value = do
  props <- objectAt ["from", "to", "kind", "value"] path value
  Tie
    <$> required path props "from" stringAt
    <*> required path props "to" stringAt
    <*> required path props "kind" stringAt
    <*> required path props "value" integerAt

parseResident :: Int -> Decoder Resident
parseResident day path value = do
  props <- objectAt ["id", "name", "at", "color", "look", "memory", "rules"] path value
  ident <- required path props "id" stringAt
  Resident ident
    <$> defaulted path props "name" stringAt ident
    <*> required path props "at" stringAt
    <*> defaulted path props "color" stringAt "#C86143"
    <*> defaulted path props "look" stringAt "cat"
    <*> defaulted path props "memory" valuesAt Map.empty
    <*> defaulted path props "rules" (arrayAt (parseRule day)) []

parseRule :: Int -> Decoder Rule
parseRule day path value = do
  props <- objectAt
    ["id", "verb", "priority", "at", "until", "from", "to", "duration", "when", "require", "effects"] path value
  ident <- required path props "id" stringAt
  Rule ident
    <$> defaulted path props "verb" stringAt ident
    <*> defaulted path props "priority" integerAt 0
    <*> defaulted path props "at" integerAt 0
    <*> defaulted path props "until" integerAt day
    <*> optional path props "from" stringAt
    <*> optional path props "to" stringAt
    <*> defaulted path props "duration" integerAt 1
    <*> defaulted path props "when" (arrayAt parseCondition) []
    <*> defaulted path props "require" (arrayAt parseCondition) []
    <*> defaulted path props "effects" (arrayAt parseEffect) []

parseCondition :: Decoder Condition
parseCondition path value = do
  props <- objectAt ["key", "op", "value", "target"] path value
  Condition
    <$> required path props "key" stringAt
    <*> required path props "op" parseOp
    <*> required path props "value" integerAt
    <*> optional path props "target" stringAt

parseOp :: Decoder Op
parseOp path value = do
  symbol <- stringAt path value
  case symbol of
    "==" -> Right Equal
    "!=" -> Right Different
    "<"  -> Right Less
    "<=" -> Right AtMost
    ">"  -> Right Greater
    ">=" -> Right AtLeast
    _ -> invalid path "expected one of ==, !=, <, <=, >, >="

parseEffect :: Decoder Effect
parseEffect path value = do
  props <- readObject path value
  scope <- required path props "scope" stringAt
  key <- required path props "key" stringAt
  case scope of
    "world" -> scalar World props key
    "self" -> scalar Self props key
    "say" -> do
      checkFields ["scope", "key", "set", "radius"] path props
      Say key <$> required path props "set" integerAt <*> required path props "radius" numberAt
    "tie" -> do
      checkFields ["scope", "key", "target", "set", "add"] path props
      Relate key <$> required path props "target" stringAt <*> parseUpdate path props
    _ -> invalid (field path "scope") "expected world, self, say, or tie"
  where
    scalar constructor props key = do
      checkFields ["scope", "key", "set", "add"] path props
      constructor key <$> parseUpdate path props

parseUpdate :: String -> Fields -> Either String Update
parseUpdate path props = case (Map.lookup "set" props, Map.lookup "add" props) of
  (Just amount, Nothing) -> Set <$> integerAt (field path "set") amount
  (Nothing, Just amount) -> Add <$> integerAt (field path "add") amount
  _ -> invalid path "expected exactly one of set or add"

type Decoder a = String -> J -> Either String a
type Fields = Map.Map Key J

objectAt :: [Key] -> Decoder Fields
objectAt allowed path value = do
  props <- readObject path value
  checkFields allowed path props
  pure props

readObject :: Decoder Fields
readObject path (Obj pairs) = foldM insert Map.empty pairs
  where
    insert props (key, value)
      | Map.member key props = invalid path ("duplicate property " ++ show key)
      | otherwise = Right $! Map.insert key value props
readObject path _ = invalid path "expected an object"

checkFields :: [Key] -> String -> Fields -> Either String ()
checkFields allowed path props = case find (`notElem` allowed) (Map.keys props) of
  Just key -> invalid path ("unknown property " ++ show key)
  Nothing -> Right ()

required :: String -> Fields -> Key -> Decoder a -> Either String a
required path props key decoder = case Map.lookup key props of
  Nothing -> invalid (field path key) "missing required property"
  Just value -> decoder (field path key) value

optional :: String -> Fields -> Key -> Decoder a -> Either String (Maybe a)
optional path props key decoder = traverse (decoder (field path key)) (Map.lookup key props)

defaulted :: String -> Fields -> Key -> Decoder a -> a -> Either String a
defaulted path props key decoder fallback = fromMaybe fallback <$> optional path props key decoder

arrayAt :: Decoder a -> Decoder [a]
arrayAt decoder path (Arr items) = go 0 [] items
  where
    go !index parsed (item:rest) = do
      next <- decoder (indexed path index) item
      go (index + 1) (next : parsed) rest
    go _ parsed [] = Right (reverse parsed)
arrayAt _ path _ = invalid path "expected an array"

valuesAt :: Decoder Values
valuesAt path value = readObject path value >>= Map.traverseWithKey (integerAt . entry path)

stringAt :: Decoder String
stringAt _ (Str value) = Right value
stringAt path _ = invalid path "expected a string"

numberAt :: Decoder Double
numberAt _ (Num value) = Right value
numberAt path _ = invalid path "expected a number"

integerAt :: Decoder Int
integerAt path value = case value of
  Num number | not (isNaN number || isInfinite number)
             , (whole, 0) <- properFraction number :: (Integer, Double)
             , whole >= toInteger (minBound :: Int)
             , whole <= toInteger (maxBound :: Int) -> Right (fromInteger whole)
  _ -> invalid path "expected a whole number representable as an Int"

field :: String -> Key -> String
field path key = path ++ "." ++ key

entry :: String -> Key -> String
entry path key = path ++ "[" ++ show key ++ "]"

indexed :: String -> Int -> String
indexed path index = path ++ "[" ++ show index ++ "]"

invalid :: String -> String -> Either String a
invalid path message = Left (path ++ ": " ++ message)

-- | Check bounds, identifier uniqueness, and references before a project is run.
validate :: Project -> Either String ()
validate project = do
  validateText "project.title" (title project)
  validateRange "project.period" 1 1000000 (period project)
  validateValues "project.facts" (facts project)
  validateLimit "project.residents" 10000 (residents project)
  validateLimit "project.residents (total rules)" 200000 (concatMap rules (residents project))
  placeIds <- uniqueBy "project.places" placeId (places project)
  residentIds <- uniqueBy "project.residents" residentId (residents project)
  _ <- uniqueBy "project.ties" tieKey (ties project)
  forItems "project.places" (places project) validatePlace
  forItems "project.ties" (ties project) (validateTie residentIds)
  forItems "project.residents" (residents project) (validateResident (period project) placeIds residentIds)
  where
    tieKey tie = (source tie, target tie, relation tie)

validatePlace :: String -> Place -> Either String ()
validatePlace path placeValue = do
  validateKey (field path "id") (placeId placeValue)
  validateText (field path "name") (placeName placeValue)
  validateRange (field path "x") (-1000000) 1000000 (x placeValue)
  validateRange (field path "y") (-1000000) 1000000 (y placeValue)
  validateKey (field path "kind") (kind placeValue)

validateTie :: Set.Set Key -> String -> Tie -> Either String ()
validateTie residentIds path tie = do
  validateReference "resident" residentIds (field path "from") (source tie)
  validateReference "resident" residentIds (field path "to") (target tie)
  validateKey (field path "kind") (relation tie)
  validateInteger (field path "value") (strength tie)

validateResident :: Int -> Set.Set Key -> Set.Set Key -> String -> Resident -> Either String ()
validateResident day placeIds residentIds path resident = do
  validateKey (field path "id") (residentId resident)
  validateText (field path "name") (name resident)
  validateReference "place" placeIds (field path "at") (home resident)
  validateColor (field path "color") (color resident)
  validateKey (field path "look") (look resident)
  validateValues (field path "memory") (memory resident)
  _ <- uniqueBy (field path "rules") ruleId (rules resident)
  forItems (field path "rules") (rules resident) (validateRule day placeIds residentIds)

validateRule :: Int -> Set.Set Key -> Set.Set Key -> String -> Rule -> Either String ()
validateRule day placeIds residentIds path rule = do
  validateKey (field path "id") (ruleId rule)
  validateKey (field path "verb") (verb rule)
  validateInteger (field path "priority") (priority rule)
  validateRange (field path "at") 0 (day - 1) (starts rule)
  validateRange (field path "until") (starts rule + 1) day (untilTick rule)
  traverse_ (validateReference "place" placeIds (field path "from")) (origin rule)
  traverse_ (validateReference "place" placeIds (field path "to")) (destination rule)
  validateRange (field path "duration") 1 maxIntegerMagnitude (duration rule)
  forItems (field path "when") (wants rule) (validateCondition targetAllowed)
  forItems (field path "require") (requires rule) (validateCondition targetForbidden)
  forItems (field path "effects") (effects rule) (validateEffect residentIds)
  where
    targetAllowed at = validateReference "resident" residentIds at
    targetForbidden at _ = invalid at "target is only available in when conditions"

validateCondition :: (String -> Key -> Either String ()) -> String -> Condition -> Either String ()
validateCondition validateTarget path (Condition key _ value other) = do
  validateKey (field path "key") key
  validateInteger (field path "value") value
  traverse_ (validateTarget (field path "target")) other

validateEffect :: Set.Set Key -> String -> Effect -> Either String ()
validateEffect residentIds path effect = case effect of
  World key update -> validateChange key update
  Self key update -> validateChange key update
  Say key value radius -> do
    validateKey (field path "key") key
    validateInteger (field path "set") value
    validateRange (field path "radius") 0 1000000 radius
  Relate key other update -> do
    validateChange key update
    validateReference "resident" residentIds (field path "target") other
  where
    validateChange key update = do
      validateKey (field path "key") key
      case update of
        Set value -> validateInteger (field path "set") value
        Add value -> validateInteger (field path "add") value

validateValues :: String -> Values -> Either String ()
validateValues path = traverse_ validateValue . Map.toAscList
  where
    validateValue (key, value) = do
      validateKey (entry path key) key
      validateInteger (entry path key) value

validateKey :: String -> Key -> Either String ()
validateKey path key = unless (valid key) $
  invalid path "expected an ID matching [A-Za-z][A-Za-z0-9_./-]{0,95}"
  where
    valid (initial:rest) = asciiLetter initial && null (drop 95 rest) && all continuation rest
    valid [] = False
    continuation c = asciiLetter c || (c >= '0' && c <= '9') || c `elem` "_./-"
    asciiLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

validateText :: String -> String -> Either String ()
validateText path text = when (any surrogate text) (invalid path "expected Unicode scalar text")
  where surrogate c = ord c >= 0xD800 && ord c <= 0xDFFF

validateColor :: String -> String -> Either String ()
validateColor _ ['#', a, b, c, d, e, f] | all isHexDigit [a, b, c, d, e, f] = Right ()
validateColor path _ = invalid path "expected a color in #RRGGBB form"

maxIntegerMagnitude :: Int
maxIntegerMagnitude = 1000000000

validateInteger :: String -> Int -> Either String ()
validateInteger path = validateRange path (negate maxIntegerMagnitude) maxIntegerMagnitude

validateRange :: (Ord a, Show a) => String -> a -> a -> a -> Either String ()
validateRange path low high value = unless (low <= value && value <= high) $
  invalid path ("expected a value in [" ++ show low ++ ", " ++ show high ++ "]")

validateReference :: String -> Set.Set Key -> String -> Key -> Either String ()
validateReference namespace known path key = do
  validateKey path key
  unless (Set.member key known) (invalid path ("unknown " ++ namespace ++ " " ++ show key))

validateLimit :: String -> Int -> [a] -> Either String ()
validateLimit path limit items = unless (null (drop limit items)) $
  invalid path ("expected at most " ++ show limit ++ " entries")

uniqueBy :: (Ord key, Show key) => String -> (a -> key) -> [a] -> Either String (Set.Set key)
uniqueBy path extract = foldM insert Set.empty
  where
    insert seen item
      | Set.member key seen = invalid path ("duplicate identifier " ++ show key)
      | otherwise = Right $! Set.insert key seen
      where key = extract item

forItems :: String -> [a] -> (String -> a -> Either String ()) -> Either String ()
forItems path items check = go 0 items
  where
    go !index (item:rest) = check (indexed path index) item >> go (index + 1) rest
    go _ [] = Right ()

-- | Write a validated project in version 1. Values and list order are preserved.
projectJson :: Project -> J
projectJson project = Obj
  [ ("version", intJson 1)
  , ("title", Str (title project))
  , ("period", intJson (period project))
  , ("facts", valuesJson (facts project))
  , ("places", Arr (map placeJson (places project)))
  , ("ties", Arr (map tieJson (ties project)))
  , ("residents", Arr (map residentJson (residents project)))
  ]

placeJson :: Place -> J
placeJson placeValue = Obj
  [ ("id", Str (placeId placeValue)), ("name", Str (placeName placeValue))
  , ("x", Num (x placeValue)), ("y", Num (y placeValue)), ("kind", Str (kind placeValue))
  ]

tieJson :: Tie -> J
tieJson tie = Obj
  [ ("from", Str (source tie)), ("to", Str (target tie))
  , ("kind", Str (relation tie)), ("value", intJson (strength tie))
  ]

residentJson :: Resident -> J
residentJson resident = Obj
  [ ("id", Str (residentId resident)), ("name", Str (name resident)), ("at", Str (home resident))
  , ("color", Str (color resident)), ("look", Str (look resident))
  , ("memory", valuesJson (memory resident)), ("rules", Arr (map ruleJson (rules resident)))
  ]

ruleJson :: Rule -> J
ruleJson rule = Obj $
  [ ("id", Str (ruleId rule)), ("verb", Str (verb rule)), ("priority", intJson (priority rule))
  , ("at", intJson (starts rule)), ("until", intJson (untilTick rule))
  ] ++ maybeString "from" (origin rule) ++ maybeString "to" (destination rule) ++
  [ ("duration", intJson (duration rule))
  , ("when", Arr (map conditionJson (wants rule)))
  , ("require", Arr (map conditionJson (requires rule)))
  , ("effects", Arr (map effectJson (effects rule)))
  ]

conditionJson :: Condition -> J
conditionJson (Condition key op value other) = Obj $
  [("key", Str key), ("op", Str (opText op)), ("value", intJson value)] ++ maybeString "target" other

opText :: Op -> String
opText Equal = "=="
opText Different = "!="
opText Less = "<"
opText AtMost = "<="
opText Greater = ">"
opText AtLeast = ">="

effectJson :: Effect -> J
effectJson effect = Obj $ case effect of
  World key update -> common "world" key ++ [updateJson update]
  Self key update -> common "self" key ++ [updateJson update]
  Say key value radius -> common "say" key ++ [("set", intJson value), ("radius", Num radius)]
  Relate key other update -> common "tie" key ++ [("target", Str other), updateJson update]
  where common scope key = [("scope", Str scope), ("key", Str key)]

updateJson :: Update -> (Key, J)
updateJson (Set value) = ("set", intJson value)
updateJson (Add value) = ("add", intJson value)

maybeString :: Key -> Maybe String -> [(Key, J)]
maybeString key = maybe [] (\text -> [(key, Str text)])

valuesJson :: Values -> J
valuesJson = Obj . map (fmap intJson) . Map.toAscList

intJson :: Int -> J
intJson = Num . fromIntegral

-- | Write the events in resolution order and the state at the end of a run.
traceJson :: Trace -> J
traceJson trace = Obj
  [ ("ticks", intJson (ticks trace)), ("events", Arr (map eventJson (events trace)))
  , ("facts", valuesJson (finalFacts trace)), ("ties", Arr (map tieJson (finalTies trace)))
  , ("residents", Arr (map personJson (people trace)))
  ]

personJson :: Person -> J
personJson person = Obj
  [ ("id", Str (personId person)), ("at", Str (place person)), ("free", intJson (free person))
  , ("memory", valuesJson (remembers person))
  ]

-- | Write a rule attempt. Cause triples identify earlier attempts by tick,
-- resident ID, and that resident's rule ID.
eventJson :: Event -> J
eventJson event = Obj
  [ ("time", intJson (time event)), ("who", Str (who event)), ("rule", Str (action event))
  , ("verb", Str (performed event)), ("status", Str (outcomeText (outcome event)))
  , ("from", Str (departed event)), ("to", Str (arrived event)), ("end", intJson (end event))
  , ("reason", Str (reason event)), ("heard", Arr (map Str (heard event)))
  , ("causes", Arr (map causeJson (causes event)))
  ]
  where
    outcomeText Done = "ok"
    outcomeText Blocked = "blocked"
    causeJson (tick, ident, rule) = Arr [intJson tick, Str ident, Str rule]
