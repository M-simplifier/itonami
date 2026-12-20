module CodecSpec (tests) where

import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Itonami.Json (J(..), decode, encode)
import Itonami.Project

tests :: [(String, Bool)]
tests =
  [ ("codec supplies version 1 defaults", parseProject minimalJson == Right minimalProject)
  , ("codec permits an empty world", parseProject emptyJson == Right emptyProject)
  , ("codec validates the full authored project", validate fullProject == Right ())
  , ("codec round-trips all project fields", parseProject (projectJson fullProject) == Right fullProject)
  , ("codec round-trips JSON text with Unicode", (decode (encode (projectJson fullProject)) >>= parseProject) == Right fullProject)
  , ("codec omits absent reference properties", not (containsNull (projectJson minimalProject)))
  , ("codec accepts 10000 residents", validate atResidentLimit == Right ())
  , ("codec rejects more than 10000 residents", failsWith "at most 10000" (validate aboveResidentLimit))
  , ("codec caps total rules across residents", failsWith "at most 200000" (validate aboveRuleLimit))
  , ("codec writes action, verb, and cause references", eventJson event == eventValue)
  , ("codec writes a blocked attempt", eventJson blocked == blockedValue)
  , ("codec writes the trace and final state", traceJson trace == traceValue)
  ] ++ badJsonTests ++ badProjectTests

minimalJson :: J
minimalJson = put "residents" (Arr [residentWithRule (Obj [("id", Str "listen")])]) $
  put "places" (Arr [placeValue]) emptyJson

placeValue :: J
placeValue = Obj [("id", Str "quay"), ("x", Num 0), ("y", Num 0)]

residentWithRule :: J -> J
residentWithRule rule = Obj [("id", Str "Rue"), ("at", Str "quay"), ("rules", Arr [rule])]

emptyJson :: J
emptyJson = Obj [("version", Num 1), ("period", Num 24), ("places", Arr []), ("residents", Arr [])]

emptyProject :: Project
emptyProject = Project "" 24 Map.empty [] [] []

minimalProject :: Project
minimalProject = emptyProject
  { places = [quay], residents = [rue { rules = [listen] }] }

quay :: Place
quay = Place "quay" "quay" 0 0 "house"

rue :: Resident
rue = Resident "Rue" "Rue" "quay" "#C86143" "cat" Map.empty []

listen :: Rule
listen = Rule "listen" "listen" 0 0 24 Nothing Nothing 1 [] [] []

fullProject :: Project
fullProject = Project "Bellwater - \x9418\x306e\x6e21\x3057 \x1f514" 1000000 worldFacts
  [ Place "shed" "Lantern Shed" (-1000000) 0.5 "storage"
  , quay { placeName = "The Quay", y = 1000000, kind = longId }
  ] [friendship]
  [ rue { color = "#a0Ff53", look = "hare", memory = Map.singleton "joy" 3, rules = [carry] }
  , rue { residentId = "rue", name = "Ash\n</script>", rules = [listen { ruleId = "carry" }] }
  ]
  where
    longId = 'a' : replicate 95 '/'
    carry = Rule "carry" "deliver" 1000000000 7 33 (Just "quay") (Just "shed") 1000000000
      [ Condition "friend" AtLeast 1 (Just "rue"), Condition "joy" Different 0 Nothing
      , Condition "joy" Equal 3 Nothing, Condition "joy" AtMost 3 Nothing
      ] [Condition "seats" Greater 0 Nothing, Condition "seats" Less 3 Nothing]
      [ World "seats" (Add (-1)), Self "joy" (Set 9), Say "bell" 1 1000000
      , Relate "friend" "rue" (Add 1)
      ]

worldFacts :: Values
worldFacts = Map.fromList [("seats", 1), ("net/debt", -1000000000)]

friendship :: Tie
friendship = Tie "Rue" "rue" "friend" 5

atResidentLimit, aboveResidentLimit, aboveRuleLimit :: Project
atResidentLimit = minimalProject
  { residents = [rue { residentId = "r" ++ show i } | i <- [1 .. 10000 :: Int]] }
aboveResidentLimit = atResidentLimit { residents = rue : residents atResidentLimit }
aboveRuleLimit = minimalProject
  { residents =
      [ rue { rules = replicate 100000 listen }
      , rue { residentId = "rue", rules = replicate 100001 listen }
      ]
  }

badJsonTests :: [(String, Bool)]
badJsonTests = map test inputs
  where
    test (label, message, input) = ("codec rejects " ++ label, failsWith message (parseProject input))
    inputs =
      [ ("an unsupported schema version", "project.version", put "version" (Num 2) emptyJson)
      , ("a missing period", "missing required property", remove "period" emptyJson)
      , ("a missing places array", "project.places", remove "places" emptyJson)
      , ("a null title", "project.title", put "title" Null emptyJson)
      , ("an unknown root property", "unknown property", put "tittle" (Str "mistyped") emptyJson)
      , ("duplicate root properties", "duplicate property", Obj [("period", Num 1), ("period", Num 2)])
      , ("a fractional period", "whole number", put "period" (Num 0.5) emptyJson)
      , ("an infinite period", "whole number", put "period" (Num (1 / 0)) emptyJson)
      , ("a period above the maximum", "project.period", put "period" (Num 1000001) emptyJson)
      , ("duplicate fact keys", "duplicate property", put "facts" (Obj [("bell", Num 0), ("bell", Num 1)]) emptyJson)
      , ("an unknown place property", "project.places[0]", put "places" (Arr [put "z" (Num 0) placeValue]) minimalJson)
      , ("null place coordinates", "project.places[0].x", put "places" (Arr [put "x" Null placeValue]) minimalJson)
      , ("an unknown effect scope", ".scope", withEffect (effect "global" [("add", Num 1)]))
      , ("two update forms", "exactly one", withEffect (effect "world" [("set", Num 7), ("add", Num 1)]))
      , ("no update form", "exactly one", withEffect (effect "world" []))
      , ("a target on a world effect", "unknown property", withEffect (effect "world" [("target", Str "Rue"), ("add", Num 1)]))
      , ("an add on a say effect", "unknown property", withEffect (effect "say" [("add", Num 1), ("radius", Num 5)]))
      , ("a say effect without a radius", ".radius", withEffect (effect "say" [("set", Num 1)]))
      , ("a tie effect without a target", ".target", withEffect (effect "tie" [("set", Num 1)]))
      , ("a null rule destination", ".to", withRule [("to", Null)])
      , ("a null when target", ".target", withRule [("when", Arr [condition ">" [("target", Null)]])])
      , ("a target on a require condition", "only available in when", withRule [("require", Arr [condition ">" [("target", Str "Rue")]])])
      , ("an invalid comparison", ".op", withRule [("when", Arr [condition "=" []])])
      ]
    withRule props = put "residents" (Arr [residentWithRule (Obj (("id", Str "listen") : props))]) minimalJson
    withEffect item = withRule [("effects", Arr [item])]
    effect scope fields = Obj ([("scope", Str scope), ("key", Str "bell")] ++ fields)
    condition op fields = Obj ([("key", Str "bell"), ("op", Str op), ("value", Num 0)] ++ fields)

badProjectTests :: [(String, Bool)]
badProjectTests = map test inputs
  where
    test (label, message, input) =
      ("codec rejects authored " ++ label, failsWith message (validate input) && failsWith message (parseProject (projectJson input)))
    inputs =
      [ ("duplicate places", "duplicate identifier", minimalProject { places = [quay, quay] })
      , ("duplicate residents", "duplicate identifier", minimalProject { residents = [rue, rue] })
      , ("duplicate rules", "duplicate identifier", withResident rue { rules = [listen, listen] })
      , ("duplicate ties", "duplicate identifier", minimalProject { ties = replicate 2 (Tie "Rue" "Rue" "friend" 0) })
      , ("a missing home", "unknown place", withResident rue { home = "somewhere" })
      , ("a missing tie resident", "unknown resident", minimalProject { ties = [Tie "Rue" "Nobody" "friend" 0] })
      , ("a missing from place", "unknown place", withRule listen { origin = Just "somewhere" })
      , ("a missing to place", "unknown place", withRule listen { destination = Just "somewhere" })
      , ("a missing when target", "unknown resident", withRule listen { wants = [Condition "friend" AtLeast 1 (Just "Nobody")] })
      , ("a missing tie effect target", "unknown resident", withRule listen { effects = [Relate "friend" "Nobody" (Add 1)] })
      , ("a malformed verb", ".verb", withRule listen { verb = "1listen" })
      , ("an overlong look ID", ".look", withResident rue { look = replicate 97 'a' })
      , ("a whitespace kind", ".kind", minimalProject { places = [quay { kind = "water mill" }] })
      , ("a non-ASCII key", "project.facts", minimalProject { facts = Map.singleton "\x9418" 3 })
      , ("an out-of-range integer", "project.facts", minimalProject { facts = Map.singleton "tooMuch" (-1000000001) })
      , ("a non-scalar title", "Unicode scalar", minimalProject { title = "\xd800" })
      , ("a malformed CSS color", "#RRGGBB", withResident rue { color = "#999" })
      , ("a NaN coordinate", ".x", minimalProject { places = [quay { x = 0 / 0 }] })
      , ("an out-of-range coordinate", ".y", minimalProject { places = [quay { y = -1000000.01 }] })
      , ("a negative radius", ".radius", withRule listen { effects = [Say "bell" 1 (-0.01)] })
      , ("an out-of-range radius", ".radius", withRule listen { effects = [Say "bell" 1 1000000.01] })
      , ("a zero-duration rule", ".duration", withRule listen { duration = 0 })
      , ("an empty time window", ".until", withRule listen { starts = 8, untilTick = 8 })
      , ("a time window above the period", ".until", withRule listen { untilTick = 25 })
      ]
    withResident actor = minimalProject { residents = [actor] }
    withRule rule = withResident rue { rules = [rule] }

event, blocked :: Event
event = Event 7 "Rue" "carry" "deliver" Done "quay" "shed" 19 "ready" ["rue"] [(4, "rue", "ring")]
blocked = Event 7 "rue" "ferry" "board" Blocked "quay" "quay" 8 "no seats" [] []

eventValue, blockedValue :: J
eventValue = Obj
  [ ("time", Num 7), ("who", Str "Rue"), ("rule", Str "carry"), ("verb", Str "deliver")
  , ("status", Str "ok"), ("from", Str "quay"), ("to", Str "shed"), ("end", Num 19)
  , ("reason", Str "ready"), ("heard", Arr [Str "rue"])
  , ("causes", Arr [Arr [Num 4, Str "rue", Str "ring"]])
  ]
blockedValue = Obj
  [ ("time", Num 7), ("who", Str "rue"), ("rule", Str "ferry"), ("verb", Str "board")
  , ("status", Str "blocked"), ("from", Str "quay"), ("to", Str "quay"), ("end", Num 8)
  , ("reason", Str "no seats"), ("heard", Arr []), ("causes", Arr [])
  ]

trace :: Trace
trace = Trace 12 [event, blocked] worldFacts [friendship] [Person "Rue" "shed" 19 (Map.singleton "joy" 9)]

traceValue :: J
traceValue = Obj
  [ ("ticks", Num 12), ("events", Arr [eventValue, blockedValue])
  , ("facts", Obj [("net/debt", Num (-1000000000)), ("seats", Num 1)])
  , ("ties", Arr [Obj [("from", Str "Rue"), ("to", Str "rue"), ("kind", Str "friend"), ("value", Num 5)]])
  , ("residents", Arr [Obj [("id", Str "Rue"), ("at", Str "shed"), ("free", Num 19), ("memory", Obj [("joy", Num 9)])]])
  ]

containsNull :: J -> Bool
containsNull Null = True
containsNull (Arr items) = any containsNull items
containsNull (Obj props) = any (containsNull . snd) props
containsNull _ = False

failsWith :: String -> Either String a -> Bool
failsWith expected = either (isInfixOf expected) (const False)

put :: String -> J -> J -> J
put key value object = case remove key object of
  Obj props -> Obj ((key, value) : props)
  other -> other

remove :: String -> J -> J
remove key (Obj props) = Obj (filter ((/= key) . fst) props)
remove _ other = other
