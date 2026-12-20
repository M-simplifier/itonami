-- | A finite, inspectable language shared by the editor and the scheduler.
-- Integers are authored quantities. Moving from one landmark to another
-- occupies an actor for a duration without deciding again in mid-air.
module Itonami.Project.Types where

import Data.Map.Strict (Map)

type Key = String
type Values = Map Key Int

data Project = Project
  { title :: !String, period :: !Int, facts :: !Values
  , places :: [Place], ties :: [Tie], residents :: [Resident] }
  deriving (Eq, Show)

data Place = Place
  { placeId :: !Key, placeName :: !String, x :: !Double, y :: !Double, kind :: !Key }
  deriving (Eq, Show)

data Tie = Tie { source :: !Key, target :: !Key, relation :: !Key, strength :: !Int }
  deriving (Eq, Ord, Show)

data Resident = Resident
  { residentId :: !Key, name :: !String, home :: !Key, color :: !String, look :: !Key
  , memory :: !Values, rules :: [Rule] }
  deriving (Eq, Show)

data Rule = Rule
  { ruleId :: !Key, verb :: !Key, priority :: !Int, starts :: !Int, untilTick :: !Int
  , origin :: !(Maybe Key), destination :: !(Maybe Key), duration :: !Int
  , wants :: [Condition], requires :: [Condition], effects :: [Effect] }
  deriving (Eq, Show)

data Op = Equal | Different | Less | AtMost | Greater | AtLeast
  deriving (Eq, Ord, Show)

-- | A target on a personal test reads an outgoing relationship.
data Condition = Condition !Key !Op !Int !(Maybe Key) deriving (Eq, Show)
data Update = Set !Int | Add !Int deriving (Eq, Show)
data Effect = World !Key !Update | Self !Key !Update | Say !Key !Int !Double
            | Relate !Key !Key !Update -- ^ Relation kind, other resident, change.
  deriving (Eq, Show)

data Outcome = Done | Blocked deriving (Eq, Show)
data Event = Event
  { time :: !Int, who :: !Key, action :: !Key, performed :: !Key, outcome :: !Outcome
  , departed :: !Key, arrived :: !Key, end :: !Int, reason :: !String
  , heard :: [Key], causes :: [(Int,Key,Key)] }
  deriving (Eq, Show)

data Person = Person
  { personId :: !Key, place :: !Key, free :: !Int, remembers :: !Values }
  deriving (Eq, Show)

data Trace = Trace
  { ticks :: !Int, events :: [Event], finalFacts :: !Values
  , finalTies :: [Tie], people :: [Person] }
  deriving (Eq, Show)
