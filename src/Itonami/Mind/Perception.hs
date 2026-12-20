module Itonami.Mind.Perception
  ( Literal(..)
  , Position(..)
  , Senses(..)
  , defaultSenses
  , Occlusion(..)
  , clearSpace
  , Stimulus(..)
  , Sense(..)
  , Observation
  , observationLiteral
  , observationSense
  , observationStrength
  , perceive
  ) where

-- | Explicit evidence for or against a fact. Missing evidence represents an
-- unknown truth value.
data Literal fact = Positive fact | Negative fact
  deriving (Eq, Ord, Show)

-- | A point in world units. Set one axis to zero for a two-dimensional game.
data Position = Position !Double !Double !Double
  deriving (Eq, Show)

-- | Omnidirectional ranges in world units and a threshold for received sound.
-- Use a zero range to disable a sense. A non-finite or negative field disables
-- its corresponding sense.
data Senses = Senses
  { sightRange :: !Double
  , hearingRange :: !Double
  , hearingThreshold :: !Double
  } deriving (Eq, Show)

defaultSenses :: Senses
defaultSenses = Senses 20 35 0.025

-- | Geometry queries from the observer to the stimulus. Sound transmission
-- is an amplitude multiplier between 0 (blocked) and 1 (clear).
data Occlusion = Occlusion
  { lineOfSight :: Position -> Position -> Bool
  , soundTransmission :: Position -> Position -> Double
  }

clearSpace :: Occlusion
clearSpace = Occlusion (\_ _ -> True) (\_ _ -> 1)

-- | Facts a game makes available to a particular sense. The sound payload
-- describes the audible cue, such as the kind of sound or an approximate
-- location. Its source position is used for attenuation.
data Stimulus fact
  = VisibleAt !Position [Literal fact]
  | AudibleAt !Position !Double [Literal fact]
  deriving (Eq, Show)

data Sense = Heard | Seen
  deriving (Eq, Ord, Show)

data Observation fact = Observation !(Literal fact) !Sense !Double
  deriving (Eq, Show)

observationLiteral :: Observation fact -> Literal fact
observationLiteral (Observation literal _ _) = literal

observationSense :: Observation fact -> Sense
observationSense (Observation _ sense _) = sense

-- | Visual clarity is 1 at the observer and falls linearly to 0 at sight
-- range. Received sound strength is loudness times transmission divided by
-- one plus distance, and uses the same units as the hearing threshold.
observationStrength :: Observation fact -> Double
observationStrength (Observation _ _ strength) = strength

-- | Project world cues to the evidence this observer receives. The result
-- contains the authored literals, sense, and received strength.
perceive :: Senses -> Occlusion -> Position -> [Stimulus fact] -> [Observation fact]
perceive senses geometry observer = concatMap observeStimulus
  where
    observeStimulus (VisibleAt origin facts)
      | let range = sightRange senses
      , validPositive range
      , Just distance <- separation observer origin
      , distance <= range
      , lineOfSight geometry observer origin =
          readings Seen (1 - distance / range) facts
    observeStimulus (AudibleAt origin loudness facts)
      | let range = hearingRange senses
      , let threshold = hearingThreshold senses
      , validPositive range
      , finite threshold && threshold >= 0
      , validPositive loudness
      , Just distance <- separation observer origin
      , distance <= range
      , let transmission = soundTransmission geometry observer origin
      , validPositive transmission
      , let strength = loudness * min 1 transmission / (1 + distance)
      , strength > 0 && strength >= threshold =
          readings Heard strength facts
    observeStimulus _ = []

    readings sense strength = map (\literal -> Observation literal sense strength)

validPositive :: Double -> Bool
validPositive value = finite value && value > 0

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

separation :: Position -> Position -> Maybe Double
separation (Position x1 y1 z1) (Position x2 y2 z2)
  | all finite [dx, dy, dz] =
      Just (if scale == 0 then 0 else scale * sqrt (x * x + y * y + z * z))
  | otherwise = Nothing
  where
    dx = x2 - x1
    dy = y2 - y1
    dz = z2 - z1
    scale = max (abs dx) (max (abs dy) (abs dz))
    x = dx / scale
    y = dy / scale
    z = dz / scale
