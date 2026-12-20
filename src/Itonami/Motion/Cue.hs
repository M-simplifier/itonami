-- | Action-relative motion and voice cues for a host game's update loop.
module Itonami.Motion.Cue
  ( VoiceId (..)
  , Cue (..)
  , TimedCue (..)
  , CueTrack
  , CueError (..)
  , mkCueTrack
  , cuesBetween
  , Performance
  , PerformanceError (..)
  , MotionFrame (..)
  , mkPerformance
  , stepPerformance
  ) where

import Control.Monad (foldM, unless)
import Data.Char (isSpace)
import qualified Data.Map.Strict as Map
import Itonami.Motion.Clip
import Itonami.Motion.Math (finite)
import Itonami.Motion.Rig (Pose)

newtype VoiceId = VoiceId String
  deriving (Eq, Ord, Show)

data Cue
  = PlayMotion !ClipId
  | PlayVoice !VoiceId
  | MotionMarker !String
  deriving (Eq, Show)

-- | One cue at an elapsed time in seconds measured from action start.
data TimedCue = TimedCue !Double !Cue
  deriving (Eq, Show)

newtype CueTrack = CueTrack (Map.Map Double [Cue])
  deriving (Eq, Show)

data CueError
  = InvalidCueDuration !Double
  | InvalidCueTime !Double
  | BlankCueName !Cue
  | InvalidPlaybackTime !Double
  | ReversedCueInterval !Double !Double
  deriving (Eq, Show)

-- | Schedule cues over a duration. Cues at the same time retain input order.
mkCueTrack :: Double -> [TimedCue] -> Either CueError CueTrack
mkCueTrack duration cues
  | not (finite duration) || duration < 0 = Left (InvalidCueDuration duration)
  | otherwise = CueTrack . fmap reverse <$> foldM insertCue Map.empty cues
  where
    insertCue track (TimedCue time cue)
      | not (finite time) || time < 0 || time > duration = Left (InvalidCueTime time)
      | all isSpace (cueName cue) = Left (BlankCueName cue)
      | otherwise = Right (Map.insertWith (++) time [cue] track)
    cueName cue = case cue of
      PlayMotion (ClipId name) -> name
      PlayVoice (VoiceId name) -> name
      MotionMarker name -> name

-- | With a previous time, emit cues in @(previous, current]@. With 'Nothing',
-- begin at zero inclusive. Host code supplies a fresh start for each action.
cuesBetween :: Maybe Double -> Double -> CueTrack -> Either CueError [TimedCue]
cuesBetween previous current (CueTrack track) = do
  checkTime current
  later <- case previous of
    Nothing -> pure track
    Just earlier -> do
      checkTime earlier
      unless (earlier <= current) (Left (ReversedCueInterval earlier current))
      pure (snd (Map.split earlier track))
  let (before, exact, _) = Map.splitLookup current later
      elapsed = Map.toAscList before ++ [(current, values) | Just values <- [exact]]
  pure [TimedCue time cue | (time, values) <- elapsed, cue <- values]
  where
    checkTime time = unless (finite time && time >= 0) (Left (InvalidPlaybackTime time))

data Performance = Performance !Clip !CueTrack
  deriving (Eq, Show)

data PerformanceError = PerformanceCueError !CueError | PerformanceClipError !ClipError
  deriving (Eq, Show)

data MotionFrame = MotionFrame
  { framePose :: !Pose
  , frameCues :: ![TimedCue]
  }
  deriving (Eq, Show)

-- | A one-shot clip and the cues triggered during it.
mkPerformance :: Clip -> [TimedCue] -> Either CueError Performance
mkPerformance clip cues = Performance clip <$> mkCueTrack (clipDuration clip) cues

-- | Read the pose at the current elapsed time and report newly reached cues.
-- Sampling after the duration holds the closing pose.
stepPerformance :: Maybe Double -> Double -> Performance -> Either PerformanceError MotionFrame
stepPerformance previous current (Performance clip track) = do
  cues <- either (Left . PerformanceCueError) Right (cuesBetween previous current track)
  pose <- either (Left . PerformanceClipError) Right (sampleClip Clamp current clip)
  pure (MotionFrame pose cues)
