-- | Named clips with independently keyed translation and rotation tracks.
module Itonami.Motion.Clip
  ( ClipId (..)
  , Interpolation (..)
  , Channel (..)
  , Property (..)
  , Clip
  , ClipError (..)
  , mkClip
  , clipId
  , clipDuration
  , Playback (..)
  , sampleClip
  ) where

import Control.Monad (foldM)
import Data.Char (isSpace)
import Data.Fixed (mod')
import qualified Data.Map.Strict as Map
import Itonami.Motion.Math
import Itonami.Motion.Rig

newtype ClipId = ClipId String
  deriving (Eq, Ord, Show)

-- | A held value or interpolation between adjacent values. Rotation tracks
-- use shortest-arc spherical interpolation for 'Linear'.
data Interpolation = Step | Linear
  deriving (Eq, Show)

-- | Timestamped keys in seconds. Each channel has its own timing.
data Channel
  = TranslationKeys !BoneId !Interpolation ![(Double, Vec3)]
  | RotationKeys !BoneId !Interpolation ![(Double, Quaternion)]
  deriving (Eq, Show)

data Property = TranslationProperty | RotationProperty
  deriving (Eq, Show)

data Track a = Track !Interpolation !a !(Map.Map Double a)
  deriving (Eq, Show)

data BoneChannels = BoneChannels !(Maybe (Track Vec3)) !(Maybe (Track Quaternion))
  deriving (Eq, Show)

data Clip = Clip !ClipId !Double !Pose !(Map.Map BoneId BoneChannels)
  deriving (Eq, Show)

data ClipError
  = BlankClipId !ClipId
  | InvalidClipDuration !Double
  | UnknownChannelBone !BoneId
  | RepeatedChannel !BoneId !Property
  | EmptyChannel !BoneId !Property
  | InvalidKeyTime !BoneId !Property !Double
  | KeyTimesNotIncreasing !BoneId !Property !Double !Double
  | NonFiniteTranslationKey !BoneId !Double
  | InvalidSampleTime !Double
  | ClipPoseError !PoseError
  deriving (Eq, Show)

-- | Construct a clip whose keys lie within its duration. A duration of zero
-- gives a static pose, and omitted properties use the bind transform.
mkClip :: Rig -> ClipId -> Double -> [Channel] -> Either ClipError Clip
mkClip rig key@(ClipId name) duration channels
  | all isSpace name = Left (BlankClipId key)
  | not (finite duration) || duration < 0 = Left (InvalidClipDuration duration)
  | otherwise = Clip key duration (restPose rig) <$> foldM insertChannel Map.empty channels
  where
    insertChannel tracks channel = case channel of
      TranslationKeys bone interpolation keys -> do
        BoneChannels existing other <- loadChannels bone tracks
        case existing of
          Just _ -> Left (RepeatedChannel bone TranslationProperty)
          Nothing -> do
            track <- buildTrack duration bone TranslationProperty interpolation finiteV keys
            pure (Map.insert bone (BoneChannels (Just track) other) tracks)
      RotationKeys bone interpolation keys -> do
        BoneChannels other existing <- loadChannels bone tracks
        case existing of
          Just _ -> Left (RepeatedChannel bone RotationProperty)
          Nothing -> do
            track <- buildTrack duration bone RotationProperty interpolation (const True) keys
            pure (Map.insert bone (BoneChannels other (Just track)) tracks)
    loadChannels bone tracks = case boneSpec rig bone of
      Nothing -> Left (UnknownChannelBone bone)
      Just _ -> Right (Map.findWithDefault (BoneChannels Nothing Nothing) bone tracks)

buildTrack :: Double -> BoneId -> Property -> Interpolation -> (a -> Bool) -> [(Double, a)] -> Either ClipError (Track a)
buildTrack duration bone property interpolation validValue keys = case keys of
  [] -> Left (EmptyChannel bone property)
  (_, initial) : _ -> do
    _ <- foldM check Nothing keys
    pure (Track interpolation initial (Map.fromDistinctAscList keys))
  where
    check previous (time, value)
      | not (finite time) || time < 0 || time > duration = Left (InvalidKeyTime bone property time)
      | Just prior <- previous, time <= prior = Left (KeyTimesNotIncreasing bone property prior time)
      | not (validValue value) = Left (NonFiniteTranslationKey bone time)
      | otherwise = Right (Just time)

clipId :: Clip -> ClipId
clipId (Clip name _ _ _) = name

clipDuration :: Clip -> Double
clipDuration (Clip _ duration _ _) = duration

data Playback = Clamp | Loop
  deriving (Eq, Show)

-- | Sample local transforms, holding the first and last value on either side
-- of each track. Clamp uses the nearest clip endpoint. Loop wraps elapsed
-- time into a period, including when scrubbing backwards.
sampleClip :: Playback -> Double -> Clip -> Either ClipError Pose
sampleClip playback time (Clip _ duration base tracks)
  | not (finite time) = Left (InvalidSampleTime time)
  | otherwise = do
      updates <- traverse evaluate (Map.toAscList tracks)
      either (Left . ClipPoseError) Right (setLocalTransforms updates base)
  where
    phase = phaseAt playback duration time
    evaluate (bone, BoneChannels translations rotations) = case localTransform base bone of
      Nothing -> Left (ClipPoseError (UnknownPoseBone bone))
      Just (Transform bindPosition bindRotation) ->
        let position = maybe bindPosition (sampleTrack lerpV phase) translations
            orientation = maybe bindRotation (sampleTrack slerp phase) rotations
         in Right (bone, Transform position orientation)

phaseAt :: Playback -> Double -> Double -> Double
phaseAt Clamp duration time = max 0 (min duration time)
phaseAt Loop duration time
  | duration == 0 = 0
  | 0 <= time && time < duration = time
  -- Exact arithmetic here avoids a quotient overflow for tiny periods.
  | otherwise = fromRational (mod' (toRational time) (toRational duration))

sampleTrack :: (Double -> a -> a -> a) -> Double -> Track a -> a
sampleTrack interpolate time (Track interpolation initial keys) =
  case Map.lookupLE time keys of
    Nothing -> initial
    Just (start, before) -> case interpolation of
      Step -> before
      Linear -> case Map.lookupGT time keys of
        Nothing -> before
        Just (end, after) -> interpolate ((time - start) / (end - start)) before after
