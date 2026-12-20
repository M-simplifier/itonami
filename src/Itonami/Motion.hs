-- | Pure character motion on validated, named rigs, using metres, seconds and
-- radians. Author poses with 'mkRig' and 'mkClip', combine them with
-- 'blendLayers', then apply model-space constraints before evaluating 'worldPose'.
module Itonami.Motion
  ( -- * Rigid transforms
    Vec3 (..)
  , zeroV
  , addV
  , subV
  , scaleV
  , dotV
  , crossV
  , lengthV
  , normalizeV
  , lerpV
  , Quaternion
  , quaternion
  , quaternionComponents
  , identityQ
  , axisAngle
  , inverseQ
  , multiplyQ
  , rotateV
  , slerp
  , rotationBetween
  , Transform (..)
  , identityTransform
  , transformPoint
  , composeTransform
  , inverseTransform
  , interpolateTransform
    -- * Rigs and poses
  , BoneId (..)
  , BoneSpec (..)
  , Rig
  , RigError (..)
  , mkRig
  , rigBones
  , boneSpec
  , Pose
  , PoseError (..)
  , restPose
  , poseRig
  , localTransform
  , setLocalTransforms
  , WorldPose
  , worldPose
  , worldTransform
  , worldTransforms
    -- * Animation clips
  , ClipId (..)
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
    -- * Layers and retargeting
  , BoneMask
  , allBones
  , boneMask
  , subtreeMask
  , LayerMode (..)
  , Layer (..)
  , BlendError (..)
  , blendLayers
  , Retarget
  , RetargetError (..)
  , mkRetarget
  , retargetByName
  , retargetPose
    -- * Inverse kinematics and gaze
  , TwoLink (..)
  , IKTarget (..)
  , Reach (..)
  , IKResult (..)
  , SolveError (..)
  , solveTwoLink
  , ContactTarget (..)
  , ContactResult (..)
  , contactFrame
  , captureContact
  , solveContact
  , GazeTarget (..)
  , aimBone
    -- * Action cues
  , VoiceId (..)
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

import Itonami.Motion.Blend
import Itonami.Motion.Clip
import Itonami.Motion.Cue
import Itonami.Motion.Math
import Itonami.Motion.Rig
import Itonami.Motion.Solve
