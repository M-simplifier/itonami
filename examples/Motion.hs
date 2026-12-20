module Main (main) where

import Control.Monad (zipWithM)
import Itonami.Motion
import System.Exit (die)
import Text.Printf (printf)

main :: IO ()
main = either die (mapM_ putStrLn) lanternKeeper

lanternKeeper :: Either String [String]
lanternKeeper = do
  rig <- checked (mkRig keeperRig)
  liftClip <- checked $ mkClip rig (ClipId "lift-latch") 1.2
    [TranslationKeys pelvis Linear
      [(0, Vec3 0 0.95 0), (0.35, Vec3 0 0.88 0.10), (0.75, Vec3 0 0.91 0.17), (1.2, Vec3 0 0.91 0.18)]]
  bow <- maybe (Left "The neck rotation was invalid.") Right (axisAngle (Vec3 0 0 1) (-0.18))
  balance <- checked $ mkClip rig (ClipId "balance") 1.2
    [RotationKeys neck Linear [(0, identityQ), (0.45, bow), (1.2, identityQ)]]
  upperBody <- checked (subtreeMask rig neck)
  let rest = restPose rig
  ground <- checked (captureContact rest boot sole)
  performance <- checked (mkPerformance liftClip
    [ TimedCue 0 (PlayMotion (clipId liftClip))
    , TimedCue 0.38 (PlayVoice (VoiceId "there-you-are"))
    , TimedCue 0.55 (MotionMarker "latch-cleared")
    , TimedCue 1.2 (MotionMarker "door-open")
    ])
  let elapsedTimes = [0, 0.24, 0.53, 0.73, 1.19, 1.36]
      previousTimes = Nothing : map Just elapsedTimes
  frames <- zipWithM (poseAt rest performance balance upperBody ground) previousTimes elapsedTimes
  pure
    ( ["The Lantern Keeper", "A keeper leans into a gate latch, keeps one boot planted and looks toward the visitor."]
        ++ frames
    )

poseAt :: Pose -> Performance -> Clip -> BoneMask -> Transform -> Maybe Double -> Double -> Either String String
poseAt rest performance balance upperBody ground previous elapsed = do
  frame <- checked (stepPerformance previous elapsed performance)
  gesture <- checked (sampleClip Clamp elapsed balance)
  mixed <- checked (blendLayers (framePose frame) [Layer (Additive rest) 0.75 upperBody gesture])
  (grounded, contact) <- checked
    (solveContact (TwoLink hip knee boot) (ContactTarget ground sole (Vec3 (-0.2) 0.45 0.45) 1) mixed)
  preReach <- checked (worldPose grounded)
  wrist <- maybe (Left "The hand was missing from the pose.") Right (worldTransform preReach hand)
  let latch = Vec3 0.44 1.35 0.52
      reaching = lerpV (elapsed / 0.45) (translation wrist) latch
  (reached, grip) <- checked
    (solveTwoLink (TwoLink shoulder elbow hand) (IKTarget reaching (Vec3 0.68 1.14 0.22)) grounded)
  looked <- checked (aimBone headBone (Vec3 0 0 1) (GazeTarget (Vec3 (-0.45) 1.62 1.2) 0.85 0.9) reached)
  world <- checked (worldPose looked)
  headWorld <- maybe (Left "The head was missing from the pose.") Right (worldTransform world headBone)
  let gaze = rotateV (rotation headWorld) (Vec3 0 0 1)
      distanceToLatch = lengthV (subV (ikAchievedPoint grip) latch)
      events = concatMap describeCue (frameCues frame)
  pure (printf "%.2fs | boot drift %.4fm | hand to latch %.3fm | gaze %s%s"
    elapsed (contactResidual contact) distanceToLatch (formatDirection gaze) events)

describeCue :: TimedCue -> String
describeCue (TimedCue timestamp event) = printf " | %.2fs %s" timestamp label
  where
    label = case event of
      PlayMotion (ClipId clip) -> clip
      PlayVoice (VoiceId "there-you-are") -> "\"There you are.\""
      PlayVoice (VoiceId voice) -> voice
      MotionMarker name -> name

formatDirection :: Vec3 -> String
formatDirection (Vec3 x y z) = printf "(%+.2f, %+.2f, %+.2f)" x y z

keeperRig :: [BoneSpec]
keeperRig =
  [ bind pelvis Nothing (Vec3 0 0.95 0)
  , bind hip (Just pelvis) (Vec3 (-0.16) (-0.05) 0)
  , bind knee (Just hip) (Vec3 0 (-0.46) 0)
  , bind boot (Just knee) (Vec3 0 (-0.44) 0)
  , bind shoulder (Just pelvis) (Vec3 0.24 0.47 0)
  , bind elbow (Just shoulder) (Vec3 0 (-0.31) 0)
  , bind hand (Just elbow) (Vec3 0 (-0.27) 0)
  , bind neck (Just pelvis) (Vec3 0 0.62 0)
  , bind headBone (Just neck) (Vec3 0 0.12 0)
  ]
  where
    bind bone parent position = BoneSpec bone parent (Transform position identityQ)

pelvis, hip, knee, boot, shoulder, elbow, hand, neck, headBone :: BoneId
pelvis = BoneId "pelvis"
hip = BoneId "left-hip"
knee = BoneId "left-knee"
boot = BoneId "left-boot"
shoulder = BoneId "right-shoulder"
elbow = BoneId "right-elbow"
hand = BoneId "right-hand"
neck = BoneId "neck"
headBone = BoneId "head"

sole :: Vec3
sole = Vec3 0 0 0.06

checked :: Show failure => Either failure a -> Either String a
checked = either (Left . show) Right
