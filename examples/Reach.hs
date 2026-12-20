module Main (main) where

import Control.Monad (unless)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Itonami.Mind
import qualified Itonami.Motion as Motion
import System.Exit (die)
import Text.Printf (printf)

data Footing = Floor | Stool deriving (Eq, Ord, Show)
data BookPlace = Shelf | Edge deriving (Eq, Ord, Show)
data Intent = Reach Footing BookPlace | StepUp | AskIvo deriving (Eq, Show)

data Fact
  = StoolRise Int | OnStool | IvoNearby | BookAtEdge | BookInHand
  | ShortBy Footing BookPlace Int
  deriving (Eq, Ord, Show)

data Scene = Scene
  { arm :: Motion.Pose
  , shelfPoint :: Motion.Vec3
  , stoolMillimetres :: Int
  , footing :: Footing
  , bookPlace :: BookPlace
  }

data Beat = Beat (NonEmpty Intent) (Maybe Motion.IKResult)

main :: IO ()
main = either die (mapM_ putStrLn) example

example :: Either String [String]
example = do
  noasArm <- makeArm 1.30
  tallerArm <- makeArm 1.36
  let scene pose depth = Scene pose (Motion.Vec3 0 1.78 depth) 120 Floor Shelf
      firstReach = Reach Floor Shelf
  ordinary <- rehearse "Noa needs the tide almanac" (scene noasArm 0.36)
    [firstReach, StepUp, Reach Stool Shelf] [30, 0]
  taller <- rehearse "Same shelf, a shoulder 6 cm higher" (scene tallerArm 0.36)
    [firstReach] [0]
  nearer <- rehearse "Same reader, the book 6 cm closer" (scene noasArm 0.30)
    [firstReach] [0]
  farther <- rehearse "Same reader, the book farther back" (scene noasArm 0.55)
    [firstReach, AskIvo, Reach Floor Edge] [160, 0]
  pure (intercalate [""] [ordinary, taller, nearer, farther])

rehearse :: String -> Scene -> [Intent] -> [Int] -> Either String [String]
rehearse title scene expectedIntents expectedResiduals = do
  let mind = newMind 12 [Positive (StoolRise (stoolMillimetres scene)), Positive IvoNearby, Negative OnStool, Negative BookAtEdge]
  beats <- play 4 1 scene mind
  let intents = [NonEmpty.head plan | Beat plan _ <- beats]
      residuals = [millimetres (Motion.ikResidual report) | Beat _ (Just report) <- beats]
  unless (intents == expectedIntents && residuals == expectedResiduals)
    (Left (title ++ " produced " ++ show (intents, residuals)))
  pure (title : map describe beats)

play :: Int -> Tick -> Scene -> Mind Fact -> Either String [Beat]
play remaining tick scene mind
  | knows (knowledge mind) (Positive BookInHand) = Right []
  | remaining <= 0 = Left "The reader ran out of attempts."
  | otherwise = case decisionAttempt decision of
      Nothing -> Left "The reader found no plan."
      Just attempt -> do
        let chosen = attemptAction attempt
            plan = fmap actionIntent (reasonPlan (attemptReason attempt))
        (changed, outcome, measurement) <- resolve (actionIntent chosen) scene
        let updated = recordOutcome tick (actionId chosen) outcome mind
        rest <- play (remaining - 1) (tick + 1) changed updated
        pure (Beat plan measurement : rest)
  where
    decision = decide (defaultPolicy {jitterAmplitude = 0}) (DecisionKey 4 "almanac reader" tick)
      [Goal "take the tide almanac" 24 [Positive BookInHand]] opportunities mind

opportunities :: Knowledge Fact -> [Action Fact Intent]
opportunities view = reaches ++ climb ++ ask
  where
    facts = knownLiterals view
    misses here place = [gap | Positive (ShortBy from spot gap) <- facts, from == here, spot == place]
    -- A changed stance or book position gives a fresh reach attempt.
    reaches =
      [ (option (Reach here place))
          {actionRequires = [footingFact here, placeFact place], actionEffects = [Positive BookInHand]}
      | here <- [Floor, Stool], place <- [Shelf, Edge], null (misses here place)
      ]
    groundMisses = misses Floor Shelf
    climb =
      [ (option StepUp)
          {actionRequires = [Positive (StoolRise rise), Negative OnStool], actionEffects = [Positive OnStool]}
      | Positive (StoolRise rise) <- facts
      -- Raising the shoulder by this amount can close at most that much of the gap.
      , any (<= rise + 1) groundMisses
      ]
    ask =
      [ (option AskIvo)
          {actionRequires = [Positive IvoNearby, Negative BookAtEdge], actionEffects = [Positive BookAtEdge], actionCost = 2}
      | not (null groundMisses)
      ]
    option intent = action (intentName intent) intent

footingFact :: Footing -> Literal Fact
footingFact Floor = Negative OnStool
footingFact Stool = Positive OnStool

placeFact :: BookPlace -> Literal Fact
placeFact Shelf = Negative BookAtEdge
placeFact Edge = Positive BookAtEdge

resolve :: Intent -> Scene -> Either String (Scene, Outcome Fact, Maybe Motion.IKResult)
resolve intent scene = case intent of
  StepUp -> Right (scene {footing = Stool}, Succeeded [Positive OnStool], Nothing)
  AskIvo -> Right (scene {bookPlace = Edge}, Succeeded [Positive BookAtEdge], Nothing)
  Reach from place -> do
    unless (from == footing scene && place == bookPlace scene) (Left "The planned and actual reach positions differ.")
    shoulder <- maybe (Left "The rig needs a shoulder.") Right (Motion.localTransform (arm scene) shoulderBone)
    let rise = case from of
          Floor -> 0
          Stool -> fromIntegral (stoolMillimetres scene) / 1000
        base = Motion.addV (Motion.translation shoulder) (Motion.Vec3 0 rise 0)
        pole = Motion.addV base (Motion.Vec3 0.30 0 0)
        target = case place of
          Shelf -> shelfPoint scene
          Edge -> let Motion.Vec3 x y _ = shelfPoint scene in Motion.Vec3 x y 0.25
    posed <- checked (Motion.setLocalTransforms [(shoulderBone, shoulder {Motion.translation = base})] (arm scene))
    (_, report) <- checked (Motion.solveTwoLink (Motion.TwoLink shoulderBone elbowBone handBone) (Motion.IKTarget target pole) posed)
    let outcome
          | touching report = Succeeded [Positive BookInHand]
          | otherwise = Failed [Positive (ShortBy from place (millimetres (Motion.ikResidual report)))]
    pure (scene, outcome, Just report)

makeArm :: Double -> Either String Motion.Pose
makeArm height = Motion.restPose <$> checked (Motion.mkRig
  [ bone shoulderBone Nothing height
  , bone elbowBone (Just shoulderBone) (-0.30)
  , bone handBone (Just elbowBone) (-0.27)
  ])
  where
    bone name parent y = Motion.BoneSpec name parent (Motion.Transform (Motion.Vec3 0 y 0) Motion.identityQ)

shoulderBone, elbowBone, handBone :: Motion.BoneId
shoulderBone = Motion.BoneId "shoulder"
elbowBone = Motion.BoneId "elbow"
handBone = Motion.BoneId "fingertips"

touching :: Motion.IKResult -> Bool
touching report = Motion.ikResidual report <= 0.001

millimetres :: Double -> Int
millimetres metres = round (1000 * metres)

intentName :: Intent -> String
intentName intent = case intent of
  Reach Floor Shelf -> "reach from the floor"
  Reach Stool Shelf -> "reach from the stool"
  Reach Floor Edge -> "reach for the book at the edge"
  Reach Stool Edge -> "reach from the stool to the edge"
  StepUp -> "step onto the stool"
  AskIvo -> "ask Ivo to slide the book forward"

describe :: Beat -> String
describe (Beat plan measurement) = case measurement of
  Nothing -> "  " ++ intercalate " -> " (map intentName (NonEmpty.toList plan))
  Just report -> printf "  %s | hand gap %.1f cm | %s"
    (intentName (NonEmpty.head plan)) (100 * Motion.ikResidual report)
    (if touching report then "book in hand" else "fingertips fall short")

checked :: Show failure => Either failure a -> Either String a
checked = either (Left . show) Right
