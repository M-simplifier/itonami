module Main (main) where

import Data.List (find, intercalate)
import qualified Data.List.NonEmpty as NonEmpty
import System.Exit (exitFailure)
import Text.Printf (printf)

import Itonami.Mind

data Fact
  = Knocking
  | CordHeight Int
  | PlatformTop String Int
  | UnderBell String
  | OnGround
  | StandingOn String
  | BellRung
  deriving (Eq, Ord, Show)

data Intent = CarryToBell String | StepOnto String | StepDown String | PullCord (Maybe String)
  deriving (Eq, Show)

data Platform = Platform
  { platformName :: String
  , platformPosition :: Position
  , platformHeight :: Int
  }

data Yard = Yard
  { shutterOpen :: Bool
  , platforms :: [Platform]
  , cordHeight :: Int
  , placedPlatform :: Maybe String
  , standingPlatform :: Maybe String
  , bellRung :: Bool
  }

groundReach :: Int
groundReach = 100

main :: IO ()
main = do
  let yard = Yard False
        [ Platform "stool" (Position (-2) 0 0) 50
        , Platform "crate" (Position 2 0 0) 20
        ]
        140 Nothing Nothing False
      initial = newMind 8 [Positive OnGround]
      behindShutter = lookAround 1 yard initial
  if knows (knowledge behindShutter) (Positive Knocking)
    then putStrLn "The lookout hears knocking beyond the shutter."
    else putStrLn "The lookout hears nothing."
  showPlan (choose behindShutter)

  putStrLn "\nThe shutter opens and the lookout sees a stool."
  let openYard = yard { shutterOpen = True }
      afterSight = lookAround 2 openYard behindShutter
  showPlan (choose afterSight)
  finished <- play 3 2 openYard afterSight
  if bellRung finished then putStrLn "The bell sounds." else exitFailure

  putStrLn "\nWith the shutter closed and a taller crate in view, the lookout finds a different route."
  let uprightCrate = yard
        { platforms = [Platform "crate" (Position 2 0 0) 45] }
  showPlan (choose (lookAround 1 uprightCrate initial))

lookAround :: Tick -> Yard -> Mind Fact -> Mind Fact
lookAround tick yard = observe tick (perceive defaultSenses geometry (Position 0 0 0) cues)
  where
    geometry = Occlusion
      (\_ (Position x _ _) -> shutterOpen yard || x >= 0)
      (\_ (Position x _ _) -> if shutterOpen yard || x >= 0 then 1 else 0.25)
    cues =
      [ VisibleAt (Position 4 0 0) [Positive (CordHeight (cordHeight yard))]
      , AudibleAt (Position (-3) 0 0) 1 [Positive Knocking]
      ] ++ map platformCue (platforms yard)
    platformCue platform = VisibleAt (platformPosition platform)
      [Positive (PlatformTop (platformName platform) (platformHeight platform))]

choose :: Mind Fact -> Decision Fact Intent
choose mind = decide policy (DecisionKey 765 "harbor lookout" 1) needs opportunities mind
  where
    policy = defaultPolicy { jitterAmplitude = 0 }
    needs =
      [Goal "answer the knocking with the bell" 24 [Positive BellRung]
      | knows (knowledge mind) (Positive Knocking)]

opportunities :: Knowledge Fact -> [Action Fact Intent]
opportunities view = carry ++ climb ++ descend ++ ring
  where
    facts = knownLiterals view
    supports = [(name, height) | Positive (PlatformTop name height) <- facts]
    targets = [height | Positive (CordHeight height) <- facts]
    carry =
      [(action ("carry " ++ name) (CarryToBell name))
        { actionRequires = [Positive OnGround, Positive (PlatformTop name top)]
        , actionEffects = Positive (UnderBell name) :
            [Negative (UnderBell other) | (other, _) <- supports, other /= name]
        }
      | (name, top) <- supports]
    climb =
      [(action ("step onto " ++ name) (StepOnto name))
        { actionRequires = [Positive OnGround, Positive (UnderBell name)]
        , actionEffects = [Negative OnGround, Positive (StandingOn name)]
        }
      | (name, _) <- supports]
    descend =
      [(action ("step down from " ++ name) (StepDown name))
        { actionRequires = [Positive (StandingOn name)]
        , actionEffects = [Positive OnGround, Negative (StandingOn name)]
        }
      | (name, _) <- supports]
    ring =
      [(action "pull from the ground" (PullCord Nothing))
        { actionRequires = [Positive OnGround, Positive (CordHeight height)]
        , actionEffects = [Positive BellRung]
        }
      | height <- targets, height <= groundReach]
      ++
      [(action ("pull from " ++ name) (PullCord (Just name)))
        { actionRequires =
            [Positive (CordHeight height), Positive (PlatformTop name top), Positive (StandingOn name)]
        , actionEffects = [Positive BellRung]
        }
      | height <- targets
      , (name, top) <- supports
      , height <= groundReach + top]

play :: Int -> Tick -> Yard -> Mind Fact -> IO Yard
play turns tick yard mind
  | turns <= 0 || bellRung yard = pure yard
  | otherwise = case decisionAttempt (choose mind) of
      Nothing -> pure yard
      Just attempt -> do
        let chosen = attemptAction attempt
            (nextYard, result) = resolve (actionIntent chosen) yard
            nextMind = recordOutcome tick (actionId chosen) result mind
        putStrLn ("The lookout attempts to " ++ actionId chosen ++ ".")
        play (turns - 1) (tick + 1) nextYard nextMind

resolve :: Intent -> Yard -> (Yard, Outcome Fact)
resolve intent yard = case intent of
  CarryToBell name
    | Just _ <- physicalPlatform name
    , Nothing <- standingPlatform yard ->
        (yard { placedPlatform = Just name }, Succeeded (replace UnderBell (placedPlatform yard) name))
  StepOnto name
    | placedPlatform yard == Just name
    , Nothing <- standingPlatform yard ->
        (yard { standingPlatform = Just name }, Succeeded [Negative OnGround, Positive (StandingOn name)])
  StepDown name
    | standingPlatform yard == Just name ->
        (yard { standingPlatform = Nothing }, Succeeded [Positive OnGround, Negative (StandingOn name)])
  PullCord foothold
    | foothold == standingPlatform yard
    , groundReach + rise foothold >= cordHeight yard ->
        (yard { bellRung = True }, Succeeded [Positive BellRung])
  _ -> (yard, Failed [])
  where
    physicalPlatform name = find ((== name) . platformName) (platforms yard)
    rise foothold = maybe 0 platformHeight (foothold >>= physicalPlatform)
    replace fact old name = Positive (fact name) :
      [Negative (fact previous) | Just previous <- [old], previous /= name]

showPlan :: Decision Fact Intent -> IO ()
showPlan decision = case decisionAttempt decision of
  Nothing -> putStrLn "The lookout finds no route to the bell."
  Just attempt -> do
    let reason = attemptReason attempt
        steps = map actionId (NonEmpty.toList (reasonPlan reason))
    putStrLn (intercalate " -> " steps)
    printf "Estimated success %.0f%%. Utility %.2f.\n"
      (100 * reasonSuccessEstimate reason) (reasonScore reason)
