module MindSpec (tests) where

import qualified Data.List.NonEmpty as NonEmpty

import Itonami.Mind

tests :: [(String, Bool)]
tests =
  [ ("mind / sight respects range and occlusion", sightIsLocal)
  , ("mind / hearing falls with distance and transmission", hearingIsLocal)
  , ("mind / invalid cues are rejected and large finite distances work", malformedPerception)
  , ("mind / hearing supplies the authored cue and no occluded facts", hiddenFactsStayHidden)
  , ("mind / equal-strength contradictory evidence is inconclusive", conflictIsUnknown)
  , ("mind / evidence ranks by recency, sense, and strength", evidencePrecedence)
  , ("mind / recall expires evidence and ignores stale input", expiringMemory)
  , ("mind / unknown and negative preconditions differ", requiresKnownFalse)
  , ("mind / outcome learning changes the next choice for one actor", learnsFromAttempts)
  , ("mind / goal value changes the choice as needs change", choosesForCurrentNeeds)
  , ("mind / jitter survives reordering and unrelated options", jitterHasStableKeys)
  , ("mind / visible geometry changes which plan can reach a bell", discoversReachableSupport)
  , ("mind / each resolver report changes the next planned step", replansFromConfirmedFacts)
  , ("mind / search obeys depth and projection limits", boundedSearch)
  , ("mind / removing a barrier is a valid projected effect", supportsNegativeEffects)
  , ("mind / repeated states and malformed actions do not expand", rejectsCyclesAndBadInputs)
  ]

data Fact
  = Footprints | TideKnock | BellRung | CheckedShore | Rested | Jammed
  | BellHeight Int | SupportHeight String Int | BelowBell String | StandingOn String
  deriving (Eq, Ord, Show)

observer :: Position
observer = Position 0 0 0

at :: Double -> Position
at x = Position x 0 0

wall :: Occlusion
wall = Occlusion (\_ (Position x _ _) -> x >= 0)
                 (\_ (Position x _ _) -> if x >= 0 then 1 else 0.25)

sensor :: Senses
sensor = Senses 5 5 0.12

learned :: [Stimulus Fact] -> [Literal Fact]
learned = map observationLiteral . perceive sensor wall observer

sightIsLocal :: Bool
sightIsLocal =
  learned [visible 5 Footprints, visible (-1) BellRung, visible 6 CheckedShore]
    == [Positive Footprints]
  where
    visible x fact = VisibleAt (at x) [Positive fact]

hearingIsLocal :: Bool
hearingIsLocal =
  map observationLiteral heard == [Positive TideKnock]
    && map observationSense heard == [Heard]
    && map observationStrength heard == [0.125]
    && null (perceive sensor silent observer [AudibleAt observer 20 [Positive TideKnock]])
  where
    heard = perceive sensor wall observer
      [ AudibleAt (at (-1)) 1 [Positive TideKnock]
      , AudibleAt (at (-2)) 1 [Positive BellRung]
      , AudibleAt (at 6) 100 [Positive CheckedShore]
      ]
    silent = clearSpace { soundTransmission = \_ _ -> 0 }

malformedPerception :: Bool
malformedPerception =
  learned
    [ VisibleAt (at (0 / 0)) [Positive Footprints]
    , AudibleAt observer (1 / 0) [Positive TideKnock]
    , AudibleAt observer (-1) [Positive BellRung]
    ] == []
  && map observationLiteral distant == [Positive Footprints]
  && null (perceive (sensor { hearingThreshold = 0 / 0 }) clearSpace observer
           [AudibleAt observer 10 [Positive TideKnock]])
  where
    distant = perceive (sensor { sightRange = 3e200 }) clearSpace (at (-1e200))
      [VisibleAt (at 1e200) [Positive Footprints]]

hiddenFactsStayHidden :: Bool
hiddenFactsStayHidden =
  let first = evidenceOf (SupportHeight "chair" 60)
      second = evidenceOf BellRung
  in first == second
      && knownLiterals (knowledge first) == [Positive TideKnock]
  where
    evidenceOf hidden = observe 1 (perceive sensor wall observer
      [VisibleAt (at (-1)) [Positive hidden], AudibleAt (at (-1)) 1 [Positive TideKnock]])
      blank

conflictIsUnknown :: Bool
conflictIsUnknown =
  truthOf (knowledge forward) Footprints == Nothing
    && forward == backward
  where
    both = atObserver [Positive Footprints, Negative Footprints]
    forward = observe 2 both blank
    backward = observe 2 (reverse both) blank

evidencePrecedence :: Bool
evidencePrecedence =
  truthOf (knowledge afterSight) BellRung == Just False
    && truthOf (knowledge afterNewSound) BellRung == Just True
    && truthOf (knowledge afterOutcome) BellRung == Just False
    && truthOf (knowledge afterAnotherSight) BellRung == Just False
    && truthOf (knowledge strongerSight) BellRung == Just True
  where
    sound = perceive sensor wall observer [AudibleAt (at 1) 3 [Positive BellRung]]
    sight = atObserver [Negative BellRung]
    afterSight = observe 1 (sight ++ sound) blank
    afterNewSound = observe 2 sound afterSight
    afterOutcome = recordOutcome 2 "listen" (Succeeded [Negative BellRung]) afterNewSound
    afterAnotherSight = observe 2 (atObserver [Positive BellRung]) afterOutcome
    strongerSight = observe 2 (perceive sensor wall observer
      [VisibleAt (at 1) [Negative BellRung], VisibleAt observer [Positive BellRung]]) blank

expiringMemory :: Bool
expiringMemory =
  knows (knowledge within) (Positive Footprints)
    && truthOf (knowledge expired) Footprints == Nothing
    && knows (knowledge expired) (Negative Jammed)
    && observe 3 (atObserver [Positive Footprints]) expired == expired
    && recordOutcome 3 "check" (Succeeded [Positive Footprints]) expired == expired
  where
    initial = observe 2 (atObserver [Positive Footprints]) (newMind 2 [Negative Jammed])
    within = observe 4 [] initial
    expired = observe 5 [] within

requiresKnownFalse :: Bool
requiresKnownFalse =
  chosenId (choose blank) == Nothing
    && chosenId (choose (observe 1 (atObserver [Negative Jammed]) blank)) == Just "ring"
  where
    choose = decide quiet key [bellGoal]
      (const [withFacts "ring" [Negative Jammed] [Positive BellRung]])

learnsFromAttempts :: Bool
learnsFromAttempts =
  chosenId (choose blank) == Just "pull rope"
    && chosenId (choose tried) == Just "strike bell"
    && truthOf (knowledge tried) BellRung == Nothing
    && experienceOf "pull rope" tried == Experience 0 1
    && estimatedSuccess "pull rope" tried < estimatedSuccess "pull rope" blank
    && experienceOf "pull rope" freshActor == Experience 0 0
    && chosenId (choose freshActor) == Just "pull rope"
    && chosenId (choose finished) == Nothing
    && experienceOf "strike bell" finished == Experience 1 0
    && estimatedSuccess "strike bell" finished > estimatedSuccess "strike bell" blank
  where
    freshActor = observe 1 [] blank
    choose = decide quiet key [bellGoal] (const
      [ withFacts "pull rope" [] [Positive BellRung]
      , (withFacts "strike bell" [] [Positive BellRung]) { actionCost = 1.1 }
      ])
    tried = recordOutcome 1 "pull rope" (Failed []) blank
    finished = recordOutcome 2 "strike bell" (Succeeded [Positive BellRung]) tried

choosesForCurrentNeeds :: Bool
choosesForCurrentNeeds =
  chosenId (choose 9 3) == Just "walk to shore"
    && chosenId (choose 3 9) == Just "sit down"
    && chosenId (choose 1 1) == Nothing
  where
    choose curiosity fatigue = decide quiet key
      [ Goal "check sound" curiosity [Positive CheckedShore]
      , Goal "rest" fatigue [Positive Rested]
      ]
      (const [withFacts "walk to shore" [] [Positive CheckedShore],
              withFacts "sit down" [] [Positive Rested]])
      blank

jitterHasStableKeys :: Bool
jitterHasStableKeys =
  rankedReasons original == rankedReasons reordered
    && jitterFor "ring" original == jitterFor "ring" extended
    && jitterFor "ring" original /= Nothing
    && jitterFor "ring" original /= jitterFor "ring" anotherActor
    && all (\reason -> abs (reasonJitter reason) <= 0.3) (rankedReasons extended)
  where
    goals = [bellGoal, Goal "rest" 5 [Positive Rested]]
    actions = [withFacts "ring" [] [Positive BellRung], withFacts "rest" [] [Positive Rested]]
    spare = (withFacts "other ring" [] [Positive BellRung]) { actionCost = 3 }
    choose seed wants options = decide (quiet { jitterAmplitude = 0.3 }) seed wants
      (const options) blank
    original = choose key goals actions
    reordered = choose key (reverse goals) (reverse actions)
    extended = choose key goals (spare : actions)
    anotherActor = choose (DecisionKey 234 "other actor" 1) goals actions

    jitterFor name decision =
      case [reasonJitter reason | reason <- rankedReasons decision,
              map actionId (NonEmpty.toList (reasonPlan reason)) == [name]] of
        [noise] -> Just noise
        _ -> Nothing

discoversReachableSupport :: Bool
discoversReachableSupport =
  chosenId (plan quiet (scene wall 15 135)) == Nothing
    && chosenPlan (plan quiet (scene clearSpace 15 135)) == stoolPlan
    && chosenPlan (plan quiet (scene wall 45 135)) ==
          ["fetch crate", "stand on crate", "ring from crate"]
    && chosenPlan (plan quiet (scene wall 15 95)) == ["ring from ground"]
    && chosenPlan (plan quiet stillRemembers) == stoolPlan
    && chosenId (plan quiet forgot) == Nothing
    && truthOf (knowledge (scene clearSpace 15 135)) (BelowBell "stool") == Nothing
  where
    stoolPlan = ["fetch stool", "stand on stool", "ring from stool"]
    stillRemembers = observe 2 (atObserver [Positive (BellHeight 135)]) (scene clearSpace 15 135)
    forgot = observe 6 (atObserver [Positive (BellHeight 135)]) stillRemembers

replansFromConfirmedFacts :: Bool
replansFromConfirmedFacts =
  chosenId (plan quiet initial) == Just "fetch stool"
    && chosenId (plan quiet slipped) == Just "fetch stool"
    && chosenId (plan quiet fetched) == Just "stand on stool"
    && chosenPlan (plan quiet climbing) == ["ring from stool"]
    && chosenId (plan quiet rang) == Nothing
  where
    initial = scene clearSpace 15 135
    slipped = recordOutcome 2 "fetch stool" (Failed []) initial
    fetched = recordOutcome 3 "fetch stool" (Succeeded [Positive (BelowBell "stool")]) slipped
    climbing = recordOutcome 4 "stand on stool" (Succeeded [Positive (StandingOn "stool")]) fetched
    rang = recordOutcome 5 "ring from stool" (Succeeded [Positive BellRung]) climbing

boundedSearch :: Bool
boundedSearch =
  chosenId tooShallow == Nothing
    && chosenId justDeepEnough == Just "fetch stool"
    && projectedStates onlyOne == 1
    && chosenId onlyOne == Nothing
    && projectedStates disabled == 0
  where
    here = scene clearSpace 15 135
    tooShallow = plan (quiet { maxPlanDepth = 2 }) here
    justDeepEnough = plan (quiet { maxPlanDepth = 3 }) here
    onlyOne = plan (quiet { maxProjectedStates = 1 }) here
    disabled = plan (quiet { maxProjectedStates = -1 }) here

supportsNegativeEffects :: Bool
supportsNegativeEffects =
  chosenPlan (decide quiet key [bellGoal] options (newMind 4 [Positive Jammed]))
    == ["unjam", "ring"]
  where
    options _ =
      [withFacts "unjam" [Positive Jammed] [Negative Jammed],
       withFacts "ring" [Negative Jammed] [Positive BellRung]]

rejectsCyclesAndBadInputs :: Bool
rejectsCyclesAndBadInputs =
  chosenId decision == Nothing && projectedStates decision == 1
  where
    policy = quiet { maxPlanDepth = 200, maxProjectedStates = 100 }
    options _ =
      [ withFacts "jam" [Negative Jammed] [Positive Jammed]
      , withFacts "unjam" [Positive Jammed] [Negative Jammed]
      , withFacts "duplicate" [] [Positive BellRung]
      , withFacts "duplicate" [] [Positive Footprints]
      , withFacts "contradictory" [] [Positive BellRung, Negative BellRung]
      , (withFacts "infinite cost" [] [Positive BellRung]) { actionCost = 1 / 0 }
      , (withFacts "negative cost" [] [Positive BellRung]) { actionCost = -1 }
      ]
    invalidGoal = Goal "invalid" (0 / 0) [Positive Jammed]
    decision = decide policy key [bellGoal, invalidGoal] options (newMind 4 [Negative Jammed])

key :: DecisionKey
key = DecisionKey 234 "lookout" 1

blank :: Mind Fact
blank = newMind 4 []

quiet :: Policy
quiet = defaultPolicy { jitterAmplitude = 0 }

bellGoal :: Goal Fact
bellGoal = Goal "ring bell" 18 [Positive BellRung]

atObserver :: [Literal Fact] -> [Observation Fact]
atObserver facts = perceive sensor clearSpace observer [VisibleAt observer facts]

chosenId :: Decision fact intent -> Maybe String
chosenId = fmap (actionId . attemptAction) . decisionAttempt

chosenPlan :: Decision fact intent -> [String]
chosenPlan = maybe [] (map actionId . NonEmpty.toList . reasonPlan . attemptReason) . decisionAttempt

withFacts :: String -> [Literal fact] -> [Literal fact] -> Action fact String
withFacts name preconditions effects =
  (action name name) { actionRequires = preconditions, actionEffects = effects }

plan :: Policy -> Mind Fact -> Decision Fact String
plan policy = decide policy key [bellGoal] opportunities

scene :: Occlusion -> Int -> Int -> Mind Fact
scene geometry crateHeight bellHeight = observe 1 (perceive sensor geometry observer cues) blank
  where
    cues =
      [ VisibleAt (at 3) [Positive (BellHeight bellHeight)]
      , VisibleAt (at (-2)) [Positive (SupportHeight "stool" 50)]
      , VisibleAt (at 2) [Positive (SupportHeight "crate" crateHeight)]
      ]

opportunities :: Knowledge Fact -> [Action Fact String]
opportunities view = feet ++ climb ++ ring
  where
    facts = knownLiterals view
    platforms = [(item, rise) | Positive (SupportHeight item rise) <- facts]
    heights = [height | Positive (BellHeight height) <- facts]
    feet =
      [withFacts ("fetch " ++ item) [Positive (SupportHeight item rise)] [Positive (BelowBell item)]
      | (item, rise) <- platforms]
    climb =
      [withFacts ("stand on " ++ item) [Positive (BelowBell item)] [Positive (StandingOn item)]
      | (item, _) <- platforms]
    ring =
      [withFacts "ring from ground" [Positive (BellHeight height)] [Positive BellRung]
      | height <- heights, height <= 100]
      ++
      [withFacts ("ring from " ++ item)
        [Positive (BellHeight height), Positive (SupportHeight item rise), Positive (StandingOn item)]
        [Positive BellRung]
      | (item, rise) <- platforms
      , height <- heights
      , height <= 100 + rise
      , knows view (Positive (StandingOn item))]
