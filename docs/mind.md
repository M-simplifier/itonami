# NPC perception and planning with Itonami.Mind

A lookout hears a knock behind a shutter and wants to ring the bell. The cord
is too high. When the shutter opens, the lookout sees a stool and works out a
route that carries it to the bell, steps onto it, and pulls the cord. The same
rules find a crate when its height and visibility make it a suitable platform.

Run [the lookout example](../examples/Lookout.hs) from the package directory.

```sh
runghc -XGHC2021 -isrc examples/Lookout.hs
```

## Give the actor something to sense

Define facts in your game's vocabulary. A `Stimulus` couples a point in the
world with the literals an actor can learn from that point.

```haskell
import Itonami.Mind

data Fact = HeardWater | BankChecked | Tired | SatDown
  deriving (Eq, Ord, Show)

data Intent = InspectBank | Sit
  deriving (Eq, Show)

newScout :: Mind Fact
newScout = newMind 30 [Positive Tired]

hearRiver :: Tick -> Position -> Occlusion -> Mind Fact -> Mind Fact
hearRiver tick position terrain =
  observe tick (perceive defaultSenses terrain position cues)
  where
    cues = [AudibleAt (Position 4 0 0) 1 [Positive HeardWater]]
```

Use `VisibleAt` for visual cues and `AudibleAt` for sounds. `Occlusion` takes
your line-of-sight query and a sound transmission query. `clearSpace` is useful
in open terrain. Sight checks range and line of sight. Hearing checks range and
threshold after multiplying loudness by transmission and dividing by one plus
distance. A thick wall can entirely block sight while still transmitting sound.
The sound payload might tell the actor that they heard water or that it came
from the east.

Project objects into cue facts at the boundary with your game. Keep each
actor's `Mind` separate. Pass information to another actor through a cue they can
receive, such as a visible gesture or an audible call. The position supplied to
`AudibleAt` is used in the sensory calculation. The resulting observation
carries the cue literal, sense, and received strength.

`newMind` takes a retention period in ticks and initial beliefs. Call `observe`
with an empty list to advance time without new evidence. Sensed or confirmed
facts are retained through the last tick of the period. An initial fact
persists until revised by evidence. Recent evidence takes precedence. At equal
ticks confirmed outcomes outrank sight and sight outranks hearing. Within the
same sense stronger evidence wins. An exact conflict is inconclusive.

If the scout never saw a crossing, its existence is unknown. The scout must
see an empty bank or receive another cue to know `Negative CrossingHere` in
a game with such a fact. Use `truthOf` for the difference between `Just True`,
`Just False`, and `Nothing`. Use `beliefs` to inspect the retained source and
timestamp.

## Author goals and actions

Set each goal's value using the actor's current needs. Craft preconditions and
effects out of the same facts used for perception. These two actions let a
scout follow a noise or rest.

```haskell
scoutDecision
  :: Double -> Double -> Mind Fact -> Decision Fact Intent
scoutDecision curiosity fatigue =
  decide defaultPolicy (DecisionKey 71 "river scout" 0) goals options
  where
    goals =
      [ Goal "check the bank" curiosity [Positive BankChecked]
      , Goal "rest" fatigue [Positive SatDown]
      ]
    options _ =
      [ (action "inspect bank" InspectBank)
          { actionRequires = [Positive HeardWater]
          , actionEffects = [Positive BankChecked]
          , actionCost = 2
          }
      , (action "sit" Sit)
          { actionRequires = [Positive Tired]
          , actionEffects = [Positive SatDown, Negative Tired]
          }
      ]
```

An action has a stable ID, an intent for the game, a cost, and the facts it
requires and predicts. `action` starts with unit cost. Give grounded actions
different IDs, such as `"climb stool"` and `"climb crate"`, so their experience
and jitter are independent. Assign each goal its own name. An ambiguous
duplicate ID or goal name is excluded from the corresponding list.

For objects discovered as the game changes, generate actions from
`knownLiterals view`. The action function receives the actor's current or
projected knowledge at each explored state. Keep it a function of actor
knowledge and rules the actor can use. In the lookout example every visible
platform can be carried and stood on. A pull action becomes an option when the
cord height is within the actor's reach plus the platform height. Its
preconditions still require that the actor stand on that platform. A placement
effect can satisfy the climbing precondition, which can in turn satisfy the
pulling precondition.

## Read the decision and resolve its first step

`decisionAttempt` gives the chosen action and its `attemptReason`. A reason
contains the goal, a nonempty plan, the success estimate, cost, jitter, and
final score. `rankedReasons` includes the plans found during search, including
plans with scores below zero. You can show the winning steps or compare costs
with the alternatives. Send `actionIntent (attemptAction attempt)` to your
simulation, then record what happened.

```haskell
resolveScout
  :: Tick
  -> (Intent -> Outcome Fact)
  -> Attempt Fact Intent
  -> Mind Fact
  -> Mind Fact
resolveScout tick resolve attempt =
  recordOutcome tick (actionId option) (resolve (actionIntent option))
  where
    option = attemptAction attempt
```

For example, the resolver can return `Succeeded [Positive BankChecked]` after
the scout visits the bank, or `Failed []` if the path collapsed on the way.
Either result can include verified facts. The planner's effects stay in its
search projection. Replan from your next sensory update and the result of the
first action. Submit outcomes once, at the tick the actor receives them, and
call `observe` and `recordOutcome` in nondecreasing tick order.

## Tune the search budget and utility

The planner explores a bounded search in order of plan length. Set
`maxPlanDepth` and `maxProjectedStates` in `Policy`. The latter limits the
number of admitted hypothetical states, recorded as `projectedStates` in the
decision. Action generators return finite lists. A path stops expanding a
particular goal once it reaches that goal, and a projected path cannot revisit
an ancestor's knowledge. Already satisfied goals need no action. Use a larger
budget for larger action spaces and check the selected plans against your
game's normal scenes.

The score is goal value multiplied by estimated plan success, minus total
cost, plus jitter. The plan estimate multiplies the estimates for its steps as
if they were independent. With no attempts, an action's estimate is 75%.
Reports update that estimate using a prior equivalent to three successes and
one failure. The actor idles when no found plan has a positive score. Costs
must be finite and nonnegative. Goal values must be finite and positive.

Set `jitterAmplitude` to zero to compare utilities directly. For a little
variation, keep the world seed and actor label stable and choose how frequently
the decision epoch changes. The same key, goal name, and ordered action IDs
produce the same jitter even when the action list is reordered. Sharing the
world seed still lets two actor labels produce different preferences.
