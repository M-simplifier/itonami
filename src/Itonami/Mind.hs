-- | Perception, memory, and bounded utility planning for game characters.
-- Project a world into cues with 'perceive', update the actor with 'observe',
-- then call 'decide' to get an explained intent. Resolve it in your game and
-- return the actor's confirmed facts with 'recordOutcome'.
module Itonami.Mind
  ( -- * Perception
    Literal(..)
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
    -- * Memory and learning
  , Tick
  , Mind
  , newMind
  , observe
  , Outcome(..)
  , recordOutcome
  , Belief(..)
  , BeliefSource(..)
  , beliefs
  , Experience(..)
  , experienceOf
  , estimatedSuccess
  , Knowledge
  , knowledge
  , knows
  , truthOf
  , knownLiterals
    -- * Utility and planning
  , Action(..)
  , action
  , Goal(..)
  , Policy(..)
  , defaultPolicy
  , DecisionKey(..)
  , Reason(..)
  , Attempt(..)
  , Decision(..)
  , decide
  ) where

import Itonami.Mind.Memory
import Itonami.Mind.Perception
import Itonami.Mind.Planning
