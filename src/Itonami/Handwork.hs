-- | A single prop, its work progress and the hands touching it on one clock.
-- Compile once with 'plan', then seek in either direction with 'sample'.
-- Distances are in metres, times in seconds. See @examples/Handwork.hs@.
module Itonami.Handwork
  ( Step (..)
  , Plan
  , PlanError (..)
  , plan
  , duration
  , Phase (..)
  , Frame
  , sample
  , phase
  , objectPose
  , progress
  , holders
  , grips
  , Grip
  , gripHand
  , gripPoint
  , gripWeight
  , holding
  , Reach (..)
  , MeetError (..)
  , meet
  ) where

import qualified Data.Map.Strict as Map
import qualified Itonami.Motion.Math as M

-- | The first argument is a positive duration except for 'WaitUntil'.
-- Give each hand its own key, for example @(resident, side)@.
data Step hand
  = Pick !Double hand !M.Vec3          -- ^ Reach a stationary prop at a prop-local point.
  | Move !Double !M.Transform         -- ^ Carry to a world pose.
  | Work !Double !Double              -- ^ Advance to an absolute fraction, even on a support.
  | WorkTo !Double !M.Transform !Double -- ^ Carry and work together.
  | Hold !Double                      -- ^ Pause in the current state.
  | WaitUntil !Double                 -- ^ Wait until this time since plan start, if still ahead.
  | Pass !Double hand !M.Vec3          -- ^ Another hand joins at its own local point, then takes over.
  | Place !Double                     -- ^ Release onto a support at the current pose and withdraw.
  deriving (Eq, Show)

-- | Step indices start at zero. A clock may run out of precision even
-- when the requested duration itself is finite and positive.
data PlanError
  = InvalidInitialPose
  | InvalidTarget !Int
  | InvalidTime !Int
  | InvalidProgress !Int
  | AlreadyHeld !Int
  | NotHeld !Int
  | SameHand !Int
  deriving (Eq, Show)

data Phase = Taking | Moving | Working | Waiting | Passing | Placing | Finished
  deriving (Eq, Show)

data Socket h = Socket h !M.Vec3
data Contact h = Closing !(Socket h) | Firm !(Socket h) | Opening !(Socket h)
data State h = State !M.Transform !Double !(Maybe (Socket h))
data Interval h = Interval !Double !Phase !(State h) !(State h) ![Contact h]

-- | A validated, immutable timeline indexed by exclusive end time.
data Plan h = Plan !Double !(Map.Map Double (Interval h)) !(State h)

duration :: Plan h -> Double
duration (Plan seconds _ _) = seconds

-- | Compile in linear time. Starts unheld at zero progress. Ending while
-- held is allowed. Progress never resets mid-plan.
plan :: Eq h => M.Transform -> [Step h] -> Either PlanError (Plan h)
plan initial steps
  | not (validPoint (M.translation initial)) = Left InvalidInitialPose
  | otherwise = go 0 0 (State initial 0 Nothing) [] steps
  where
    go !_ !t state acc [] = Right (Plan t (Map.fromDistinctAscList (reverse acc)) state)
    go !i !t state@(State pose done hand) acc (step : rest) =
      case step of
        Pick dt who local
          | not (validPoint local) -> Left (InvalidTarget i)
          | Just _ <- hand -> Left (AlreadyHeld i)
          | otherwise ->
              let socket = Socket who local
               in advance dt Taking (State pose done (Just socket)) [Closing socket]
        Move dt target -> carry dt Moving target done
        Work dt goal -> advance dt Working (State pose goal hand) steady
        WorkTo dt target goal -> carry dt Working target goal
        Hold dt -> advance dt Waiting state steady
        WaitUntil deadline
          | not (M.finite deadline) || deadline < 0 -> Left (InvalidTime i)
          | deadline <= t -> next t state acc
          | otherwise -> next deadline state ((deadline, Interval t Waiting state state steady) : acc)
        Pass dt who local
          | not (validPoint local) -> Left (InvalidTarget i)
          | Nothing <- hand -> Left (NotHeld i)
          | Just old@(Socket giver _) <- hand ->
              let new = Socket who local
                  end = t + dt
                  third = (end - t) / 3
                  a = t + third
                  b = t + 2 * third
                  part start contacts = Interval start Passing state state contacts
               in if giver == who then Left (SameHand i)
                  else if not (M.finite end && t < a && a < b && b < end) then Left (InvalidTime i)
                  else next end (State pose done (Just new))
                    ((end, part b [Opening old, Firm new])
                    : (b, part a [Firm old, Firm new])
                    : (a, part t [Firm old, Closing new]) : acc)
        Place dt -> case hand of
          Nothing -> Left (NotHeld i)
          Just old -> advance dt Placing (State pose done Nothing) [Opening old]
      where
        next end result spans = go (i + 1) end result spans rest
        steady = firm hand
        carry dt kind target goal = case hand of
          Nothing -> Left (NotHeld i)
          Just _ -> advance dt kind (State target goal hand) steady
        advance dt kind target@(State goalPose goal _) contacts
          | not (M.finite end && t < end) = Left (InvalidTime i)
          | not (validPoint (M.translation goalPose)) = Left (InvalidTarget i)
          | not (done <= goal && goal <= 1) = Left (InvalidProgress i)
          | otherwise = next end target ((end, Interval t kind state target contacts) : acc)
          where end = t + dt

firm :: Maybe (Socket h) -> [Contact h]
firm = maybe [] (\socket -> [Firm socket])

-- | One world-space target. Blend the free hand toward 'gripPoint' by
-- 'gripWeight'. Only 'holding' indicates responsibility for the prop.
data Grip h = Grip
  { gripHand :: h
  , gripPoint :: !M.Vec3
  , gripWeight :: !Double
  , holding :: !Bool
  } deriving (Eq, Show)

-- | Draw 'objectPose' once, including while both hands hold it.
data Frame h = Frame
  { phase :: !Phase
  , objectPose :: !M.Transform
  , progress :: !Double
  , grips :: ![Grip h]
  } deriving (Eq, Show)

-- | Giver first during shared contact.
holders :: Frame h -> [h]
holders frame = [gripHand g | g <- grips frame, holding g]

-- | O(log n) random access. Exact boundaries belong to the next phase.
-- Negative times and NaN select the start. Times at or past the end
-- return the final pose, progress and any remaining firm grip.
sample :: Double -> Plan h -> Frame h
sample seconds (Plan _ intervals (State final done hand)) =
  case Map.lookupGT t intervals of
    Nothing -> frame Finished final done 1 (firm hand)
    Just (end, Interval start kind (State p x _) (State q y _) contacts) ->
      let u = (t - start) / (end - start)
          s = min 1 (u * u * (3 - 2 * u))
          pose = if p == q then p else M.interpolateTransform s p q
       in frame kind pose (min y (x + s * (y - x))) s contacts
  where
    t = if seconds > 0 then seconds else 0
    frame kind pose amount s contacts = Frame kind pose amount (map grip contacts)
      where
        grip (Closing socket) = target socket s False
        grip (Firm socket) = target socket 1 True
        grip (Opening socket) = target socket (1 - s) False
        target (Socket who local) = Grip who (M.transformPoint pose local)

-- | Shoulder in world space, maximum reach, grip in prop-local space.
data Reach = Reach !M.Vec3 !Double !M.Vec3
  deriving (Eq, Show)

data MeetError = InvalidReach | ApartBy !Double
  deriving (Eq, Show)

-- | Keep the prop rotation. Find the nearest translation to the preferred
-- pose at which both grip points are within reach (up to roundoff).
-- 'ApartBy' gives the gap in metres between the two reachable sets.
-- This tests maximum extension only. The host chooses stance and solves IK.
meet :: M.Transform -> Reach -> Reach -> Either MeetError M.Transform
meet preferred@(M.Transform want angle) first second
  | not (validPoint want && valid first && valid second) = Left InvalidReach
  | d > r + s = Left (ApartBy (d - (r + s)))
  | inside a r want && inside b s want = Right preferred
  | r <= s && d <= s - r = at onA
  | s <= r && d <= r - s = at onB
  | inside b s onA = at onA
  | inside a r onB = at onB
  | otherwise = at rim
  where
    valid (Reach shoulder radius local) =
      validPoint shoulder && validPoint local && radius >= 0 && radius <= bound
    -- Moving the local offset to the shoulder side leaves two balls
    -- in translation space. One active constraint needs only a radial clamp.
    ball (Reach shoulder radius local) = (M.subV shoulder (M.rotateV angle local), radius)
    (a, r) = ball first
    (b, s) = ball second
    diff = M.subV b a
    d = M.lengthV diff
    at point = Right (M.Transform point angle)
    inside c radius point = M.lengthV (M.subV point c) <= radius
    clamp c radius
      | inside c radius want = want
      | otherwise = M.lerpV (radius / M.lengthV (M.subV want c)) c want
    onA = clamp a r
    onB = clamp b s
    -- Both constraints active. The closest point is on the common
    -- circle, in the direction of the desired point projected into its plane.
    rim = case M.normalizeV diff of
      Nothing -> if r <= s then onA else onB
      Just axis ->
        let x = 0.5 * (d + ((r - s) / d) * (r + s))
            centre = M.addV a (M.scaleV x axis)
            radial = M.crossV axis (M.crossV (M.subV want centre) axis)
            radius = sqrt (max 0 ((r - x) * (r + x)))
         in maybe centre (\u -> M.addV centre (M.scaleV radius u)) (M.normalizeV radial)

-- Leave headroom for distances, rotations and products in Double.
bound :: Double
bound = 1e150

validPoint :: M.Vec3 -> Bool
validPoint (M.Vec3 x y z) = all (\v -> abs v <= bound) [x, y, z]
