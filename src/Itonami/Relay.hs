-- | Track overlapping loads on a periodic service. Choose a single
-- integer tick unit for the service, handoffs and observations.
-- See @examples/Relay.hs@ for a timetable with an overnight transfer.
module Itonami.Relay
  ( Relay, RelayError (..), relay
  , Load (..), releasedAt, latest, track, active, crossings
  ) where

import Data.Ord (Down (..))
import qualified Data.Set as Set

-- | Epoch, period, first included age and first excluded age.
data Relay = Relay !Integer !Integer !Integer !Integer deriving (Eq, Show)

data RelayError = NonPositivePeriod | EmptyWindow deriving (Eq, Show)

-- | @relay epoch period begin end@ releases load zero at @epoch@ and
-- one load every @period@ ticks in both directions. Each load can be
-- observed at ages in @[begin,end)@. Negative ages allow preparation.
relay :: Integer -> Integer -> Integer -> Integer -> Either RelayError Relay
relay epoch period begin end
  | period <= 0 = Left NonPositivePeriod
  | begin >= end = Left EmptyWindow
  | otherwise = Right (Relay epoch period begin end)

-- | A serial is local to a service. An age is signed ticks since release.
-- Never reduce the age modulo the period when following a specific load.
data Load = Load
  { serial :: !Integer
  , age :: !Integer
  } deriving (Eq, Ord, Show)

-- | Absolute release tick for a serial, including negative serials.
releasedAt :: Integer -> Relay -> Integer
releasedAt number (Relay epoch period _ _) = epoch + number * period

-- | Most recent release at or before the given tick, even if outside
-- the observation window. Its age is in @[0,period)@.
latest :: Integer -> Relay -> Load
latest now (Relay epoch period _ _) =
  let (number, elapsed) = (now - epoch) `divMod` period
   in Load number elapsed

-- | @track number now service@ follows one load throughout its window.
track :: Integer -> Integer -> Relay -> Maybe Load
track number now service@(Relay _ _ begin end)
  | begin <= elapsed && elapsed < end = Just (Load number elapsed)
  | otherwise = Nothing
  where elapsed = now - releasedAt number service

-- | All visible loads, oldest first. Work scales with the number of
-- results, independently of the number of previous departures.
active :: Integer -> Relay -> [Load]
active now (Relay epoch period begin end) =
  [Load number (elapsed - number * period) | number <- [oldest .. newest]]
  where
    -- Solve begin <= elapsed - number * period < end for the serial.
    elapsed = now - epoch
    oldest = (elapsed - end) `div` period + 1
    newest = (elapsed - begin) `div` period

-- | @crossings ages previous now service@ lists each requested age
-- reached in @(previous,now]@ as an absolute tick and its load at that
-- instant. Chronological, oldest first on ties. Repeated and out-of-window
-- ages are ignored. Empty on rewind. Seek with 'track' or 'active'.
crossings :: [Integer] -> Integer -> Integer -> Relay -> [(Integer, Load)]
crossings ages previous now (Relay epoch period begin end)
  | now <= previous || null marks = []
  | otherwise =
      [ (tick, Load ((tick - epoch - mark) `div` period) mark)
      | cycleNumber <- [cycleAt (previous + 1) .. cycleAt now]
      , (phase, Down mark) <- marks
      , let tick = epoch + cycleNumber * period + phase
      , previous < tick, tick <= now ]
  where
    cycleAt t = (t - epoch) `div` period
    -- Two ages a whole period apart are simultaneous on different loads.
    -- Keep the unreduced age in the key to preserve both events.
    marks = Set.toAscList (Set.fromList
      [(mark `mod` period, Down mark) | mark <- ages, begin <= mark, mark < end])
