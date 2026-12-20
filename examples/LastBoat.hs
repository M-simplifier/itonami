module Main (main) where

import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty (..))
import Itonami.Journey
import System.Exit (die)

data Place = Mill | Ridge | Square | UpperBank | Quay | Island
  deriving (Eq, Ord, Show)

data Mode = Walk | Boat
  deriving (Eq, Show)

data Person = Mina | Jo
  deriving (Eq, Ord, Show)

walk :: String -> Place -> Place -> Tick -> Link Place Mode
walk name from to duration =
  Link (LinkId name) from to Walk (OnDemand duration) normalService

bridge :: Link Place Mode
bridge = walk "bridge" Square Quay 3

ferry :: Tick -> Link Place Mode
ferry lateBy = Link (LinkId "ferry") Quay Island Boat
  (Timetable [Departure 16 5 0 (Just 2), Departure 22 5 lateBy (Just 2)]) normalService

people :: NonEmpty (Traveler Person Place Mode)
people =
  Traveler Mina Mill 14 defaultPolicy :| [Traveler Jo Ridge 14 defaultPolicy]

meeting :: Meeting Place
meeting = Meeting Square Nothing Island (Just 27)

main :: IO ()
main = do
  oldWorld <- require $ buildNetwork [Mill, Ridge, Square, UpperBank, Quay, Island]
    [walk "mill-lane" Mill Square 2, walk "ridge-path" Ridge Square 4,
      bridge, walk "riverbank" UpperBank Quay 5, ferry 0]

  putStrLn "With the original bridge"
  original <- require (planParty oldWorld people meeting)
  showParty original

  putStrLn "\nAfter moving the bridge"
  movedWorld <- require (putLink (bridge { linkTo = UpperBank }) oldWorld)
  forM_ (inspectJourney movedWorld (partySharedJourney original)) $ \(leg, issue) -> do
    let LinkId name = legLink leg
    putStrLn ("The planned " ++ name ++ " passage reports " ++ show issue ++ ".")
  case planParty movedWorld people meeting of
    Left (CouldNotTravelTogether (Unreachable Square Island _)) ->
      putStrLn "The walk around the riverbank misses the last boat."
    alternative -> die ("Expected the party to miss its boat. Got " ++ show alternative)

  putStrLn "\nAfter a four-tick delay to the last boat"
  delayedWorld <- require (putLink (ferry 4) movedWorld)
  case planParty delayedWorld people meeting of
    Left (CouldNotTravelTogether (MissedDeadline deadline earliest)) ->
      putStrLn ("The party can now board. It can reach the island at " ++ show earliest
        ++ ", after the deadline of " ++ show deadline ++ ".")
    alternative -> die ("Expected a late arrival. Got " ++ show alternative)

  putStrLn "\nWith the picnic moved to tick 32"
  recovered <- require (planParty delayedWorld people (meeting { meetingArriveBy = Just 32 }))
  showParty recovered

  case sampleParty 28 Mina recovered of
    Just (Traveling leg progress) -> do
      let percent = round (progress * 100) :: Int
          LinkId name = legLink leg
      putStrLn ("At tick 28 Mina is " ++ show percent ++ "% of the way along the " ++ name ++ ".")
    other -> die ("Expected Mina aboard the ferry. Got " ++ show other)

require :: Show problem => Either problem result -> IO result
require = either (die . show) pure

showParty :: PartyPlan Person Place Mode -> IO ()
showParty party = do
  putStrLn ("Meet at " ++ show (journeyOrigin journey) ++ " at tick " ++ show (partyMeetingAt party) ++ ".")
  forM_ (journeyLegs journey) $ \leg ->
    putStrLn (show (legMode leg) ++ " from " ++ show (legFrom leg) ++ " to " ++ show (legTo leg)
      ++ ", ticks " ++ show (legDeparture leg) ++ " to " ++ show (legArrival leg) ++ ".")
  where
    journey = partySharedJourney party
