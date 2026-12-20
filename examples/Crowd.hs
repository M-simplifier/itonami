module Main (main) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import qualified Data.Foldable as Foldable
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Itonami.Society.Allocation
import Numeric.Natural (Natural)
import System.Exit (die)

data Resource = Seat deriving (Eq, Ord, Show)

type Party = Claim Int Resource

data Departure = Departure
  { minute :: !Natural
  , capacity :: !Natural
  , boarded :: !Natural
  , spare :: !Natural
  , onPlatform :: !Natural
  , partiesWaiting :: !Int
  , familyAboard :: !Bool
  }

main :: IO ()
main = either die putStr report

report :: Either String String
report = do
  (regular, regularLast) <- rush (const 1801)
  (disrupted, disruptedLast) <- rush afterDisruption
  regularFamily <- familyMinute regular
  disruptedFamily <- familyMinute disrupted
  unless (accounted regular regularLast && accounted disrupted disruptedLast)
    (Left "A passenger was lost or boarded twice over the day")
  unless (onPlatform regularLast == 0 && onPlatform disruptedLast > 0
    && disruptedFamily > regularFamily && platformMinutes disrupted > platformMinutes regular)
    (Left "Unexpected disruption result")
  pure (unlines
    ([ "Gullbridge station. Today 16,000 parties bring 40,000 passengers."
     , "The final train leaves at minute 138. Three trains are cancelled and one is shortened."
     , "Disrupted service (selected departures)"
     , "minute | seats | boarded | still waiting"
     ] <> map progress (filter ((`elem` [0, 24, 30, 36, 48, 66, 90, 138]) . minute) disrupted)
     <> [summary "Regular" regular regularLast, summary "Disrupted" disrupted disruptedLast]
     <> [ "A family of four that arrived at opening boards together at minute "
           <> show regularFamily <> " on a regular day and " <> show disruptedFamily <> " today."
        , "Capacity, intact parties, waiting order, and reversed-input replay checked at every departure."
        ]))
  where
    accounted rows final = sum (map boarded rows) + onPlatform final == 40000

rush :: (Natural -> Natural) -> Either String ([Departure], Departure)
rush seatsFor = go 0 [] emptyQueue
  where
    go slot waiting queue = do
      let seats = seatsFor slot
          bids = waiting <> arrivals slot
          offer = Map.singleton Seat seats
      (result, next) <- first show (allocate offer bids queue)
      replay <- first show (allocate offer (reverse bids) queue)
      unless ((result, next) == replay) (Left "Input order changed the result")
      let won = allocationGranted result
          lost = allocationWaiting result
          unused = Map.findWithDefault 0 Seat (remainingCapacity result)
          !row = Departure (slot * 6) seats (people won) unused (people lost) (length lost)
            (any ((== 13000) . claimant) won)
      unless ((won, lost, unused) == byArrival seats bids) (Left "Boarding differed from the arrival-order oracle")
      unless (boarded row + spare row == capacity row && boarded row + onPlatform row == people bids)
        (Left "Seats or passengers were counted incorrectly")
      if slot == 23
        then pure ([row], row)
        else firstRows row <$> go (slot + 1) lost next
    firstRows row (following, final) = (row : following, final)

-- In this fixture every unboarded party returns at each departure, so age
-- has the same order as arrival time. Use a scalar seat counter as an oracle.
byArrival :: Natural -> [Party] -> ([Party], [Party], Natural)
byArrival seats bids =
  let (won, lost, unused) = Foldable.foldl' admit ([], [], seats) (sortOn priority bids)
   in (reverse won, reverse lost, unused)
  where
    priority party = (arrivalOf (claimant party), claimant party)
    admit (!won, !lost, !left) party
      | partySize party <= left = (party : won, lost, left - partySize party)
      | otherwise = (won, party : lost, left)

arrivalOf :: Int -> Natural
arrivalOf key
  | key <= 4000 = 4
  | key <= 13000 = 0
  | otherwise = 8

arrivals :: Natural -> [Party]
arrivals slot =
  [ Claim key (Map.singleton Seat (fromIntegral (1 + (key - 1) `mod` 4)))
  | key <- keys
  ]
  where
    keys = case slot of
      0 -> [4001 .. 13000]
      4 -> [1 .. 4000]
      8 -> [13001 .. 16000]
      _ -> []

afterDisruption :: Natural -> Natural
afterDisruption slot
  | slot `elem` [4, 5, 11] = 0
  | slot == 15 = 900
  | otherwise = 1801

partySize :: Party -> Natural
partySize = Map.findWithDefault 0 Seat . claimNeeds

people :: [Party] -> Natural
people = Foldable.foldl' (\total party -> total + partySize party) 0

platformMinutes :: [Departure] -> Natural
platformMinutes [] = 0
platformMinutes [_] = 0
platformMinutes (row : following) = 6 * onPlatform row + platformMinutes following

progress :: Departure -> String
progress row = show (minute row) <> " | " <> show (capacity row) <> " | " <> show (boarded row)
  <> " | " <> show (onPlatform row)

summary :: String -> [Departure] -> Departure -> String
summary label rows final = label <> ": " <> show (sum (map boarded rows))
  <> " boarded. " <> show (sum (map capacity rows)) <> " seats offered and " <> show (sum (map spare rows)) <> " empty. "
  <> show (onPlatform final) <> " still waiting at closing (" <> show (partiesWaiting final) <> " parties). "
  <> show (platformMinutes rows) <> " passenger-minutes spent waiting."

familyMinute :: [Departure] -> Either String Natural
familyMinute rows = case map minute (filter familyAboard rows) of
  [time] -> Right time
  _ -> Left "Expected exactly one departure for the family"
