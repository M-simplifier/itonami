module Main (main) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Itonami.Society
import Numeric.Natural (Natural)
import System.Exit (die)

data Resident = Mira | Ren | Sora
  deriving (Eq, Ord, Show)

data Good = Coin | Tea | Salt
  deriving (Eq, Ord, Show)

data Item = BrassLantern
  deriving (Eq, Ord, Show)

data Guild = WharfGuild
  deriving (Eq, Ord, Show)

data Role = TeaSeller
  deriving (Eq, Show)

data Regard = Trusting | Cautious | Disappointed
  deriving (Eq, Show)

data Agreement = LanternAndTea | LastSalt
  deriving (Eq, Ord, Show)

data Evidence = HelpedAtDawn | NewCustomer | SetUpStall | MissedDelivery Agreement
  deriving (Eq, Show)

data Resource = ShelteredSeat
  deriving (Eq, Ord, Show)

type Stock = Ledger Resident Good Item
type Wharf = Relations Int Resident Guild Regard Role Evidence
type Agreements = Promises Int Agreement Resident Good Item

main :: IO ()
main = either die (mapM_ putStrLn) marketDay

marketDay :: Either String [String]
marketDay = do
  opening <- checked (registerItem BrassLantern Ren
    (creditGoods Mira Coin 5 (creditGoods Ren Tea 3 (creditGoods Sora Salt 2 emptyLedger))))
  morning <- checked (recordChanges 0
    (SetTie Mira Ren Trusting HelpedAtDawn :|
      [ SetTie Ren Mira Cautious NewCustomer
      , SetMembership WharfGuild Ren TeaSeller SetUpStall
      ])
    (emptyRelations :: Wharf))

  bartered <- checked (exchange
    (Transfer Ren Sora (Goods Tea 2) :| [Transfer Sora Ren (Goods Salt 1)]) opening)
  paid <- checked (exchange (Transfer Mira Ren (Goods Coin 2) :| []) bartered)
  lanternPromised <- checked (makePromise 1 LanternAndTea
    (Promise Ren Mira 3 (Item BrassLantern :| [Goods Tea 2])) (emptyPromises :: Agreements))
  bothPromised <- checked (makePromise 1 LastSalt
    (Promise Sora Ren 3 (Goods Salt 1 :| [])) lanternPromised)

  (firstFerry, queue) <- checked (allocate lastSeat claims emptyQueue)
  require (winners firstFerry == [Mira]) "First ferry awarded a different seat."
  require
    (fulfillPromise 2 LanternAndTea paid bothPromised ==
      Left (DeliveryRejected (InsufficientGoods Ren Tea 2 1)))
    "A short delivery should have failed in full."

  (atDeadline, onTime) <- checked (expirePromises 3 bothPromised)
  require (null atDeadline) "A promise expired on its deadline."
  (delivered, saltKept) <- checked (fulfillPromise 3 LastSalt paid onTime)
  (missed, closed) <- checked (expirePromises 4 saltKept)
  require (missed == [LanternAndTea]) "Only Ren's delivery should have expired."
  require (status LastSalt closed == Just (Fulfilled 3)) "Sora's delivery was lost."
  require (status LanternAndTea closed == Just (Broken 4 DeadlineMissed)) "Ren's promise stayed open."

  evening <- checked (recordChanges 4
    (SetTie Mira Ren Disappointed (MissedDelivery LanternAndTea) :| []) morning)
  (secondFerry, _) <- checked (allocate lastSeat claims queue)
  require (winners secondFerry == [Ren]) "The waiting passenger should get the next seat."
  require (ownerOf BrassLantern delivered == Just Ren && quantityOf Mira Tea delivered == 0)
    "The failed delivery changed the lantern owner or Mira's stock."
  closing <- checked (exchange
    (Transfer Ren Sora (Item BrassLantern) :| [Transfer Sora Ren (Goods Tea 1)]) delivered)
  require (ownerOf BrassLantern closing == Just Sora) "The lantern did not reach Sora."
  require (all ((== totals opening) . totals) [bartered, paid, delivered, closing])
    "An exchange changed the total stock in the market."

  let before = relationsAt 2 evening
      after = currentRelations evening
  require (directedTie Mira Ren before == Just Trusting) "The earlier tie changed in retrospect."
  require (directedTie Mira Ren after == Just Disappointed) "Mira's regard should reflect the missed delivery."
  require (directedTie Ren Mira after == Just Cautious) "The breach changed the reverse tie."
  pure
    [ "Morning at the wharf. Ren gives Sora two tins of tea for a measure of salt."
    , "Mira pays Ren two coins for his brass lantern and two tins, due by dusk."
    , "The sheltered ferry seat goes to " <> names firstFerry <> "."
    , "At dusk Sora delivers the promised salt. Mira is still waiting by the lamp post."
    , "Ren misses the deadline. Mira records the broken promise and revises her opinion of him."
    , "The next ferry grants the sheltered seat to " <> names secondFerry <> "."
    , "Later Ren barters the lantern to Sora for one tin. The advance is still in Ren's purse."
    , "Closing stocks (coins, tea, salt) " <> show (totals closing) <> "."
    ]
  where
    status agreement = fmap promiseStatus . lookupPromise agreement
    names = intercalate ", " . map show . winners

lastSeat :: Map Resource Natural
lastSeat = Map.singleton ShelteredSeat 1

claims :: [Claim Resident Resource]
claims = [Claim Ren lastSeat, Claim Mira lastSeat]

winners :: Allocation Resident Resource -> [Resident]
winners = map claimant . allocationGranted

totals :: Stock -> [Natural]
totals ledger = [sum [quantityOf who good ledger | who <- [Mira, Ren, Sora]] | good <- [Coin, Tea, Salt]]

checked :: Show failure => Either failure value -> Either String value
checked = first show

require :: Bool -> String -> Either String ()
require condition message = unless condition (Left message)
