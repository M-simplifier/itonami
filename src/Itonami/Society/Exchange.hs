-- | Stock and unique ownership, with atomic transfers among any number of parties.
module Itonami.Society.Exchange
  ( Ledger
  , Parcel (..)
  , Transfer (..)
  , ExchangeError (..)
  , emptyLedger
  , stockOf
  , quantityOf
  , ownerOf
  , creditGoods
  , consumeGoods
  , registerItem
  , validateTransfers
  , exchange
  ) where

import Control.Monad (void)
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Numeric.Natural (Natural)

-- | A number of interchangeable goods, or one individually identified item.
data Parcel good item = Goods !good !Natural | Item !item
  deriving (Eq, Show)

data Transfer owner good item = Transfer
  { sender :: !owner
  , recipient :: !owner
  , parcel :: !(Parcel good item)
  }
  deriving (Eq, Show)

data ExchangeError owner good item
  = SameOwner !owner
  | ZeroGoodsQuantity !owner !good
  | RepeatedItem !item
  | ItemAlreadyRegistered !item !owner
  | UnknownItem !item
  | WrongItemOwner
      { disputedItem :: !item
      , expectedOwner :: !owner
      , actualOwner :: !owner
      }
  | InsufficientGoods
      { debitedOwner :: !owner
      , missingGood :: !good
      , quantityWanted :: !Natural
      , quantityHeld :: !Natural
      }
  deriving (Eq, Show)

-- | Sparse inventories of positive quantities and one owner per unique item.
data Ledger owner good item = Ledger
  !(Map owner (Map good Natural))
  !(Map item owner)
  deriving (Eq, Show)

emptyLedger :: Ledger owner good item
emptyLedger = Ledger Map.empty Map.empty

stockOf :: Ord owner => owner -> Ledger owner good item -> Map good Natural
stockOf owner (Ledger stock _) = Map.findWithDefault Map.empty owner stock

quantityOf :: (Ord owner, Ord good) => owner -> good -> Ledger owner good item -> Natural
quantityOf owner good = Map.findWithDefault 0 good . stockOf owner

ownerOf :: Ord item => item -> Ledger owner good item -> Maybe owner
ownerOf item (Ledger _ owners) = Map.lookup item owners

-- | Introduce goods into the economy, for example from a recipe or harvest.
creditGoods
  :: (Ord owner, Ord good)
  => owner -> good -> Natural -> Ledger owner good item -> Ledger owner good item
creditGoods _ _ 0 ledger = ledger
creditGoods owner good amount (Ledger stock owners) =
  Ledger (Map.alter addStock owner stock) owners
  where
    addStock = Just . Map.insertWith (+) good amount . maybe Map.empty id

-- | Remove goods already held by the given owner. Removing zero is a no-op.
consumeGoods
  :: (Ord owner, Ord good)
  => owner
  -> good
  -> Natural
  -> Ledger owner good item
  -> Either (ExchangeError owner good item) (Ledger owner good item)
consumeGoods _ _ 0 ledger = Right ledger
consumeGoods owner good amount ledger@(Ledger stock owners)
  | amount > available = Left (InsufficientGoods owner good amount available)
  | otherwise = Right (Ledger (Map.update removeStock owner stock) owners)
  where
    available = quantityOf owner good ledger
    removeStock quantities =
      let remainder = available - amount
          updated = if remainder == 0
            then Map.delete good quantities
            else Map.insert good remainder quantities
       in if Map.null updated then Nothing else Just updated

-- | Introduce an item with its first owner. An existing ID can only change
-- hands through an exchange.
registerItem
  :: Ord item
  => item
  -> owner
  -> Ledger owner good item
  -> Either (ExchangeError owner good item) (Ledger owner good item)
registerItem item owner (Ledger stock owners) = case Map.lookup item owners of
  Just current -> Left (ItemAlreadyRegistered item current)
  Nothing -> Right (Ledger stock (Map.insert item owner owners))

-- | Check the shape of the proposed transfers without inspecting holdings.
-- Each parcel must move between distinct owners, goods must have a positive
-- quantity, and an item may appear at most once per exchange.
validateTransfers
  :: (Eq owner, Ord item)
  => NonEmpty (Transfer owner good item)
  -> Either (ExchangeError owner good item) ()
validateTransfers transfers = void (Foldable.foldlM check Set.empty transfers)
  where
    check seen (Transfer from to contents)
      | from == to = Left (SameOwner from)
      | otherwise = case contents of
          Goods good 0 -> Left (ZeroGoodsQuantity from good)
          Goods _ _ -> Right seen
          Item item
            | Set.member item seen -> Left (RepeatedItem item)
            | otherwise -> Right (Set.insert item seen)

-- | Commit all transfers together. Every sender funds their combined outgoing
-- goods and owns their outgoing items before the trade. Credits from the
-- same trade can only be spent in a later trade. Failed exchanges return an
-- error and leave the caller in possession of the original ledger.
exchange
  :: (Ord owner, Ord good, Ord item)
  => NonEmpty (Transfer owner good item)
  -> Ledger owner good item
  -> Either (ExchangeError owner good item) (Ledger owner good item)
exchange transfers ledger = do
  validateTransfers transfers
  debited <- Foldable.foldlM debit ledger transfers
  pure (Foldable.foldl' credit debited transfers)
  where
    debit current (Transfer from _ contents) = case contents of
      Goods good amount -> consumeGoods from good amount current
      Item item -> case ownerOf item current of
        Nothing -> Left (UnknownItem item)
        Just owner
          | owner /= from -> Left (WrongItemOwner item from owner)
          | otherwise -> Right current

    credit current (Transfer _ to contents) = case contents of
      Goods good amount -> creditGoods to good amount current
      Item item -> let Ledger stock owners = current in Ledger stock (Map.insert item to owners)
