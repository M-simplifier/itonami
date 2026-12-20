-- | Dated delivery obligations that settle through an atomic exchange.
module Itonami.Society.Promises
  ( Promise (..)
  , PromiseStatus (..)
  , BreakReason (..)
  , PromiseRecord (..)
  , Promises
  , PromiseError (..)
  , emptyPromises
  , lookupPromise
  , makePromise
  , fulfillPromise
  , breakPromise
  , expirePromises
  ) where

import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Itonami.Society.Exchange
  ( ExchangeError
  , Ledger
  , Parcel
  , Transfer (Transfer)
  , exchange
  , validateTransfers
  )

-- | The deadline is inclusive. The parcels describe one complete delivery.
data Promise time owner good item = Promise
  { promisor :: !owner
  , promisee :: !owner
  , dueBy :: !time
  , promisedParcels :: !(NonEmpty (Parcel good item))
  }
  deriving (Eq, Show)

data BreakReason = Renounced | DeadlineMissed
  deriving (Eq, Show)

data PromiseStatus time = Pending | Fulfilled !time | Broken !time !BreakReason
  deriving (Eq, Show)

data PromiseRecord time owner good item = PromiseRecord
  { promiseTerms :: !(Promise time owner good item)
  , madeAt :: !time
  , promiseStatus :: !(PromiseStatus time)
  }
  deriving (Eq, Show)

data PromiseError time key owner good item
  = PromiseAlreadyExists !key
  | UnknownPromise !key
  | DeadlineBeforeIssue !time !time
  | PastPromiseAction !time !time
  | PromiseClosed !key !(PromiseStatus time)
  | PromiseOverdue !key !time
  | InvalidPromiseTerms !(ExchangeError owner good item)
  | DeliveryRejected !(ExchangeError owner good item)
  deriving (Eq, Show)

-- | Records for every issued ID and a deadline index of pending obligations.
data Promises time key owner good item = Promises
  !(Maybe time)
  !(Map key (PromiseRecord time owner good item))
  !(Map time (Set key))
  deriving (Eq, Show)

emptyPromises :: Promises time key owner good item
emptyPromises = Promises Nothing Map.empty Map.empty

lookupPromise
  :: Ord key
  => key -> Promises time key owner good item -> Maybe (PromiseRecord time owner good item)
lookupPromise key (Promises _ records _) = Map.lookup key records

-- | Record a delivery obligation. An ID remains associated with its original
-- promise for the life of the book. Issuing a promise requires valid parcels
-- and parties but allows the promisor to acquire the goods later.
makePromise
  :: (Ord time, Ord key, Eq owner, Ord item)
  => time
  -> key
  -> Promise time owner good item
  -> Promises time key owner good item
  -> Either (PromiseError time key owner good item) (Promises time key owner good item)
makePromise time key terms (Promises latest records deadlines) = do
  checkTime time latest
  if Map.member key records then Left (PromiseAlreadyExists key) else pure ()
  if dueBy terms < time then Left (DeadlineBeforeIssue time (dueBy terms)) else pure ()
  case validateTransfers (asTransfers terms) of
    Left problem -> Left (InvalidPromiseTerms problem)
    Right () ->
      Right (Promises (Just time)
        (Map.insert key (PromiseRecord terms time Pending) records)
        (Map.insertWith Set.union (dueBy terms) (Set.singleton key) deadlines))

-- | Attempt delivery, closing the promise only if every parcel moves. Failed
-- delivery keeps the promise pending so the caller can retry until its deadline.
fulfillPromise
  :: (Ord time, Ord key, Ord owner, Ord good, Ord item)
  => time
  -> key
  -> Ledger owner good item
  -> Promises time key owner good item
  -> Either (PromiseError time key owner good item) (Ledger owner good item, Promises time key owner good item)
fulfillPromise time key ledger book = do
  record <- requireOpen time key book
  case exchange (asTransfers (promiseTerms record)) ledger of
    Left problem -> Left (DeliveryRejected problem)
    Right delivered -> Right (delivered, close time key (Fulfilled time) record book)

-- | Record an explicit renunciation while a delivery is still due.
breakPromise
  :: (Ord time, Ord key)
  => time
  -> key
  -> Promises time key owner good item
  -> Either (PromiseError time key owner good item) (Promises time key owner good item)
breakPromise time key book = do
  record <- requireOpen time key book
  pure (close time key (Broken time Renounced) record book)

-- | Advance the book's clock and report the IDs that newly missed their
-- deadlines, ordered by deadline and then ID. Expiry is strictly after the
-- deadline. A successful call advances time even when nothing expires.
expirePromises
  :: (Ord time, Ord key)
  => time
  -> Promises time key owner good item
  -> Either (PromiseError time key owner good item) ([key], Promises time key owner good item)
expirePromises time (Promises latest records deadlines) = do
  checkTime time latest
  let (overdue, pending) = Map.spanAntitone (< time) deadlines
      expired = concatMap Set.toAscList (Map.elems overdue)
      broken = Foldable.foldl' (\recs key -> Map.adjust markBroken key recs) records expired
  pure (expired, Promises (Just time) broken pending)
  where
    markBroken entry = entry {promiseStatus = Broken time DeadlineMissed}

asTransfers :: Promise time owner good item -> NonEmpty (Transfer owner good item)
asTransfers terms = fmap (Transfer (promisor terms) (promisee terms)) (promisedParcels terms)

checkTime :: Ord time => time -> Maybe time -> Either (PromiseError time key owner good item) ()
checkTime time (Just latest)
  | time < latest = Left (PastPromiseAction time latest)
checkTime _ _ = Right ()

requireOpen
  :: (Ord time, Ord key)
  => time
  -> key
  -> Promises time key owner good item
  -> Either (PromiseError time key owner good item) (PromiseRecord time owner good item)
requireOpen time key (Promises latest records _) = do
  checkTime time latest
  case Map.lookup key records of
    Nothing -> Left (UnknownPromise key)
    Just record -> case promiseStatus record of
      Pending
        | time > dueBy (promiseTerms record) -> Left (PromiseOverdue key (dueBy (promiseTerms record)))
        | otherwise -> Right record
      status -> Left (PromiseClosed key status)

close
  :: (Ord time, Ord key)
  => time
  -> key
  -> PromiseStatus time
  -> PromiseRecord time owner good item
  -> Promises time key owner good item
  -> Promises time key owner good item
close time key status record (Promises _ records deadlines) =
  Promises (Just time)
    (Map.insert key (record {promiseStatus = status}) records)
    (Map.update removeKey (dueBy (promiseTerms record)) deadlines)
  where
    removeKey keys =
      let remaining = Set.delete key keys
       in if Set.null remaining then Nothing else Just remaining
