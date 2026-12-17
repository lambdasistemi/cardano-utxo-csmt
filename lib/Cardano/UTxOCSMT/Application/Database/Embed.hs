{-# LANGUAGE EmptyCase #-}

{- |
Module      : Cardano.UTxOCSMT.Application.Database.Embed
Description : The UTxO and asset trees as a part of a larger store

A follower with the address tree and the asset tree, usable on its own
(no caller columns: see 'NoColumns' and 'idleBackend') or with columns
of the caller layered on top. Everything a block writes, the caller's
columns included, commits in one transaction, and the rollback record of
the block holds the inverses of all of them. A head point, in a column of
its own, names the newest record the store wrote.
-}
module Cardano.UTxOCSMT.Application.Database.Embed
    ( -- * Columns
      EmbeddedColumns (..)
    , EmbeddedInverse (..)
    , NoColumns
    , embeddedCodecs
    , embeddedRollbackPrism
    , embeddedFamilies
    , UnreadableRollbackRecord (..)
    , MissingRollbackRecord (..)
    , HeadMismatch (..)

      -- * Blocks and backend
    , EmbeddedBlock (..)
    , embeddedBackend
    , idleBackend

      -- * Store lifecycle
    , EmbeddedConfig (..)
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , EmbeddedDatabase
    , EmbedEvent (..)
    , embeddedDatabase
    , openEmbeddedStore
    , openEmbeddedStoreOn

      -- * Reads
    , embeddedTip
    )
where

import CSMT.MTS
    ( DbState (..)
    , Ops
    , ReadyState (..)
    , ReplayEvent
    )
import Cardano.UTxOCSMT.Application.Database.Backend
    ( BackendEvent
    , MutationEvent
    , createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Embed.Pair (pairInit)
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns
    , Prisms (..)
    , codecs
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( EmbeddedInverse (..)
    , Meta
    , RollbackPoint (..)
    , embeddedRollbackPrism
    , withSentinelPrism
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , openCSMTOps
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation
    , WithSentinel (..)
    )
import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    , liftInit
    )
import ChainFollower.Rollbacks.Column (RollbackKV)
import ChainFollower.Rollbacks.Store qualified as Store
import ChainFollower.Runner qualified as Runner
import Control.Exception (Exception (..), bracket, throw, throwIO)
import Control.Lens
    ( Iso'
    , Prism'
    , preview
    , prism'
    , review
    , type (:~:) (Refl)
    )
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Tracer (Tracer, traceWith)
import Data.ByteString (ByteString)
import Data.Dependent.Map qualified as DMap
import Data.Maybe (fromMaybe, isNothing)
import Database.KV.Database
    ( Column (Column, family)
    , Database (..)
    , Pos (..)
    , QueryIterator (..)
    , mkColumns
    )
import Database.KV.RocksDB (mkRocksDBDatabase)
import Database.KV.Transaction
    ( Codecs (..)
    , DMap
    , DSum ((:=>))
    , GCompare (..)
    , GEq (..)
    , GOrdering (..)
    , KV
    , Transaction
    , fromList
    , mapColumns
    )
import Database.KV.Transaction qualified as L
import Database.RocksDB (BatchOp, ColumnFamily, DB (..))
import MTS.Interface qualified as MTS (Mode (..))
import Ouroboros.Consensus.Cardano.CanHardFork ()

{- | The columns of an embedded store: the service columns, the caller's
columns, the rollback column that holds the inverses of both and the head
column that names its newest record.
-}
data EmbeddedColumns ext inv slot hash key value x where
    InUtxo
        :: Columns slot hash key value x
        -> EmbeddedColumns ext inv slot hash key value x
    InCaller
        :: ext x
        -> EmbeddedColumns ext inv slot hash key value x
    EmbeddedRollbacks
        :: EmbeddedColumns
            ext
            inv
            slot
            hash
            key
            value
            ( RollbackKV
                (WithSentinel slot)
                (EmbeddedInverse hash key value inv)
                (Meta hash)
            )
    EmbeddedHead
        :: EmbeddedColumns
            ext
            inv
            slot
            hash
            key
            value
            (KV () (WithSentinel slot))

instance
    (GEq ext)
    => GEq (EmbeddedColumns ext inv slot hash key value)
    where
    geq (InUtxo a) (InUtxo b) = geq a b
    geq (InCaller a) (InCaller b) = geq a b
    geq EmbeddedRollbacks EmbeddedRollbacks = Just Refl
    geq EmbeddedHead EmbeddedHead = Just Refl
    geq _ _ = Nothing

instance
    (GCompare ext)
    => GCompare (EmbeddedColumns ext inv slot hash key value)
    where
    gcompare (InUtxo a) (InUtxo b) = gcompare a b
    gcompare (InUtxo _) _ = GLT
    gcompare _ (InUtxo _) = GGT
    gcompare (InCaller a) (InCaller b) = gcompare a b
    gcompare (InCaller _) _ = GLT
    gcompare _ (InCaller _) = GGT
    gcompare EmbeddedRollbacks EmbeddedRollbacks = GEQ
    gcompare EmbeddedRollbacks EmbeddedHead = GLT
    gcompare EmbeddedHead EmbeddedRollbacks = GGT
    gcompare EmbeddedHead EmbeddedHead = GEQ

-- | The caller columns of a store that has none.
data NoColumns x

instance GEq NoColumns where
    geq a _ = case a of {}

instance GCompare NoColumns where
    gcompare a _ = case a of {}

-- | Codecs of every column of an embedded store.
embeddedCodecs
    :: (GCompare ext)
    => Prisms slot hash key value
    -> Prism' ByteString inv
    -- ^ The caller's inverse
    -> DMap ext Codecs
    -- ^ The caller's columns
    -> DMap (EmbeddedColumns ext inv slot hash key value) Codecs
embeddedCodecs prisms'@Prisms{slotP, hashP, keyP, valueP} invP callerCodecs =
    fromList
        ( (utxoEntry <$> DMap.toList (codecs prisms'))
            <> (callerEntry <$> DMap.toList callerCodecs)
            <> [ EmbeddedRollbacks
                    :=> Codecs
                        { keyCodec =
                            loud "key" (withSentinelPrism slotP)
                        , valueCodec =
                            loud "record"
                                $ embeddedRollbackPrism
                                    hashP
                                    keyP
                                    valueP
                                    invP
                        }
               , EmbeddedHead
                    :=> Codecs
                        { keyCodec = headKey
                        , valueCodec =
                            loud "head" (withSentinelPrism slotP)
                        }
               ]
        )
  where
    utxoEntry (k :=> c) = InUtxo k :=> c
    callerEntry (k :=> c) = InCaller k :=> c
    headKey :: Prism' ByteString ()
    headKey =
        prism'
            (const "head")
            (\bytes -> if bytes == "head" then Just () else Nothing)

{- | A key or a record of the embedded rollback column that is present and
cannot be decoded.

Cursors of the column library report an entry they cannot decode as the
end of the column, and the chain follower's rollback stops walking at the
end of the column and reports success. The codecs of the embedded
rollback column therefore never report absence for a present entry: they
return a value that raises this exception when it is used. A rollback
that needs such a record fails with it, in its transaction, so nothing of
the rollback is written.
-}
newtype UnreadableRollbackRecord
    = UnreadableRollbackRecord String
    deriving stock (Eq, Show)

instance Exception UnreadableRollbackRecord where
    displayException (UnreadableRollbackRecord what) =
        "the embedded rollback history holds a "
            <> what
            <> " that cannot be decoded"

{- | A record that a rollback to a stored target needs is not there: each
record names its block's parent, and the next record down is not that
block's. Raised too for a record after the target that holds nothing to
undo its block with. Nothing of the rollback is written.
-}
data MissingRollbackRecord = MissingRollbackRecord
    deriving stock (Eq, Show)

instance Exception MissingRollbackRecord where
    displayException MissingRollbackRecord =
        "the embedded rollback column lacks a record needed to undo a \
        \block after the target"

{- | The newest rollback record is not the one the head names: the record
of the last followed or restored block is gone, or records were removed
by something else than this store's rollback. Raised by following a block
and by 'storeRollbackTo'; nothing is written.
-}
data HeadMismatch = HeadMismatch
    deriving stock (Eq, Show)

instance Exception HeadMismatch where
    displayException HeadMismatch =
        "the newest embedded rollback record is not the one the store \
        \wrote last"

-- | A codec that raises 'UnreadableRollbackRecord' instead of failing.
loud :: String -> Prism' ByteString a -> Prism' ByteString a
loud what codec =
    prism'
        (review codec)
        ( Just
            . fromMaybe (throw (UnreadableRollbackRecord what))
            . preview codec
        )

{- | Names of the column families that follow the service's, in order:
the caller's, then the embedded rollbacks and their head.
-}
embeddedFamilies :: [String] -> [String]
embeddedFamilies callerFamilies =
    callerFamilies <> ["embedded-rollbacks", "embedded-head"]

{- | One block: where it sits in the chain and what the UTxO part and the
caller's part receive. 'embeddedSlot' is the point the block is processed
at, the one given to the Runner too. 'embeddedParent' is the hash of the
block before it as the block's header names it; for a block with no block
before it, the store's no-hash value.
-}
data EmbeddedBlock slot hash key value block = EmbeddedBlock
    { embeddedSlot :: slot
    , embeddedParent :: hash
    , embeddedOperations :: [Operation key value]
    , embeddedPayload :: block
    }

{- | The service backend and the caller's backend as one backend: one
transaction per block over 'EmbeddedColumns'.
-}
embeddedBackend
    :: ( Ord key
       , Show slot
       , MonadFail m
       , MonadIO m
       , GCompare ext
       , Eq slot
       )
    => Tracer IO BackendEvent
    -> Tracer IO (MutationEvent slot key value)
    -> Ops
        'MTS.KVOnly
        m
        cf
        (Columns slot hash key value)
        op
        key
        value
        hash
    -> AssetTreeOps
        (Transaction m cf (Columns slot hash key value) op)
        key
        value
        hash
    -> (slot -> hash)
    -> Init m (Transaction m cf ext op) block inv metaC
    -- ^ The caller's backend over its own columns
    -> Init
        m
        ( Transaction
            m
            cf
            (EmbeddedColumns ext inv slot hash key value)
            op
        )
        (EmbeddedBlock slot hash key value block)
        (EmbeddedInverse hash key value inv)
        (Meta hash)
embeddedBackend backendTracer mutationTracer ops assetOps slotHash caller =
    keepingHead
        $ pairInit
            ( \EmbeddedBlock{embeddedSlot, embeddedOperations} ->
                (embeddedSlot, embeddedOperations)
            )
            embeddedPayload
            ( liftInit (mapColumns InUtxo)
                $ createBackend
                    backendTracer
                    mutationTracer
                    ops
                    assetOps
                    slotHash
            )
            (liftInit (mapColumns InCaller) caller)

{- | Move the head with every block, name each followed block's parent in
its inverse, and follow only while the newest record is the one the head
names. The newest record is read through a cursor, which sees what was
committed when the transaction began, the head through the transaction:
a second block in one transaction is refused too.
-}
keepingHead
    :: (MonadFail m, MonadIO m, GCompare ext, Eq slot)
    => Init
        m
        ( Transaction
            m
            cf
            (EmbeddedColumns ext inv slot hash key value)
            op
        )
        (EmbeddedBlock slot hash key value block)
        ([Operation key value], inv)
        (Meta hash)
    -> Init
        m
        ( Transaction
            m
            cf
            (EmbeddedColumns ext inv slot hash key value)
            op
        )
        (EmbeddedBlock slot hash key value block)
        (EmbeddedInverse hash key value inv)
        (Meta hash)
keepingHead inner =
    Init{start = restoringOf <$> start inner}
  where
    restoringOf Restoring{restore, toFollowing} =
        Restoring
            { restore = \block -> do
                next <- restore block
                L.insert EmbeddedHead () (Value (embeddedSlot block))
                pure (restoringOf next)
            , toFollowing = followingOf <$> toFollowing
            }
    followingOf Following{follow, toRestoring, applyInverse} =
        Following
            { follow = \block -> do
                newest <- Store.queryTip EmbeddedRollbacks
                named <- L.query EmbeddedHead ()
                when (newest /= named)
                    $ liftIO
                    $ throwIO HeadMismatch
                ((utxo, mine), meta, next) <- follow block
                L.insert EmbeddedHead () (Value (embeddedSlot block))
                pure
                    ( EmbeddedInverse (embeddedParent block) utxo mine
                    , meta
                    , followingOf next
                    )
            , toRestoring = restoringOf <$> toRestoring
            , applyInverse = \EmbeddedInverse{inverseUtxo, inverseCaller} ->
                applyInverse (inverseUtxo, inverseCaller)
            }

-- | A caller backend that writes nothing: the store has no caller columns.
idleBackend :: (Monad m, Monad t) => Init m t block () ()
idleBackend = Init{start = pure restoring}
  where
    restoring =
        Restoring
            { restore = \_ -> pure restoring
            , toFollowing = pure following
            }
    following =
        Following
            { follow = \_ -> pure ((), Nothing, following)
            , toRestoring = pure restoring
            , applyInverse = \_ -> pure ()
            }

-- | What the opener needs to know about the store.
data EmbeddedConfig ext inv slot hash key value = EmbeddedConfig
    { embeddedPrisms :: Prisms slot hash key value
    , embeddedContext :: CSMTContext hash key value
    , embeddedJournal :: Iso' value ByteString
    , embeddedNoHash :: hash
    , embeddedCallerCodecs :: DMap ext Codecs
    , embeddedCallerInverse :: Prism' ByteString inv
    }

-- | A transaction over the columns of an embedded store.
type EmbeddedTransaction ext inv slot hash key value =
    Transaction
        IO
        ColumnFamily
        (EmbeddedColumns ext inv slot hash key value)
        BatchOp

-- | The database of an embedded store, as the column library sees it.
type EmbeddedDatabase ext inv slot hash key value =
    Database
        IO
        ColumnFamily
        (EmbeddedColumns ext inv slot hash key value)
        BatchOp

{- | An open store: a serialised writer, a reader that never waits for the
writer and sees one snapshot per transaction, the rollback that refuses
what it cannot read, and the operations the service backend starts from.
-}
data EmbeddedStore ext inv slot hash key value = EmbeddedStore
    { storeWrite
        :: forall a
         . EmbeddedTransaction ext inv slot hash key value a
        -> IO a
    , storeRead
        :: forall a
         . EmbeddedTransaction ext inv slot hash key value a
        -> IO a
    , storeRollbackTo
        :: forall block
         . Following
            IO
            (EmbeddedTransaction ext inv slot hash key value)
            block
            (EmbeddedInverse hash key value inv)
            (Meta hash)
        -> Int
        -> WithSentinel slot
        -> IO (Store.RollbackResult, Int)
    {- ^ The chain follower's rollback, in the writer's transaction, after
    checking that the newest record is the one the head names and that the
    records it will read, from the tip down to the target, can be decoded
    and each names its parent's. Raises 'HeadMismatch',
    'UnreadableRollbackRecord' or 'MissingRollbackRecord' before anything
    is read through a cursor, so the failure writes nothing and leaves no
    iterator behind. A rollback that succeeds moves the head to the
    target. Use it instead of 'ChainFollower.Runner.rollbackTo' on an
    embedded store: that one does not move the head, so following is
    refused after it.
    -}
    , storeKVOnlyOps
        :: Ops
            'MTS.KVOnly
            IO
            ColumnFamily
            (Columns slot hash key value)
            BatchOp
            key
            value
            hash
    }

-- | Events while opening a store.
data EmbedEvent
    = EmbedRecovering
    | EmbedRecovered
    | EmbedReplay ReplayEvent

{- | The database of an embedded store over an open RocksDB database whose
families were opened with 'embeddedFamilies'. A caller that wants to see
or wrap what the store does to the database (tracing, counting iterators)
takes this, wraps it and opens the store with 'openEmbeddedStoreOn'.
-}
embeddedDatabase
    :: (GCompare ext)
    => EmbeddedConfig ext inv slot hash key value
    -> DB
    -> EmbeddedDatabase ext inv slot hash key value
embeddedDatabase
    EmbeddedConfig
        { embeddedPrisms
        , embeddedCallerCodecs
        , embeddedCallerInverse
        }
    db =
        mkRocksDBDatabase db
            $ mkColumns (columnFamilies db)
            $ embeddedCodecs
                embeddedPrisms
                embeddedCallerInverse
                embeddedCallerCodecs

{- | Open a store on a database whose families were opened with
'embeddedFamilies': recover an interrupted journal replay, take the
KVOnly operations and write the sentinel rollback point of a new store.
-}
openEmbeddedStore
    :: (GCompare ext, Ord key, Monoid key, Ord slot, Eq hash)
    => Tracer IO EmbedEvent
    -> EmbeddedConfig ext inv slot hash key value
    -> DB
    -> IO (EmbeddedStore ext inv slot hash key value)
openEmbeddedStore trace config db =
    openEmbeddedStoreOn trace config (embeddedDatabase config db)

-- | 'openEmbeddedStore' on a database made by 'embeddedDatabase'.
openEmbeddedStoreOn
    :: (GCompare ext, Ord key, Monoid key, Ord slot, Eq hash)
    => Tracer IO EmbedEvent
    -> EmbeddedConfig ext inv slot hash key value
    -> EmbeddedDatabase ext inv slot hash key value
    -> IO (EmbeddedStore ext inv slot hash key value)
openEmbeddedStoreOn
    trace
    EmbeddedConfig
        { embeddedPrisms = Prisms{slotP, hashP, keyP, valueP}
        , embeddedContext = CSMTContext{fromKV, hashing}
        , embeddedJournal
        , embeddedNoHash
        , embeddedCallerInverse
        }
    database = do
        runner <- L.newRunTransaction database
        state <-
            openCSMTOps
                4
                1000
                embeddedJournal
                fromKV
                hashing
                (L.runTransaction runner . mapColumns InUtxo)
                (L.runTransactionUnguarded database . mapColumns InUtxo)
                (traceWith trace . EmbedReplay)
        kvOps <- resolve state
        L.runTransaction runner $ do
            tip <- Store.queryTip EmbeddedRollbacks
            named <- L.query EmbeddedHead ()
            -- a new store has neither; a store that lost its records
            -- keeps its head and is refused
            when (isNothing tip && isNothing named) $ do
                Store.armageddonSetup
                    EmbeddedRollbacks
                    Sentinel
                    (Just (embeddedNoHash, Nothing))
                L.insert EmbeddedHead () Sentinel
        rollbackFamily <- case DMap.lookup EmbeddedRollbacks (columns database) of
            Just Column{family} -> pure family
            Nothing -> fail "openEmbeddedStore: no rollback column"
        let obstacle =
                rollbackObstacle
                    database
                    rollbackFamily
                    (withSentinelPrism slotP)
                    ( embeddedRollbackPrism
                        hashP
                        keyP
                        valueP
                        embeddedCallerInverse
                    )
        pure
            EmbeddedStore
                { storeWrite = L.runTransaction runner
                , storeRead = L.runSpeculation database
                , storeRollbackTo = \following count target ->
                    L.runTransaction runner $ do
                        named <- L.query EmbeddedHead ()
                        liftIO
                            $ obstacle named target >>= \case
                                Nothing -> pure ()
                                Just Astray -> throwIO HeadMismatch
                                Just Undecodable ->
                                    throwIO
                                        $ UnreadableRollbackRecord "record"
                                Just Absent ->
                                    throwIO MissingRollbackRecord
                        result@(outcome, _) <-
                            Runner.rollbackTo
                                EmbeddedRollbacks
                                following
                                count
                                target
                        case outcome of
                            Store.RollbackSucceeded _ ->
                                L.insert EmbeddedHead () target
                            Store.RollbackImpossible -> pure ()
                        pure result
                , storeKVOnlyOps = kvOps
                }
      where
        resolve (NeedsRecovery recover) = do
            traceWith trace EmbedRecovering
            st <- recover
            traceWith trace EmbedRecovered
            resolve st
        resolve (Ready (ChooseKVOnly kvOps)) = pure kvOps
        resolve (Ready (ChooseFull _)) =
            fail "openEmbeddedStore: unexpected full mode"

-- | What stops a rollback from being carried out in full.
data Obstacle = Astray | Undecodable | Absent

{- | Check that the newest record is the one the head names, then walk the
records a rollback to the target would read, from the tip down to the
target's, and report the first that cannot be decoded or is not of the
block the record above names as its parent. Running below the target, or
off the end of the column, means that the target is not stored: the chain
follower then answers that the rollback is impossible and undoes nothing.
The walk is over the raw entries with its own iterator, which is destroyed
whatever happens.
-}
rollbackObstacle
    :: (Ord slot, Eq hash)
    => Database IO cf t op
    -> cf
    -> Prism' ByteString (WithSentinel slot)
    -> Prism'
        ByteString
        (RollbackPoint (EmbeddedInverse hash key value inv) (Meta hash))
    -> Maybe (WithSentinel slot)
    -- ^ The head
    -> WithSentinel slot
    -> IO (Maybe Obstacle)
rollbackObstacle
    Database{newIterator}
    family
    keyCodec
    recordCodec
    named
    target =
        bracket (newIterator family) (`step` PosDestroy) $ \iterator -> do
            let current = do
                    valid <- isValid iterator
                    if valid then entry iterator else pure Nothing
                walk parent =
                    current >>= maybe (pure Nothing) (visit parent)
                visit parent (rawKey, rawRecord) =
                    case preview keyCodec rawKey of
                        Nothing -> pure (Just Undecodable)
                        Just key
                            | key < target -> pure Nothing
                            | otherwise ->
                                case preview recordCodec rawRecord of
                                    Nothing -> pure (Just Undecodable)
                                    Just record -> link parent key record
                link parent key RollbackPoint{rpInverses, rpMeta}
                    | Just hash <- parent
                    , fmap fst rpMeta /= Just hash =
                        pure (Just Absent)
                    | key == target = pure Nothing
                    | [inverse] <- rpInverses = do
                        step iterator PosPrev
                        walk (Just (inverseParent inverse))
                    | otherwise = pure (Just Absent)
            step iterator PosLast
            newest <- current
            if (newest >>= preview keyCodec . fst) /= named
                then pure (Just Astray)
                else walk Nothing

{- | The point of the last block the transaction's snapshot holds. A
transaction that wrote a block itself must use that block's point.
-}
embeddedTip
    :: (GCompare ext)
    => EmbeddedTransaction
        ext
        inv
        slot
        hash
        key
        value
        (Maybe (WithSentinel slot))
embeddedTip = Store.queryTip EmbeddedRollbacks
