{-# LANGUAGE EmptyCase #-}

{- |
Module      : Cardano.UTxOCSMT.Application.Database.Embed
Description : The UTxO and asset trees as a part of a larger store

A follower with the address tree and the asset tree, usable on its own
(no caller columns: see 'NoColumns' and 'idleBackend') or with columns
of the caller layered on top. Everything a block writes, the caller's
columns included, commits in one transaction, and the rollback record of
the block holds the inverses of all of them.
-}
module Cardano.UTxOCSMT.Application.Database.Embed
    ( -- * Columns
      EmbeddedColumns (..)
    , EmbeddedInverse
    , NoColumns
    , embeddedCodecs
    , embeddedRollbackPrism
    , embeddedFamilies
    , UnreadableRollbackRecord (..)

      -- * Blocks and backend
    , EmbeddedBlock (..)
    , embeddedBackend
    , idleBackend

      -- * Store lifecycle
    , EmbeddedConfig (..)
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , EmbedEvent (..)
    , openEmbeddedStore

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
    ( Meta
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
import Control.Exception (Exception (..), throw)
import Control.Lens
    ( Iso'
    , Prism'
    , preview
    , prism'
    , review
    , type (:~:) (Refl)
    )
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO)
import Control.Tracer (Tracer, traceWith)
import Data.ByteString (ByteString)
import Data.Dependent.Map qualified as DMap
import Data.Maybe (fromMaybe, isNothing)
import Database.KV.Database (mkColumns)
import Database.KV.RocksDB (mkRocksDBDatabase)
import Database.KV.Transaction
    ( Codecs (..)
    , DMap
    , DSum ((:=>))
    , GCompare (..)
    , GEq (..)
    , GOrdering (..)
    , Transaction
    , fromList
    , mapColumns
    )
import Database.KV.Transaction qualified as L
import Database.RocksDB (BatchOp, ColumnFamily, DB (..))
import MTS.Interface qualified as MTS (Mode (..))
import Ouroboros.Consensus.Cardano.CanHardFork ()

{- | The inverse of one block: what undoes the UTxO set and both trees,
and what undoes the caller's columns.
-}
type EmbeddedInverse key value inv = ([Operation key value], inv)

{- | The columns of an embedded store: the service columns, the caller's
columns and the rollback column that holds the inverses of both.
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
                (EmbeddedInverse key value inv)
                (Meta hash)
            )

instance
    (GEq ext)
    => GEq (EmbeddedColumns ext inv slot hash key value)
    where
    geq (InUtxo a) (InUtxo b) = geq a b
    geq (InCaller a) (InCaller b) = geq a b
    geq EmbeddedRollbacks EmbeddedRollbacks = Just Refl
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
               ]
        )
  where
    utxoEntry (k :=> c) = InUtxo k :=> c
    callerEntry (k :=> c) = InCaller k :=> c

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
        "the embedded rollback column holds a "
            <> what
            <> " that cannot be decoded"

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
the caller's, then the embedded rollbacks.
-}
embeddedFamilies :: [String] -> [String]
embeddedFamilies callerFamilies = callerFamilies <> ["embedded-rollbacks"]

-- | One block: what the UTxO part and what the caller's part receive.
data EmbeddedBlock slot key value block = EmbeddedBlock
    { embeddedSlot :: slot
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
        (EmbeddedBlock slot key value block)
        (EmbeddedInverse key value inv)
        (Meta hash)
embeddedBackend backendTracer mutationTracer ops assetOps slotHash caller =
    pairInit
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

{- | An open store: a serialised writer, a reader that never waits for the
writer and sees one snapshot per transaction, and the operations the
service backend starts from.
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

{- | Open a store on a database whose families were opened with
'embeddedFamilies': recover an interrupted journal replay, take the
KVOnly operations and write the sentinel rollback point of a new store.
-}
openEmbeddedStore
    :: (GCompare ext, Ord key, Monoid key, Ord slot)
    => Tracer IO EmbedEvent
    -> EmbeddedConfig ext inv slot hash key value
    -> DB
    -> IO (EmbeddedStore ext inv slot hash key value)
openEmbeddedStore
    trace
    EmbeddedConfig
        { embeddedPrisms
        , embeddedContext = CSMTContext{fromKV, hashing}
        , embeddedJournal
        , embeddedNoHash
        , embeddedCallerCodecs
        , embeddedCallerInverse
        }
    db = do
        let database =
                mkRocksDBDatabase db
                    $ mkColumns (columnFamilies db)
                    $ embeddedCodecs
                        embeddedPrisms
                        embeddedCallerInverse
                        embeddedCallerCodecs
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
            when (isNothing tip)
                $ Store.armageddonSetup
                    EmbeddedRollbacks
                    Sentinel
                    (Just (embeddedNoHash, Nothing))
        pure
            EmbeddedStore
                { storeWrite = L.runTransaction runner
                , storeRead = L.runSpeculation database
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
