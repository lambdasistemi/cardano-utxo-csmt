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

import CSMT.MTS (Ops, ReplayEvent)
import Cardano.UTxOCSMT.Application.Database.Backend
    ( BackendEvent
    , MutationEvent
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns
    , Prisms
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( Meta
    , RollbackPoint
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation
    , WithSentinel
    )
import ChainFollower.Backend (Init)
import ChainFollower.Rollbacks.Column (RollbackKV)
import Control.Lens (Iso', Prism', type (:~:) (Refl))
import Control.Monad.IO.Class (MonadIO)
import Control.Tracer (Tracer)
import Data.ByteString (ByteString)
import Database.KV.Transaction
    ( Codecs
    , DMap
    , GCompare (..)
    , GEq (..)
    , GOrdering (..)
    , Transaction
    )
import Database.RocksDB (BatchOp, ColumnFamily, DB)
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
embeddedCodecs _ _ _ = error "embeddedCodecs: not implemented"

-- | Serialization of the rollback record of one embedded block.
embeddedRollbackPrism
    :: Prism' ByteString hash
    -> Prism' ByteString key
    -> Prism' ByteString value
    -> Prism' ByteString inv
    -> Prism'
        ByteString
        (RollbackPoint (EmbeddedInverse key value inv) (Meta hash))
embeddedRollbackPrism _ _ _ _ =
    error "embeddedRollbackPrism: not implemented"

{- | Names of the column families that follow the service's, in order:
the caller's, then the embedded rollbacks.
-}
embeddedFamilies :: [String] -> [String]
embeddedFamilies _ = error "embeddedFamilies: not implemented"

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
embeddedBackend _ _ _ _ _ _ = error "embeddedBackend: not implemented"

-- | A caller backend that writes nothing: the store has no caller columns.
idleBackend :: (Monad m, Monad t) => Init m t block () ()
idleBackend = error "idleBackend: not implemented"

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
openEmbeddedStore _ _ _ = error "openEmbeddedStore: not implemented"

{- | The point of the last block the transaction's snapshot holds. A
transaction that wrote a block itself must use that block's point.
-}
embeddedTip
    :: (GCompare ext, Ord slot)
    => EmbeddedTransaction
        ext
        inv
        slot
        hash
        key
        value
        (Maybe (WithSentinel slot))
embeddedTip = error "embeddedTip: not implemented"
