{- |
Module      : Embed.Smoke.Plain
Description : The same store with no columns of the embedder's own

The follower with the address tree and the asset tree and nothing
layered on top: the caller columns are 'NoColumns' and the caller
backend is 'idleBackend'.
-}
module Embed.Smoke.Plain
    ( PlainColumns
    , PlainStore
    , PlainTransaction
    , PlainPhase
    , withPlainStore
    , plainBackend
    )
where

import CSMT.Hashes (Hash)
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock
    , EmbeddedColumns
    , EmbeddedConfig (..)
    , EmbeddedInverse
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , NoColumns
    , embeddedBackend
    , embeddedFamilies
    , idleBackend
    , openEmbeddedStore
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( Meta
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , prisms
    , slotHash
    , withRocksDBFamilies
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend (Init)
import ChainFollower.Runner (Phase)
import Control.Lens (iso, prism')
import Control.Monad ((>=>))
import Control.Tracer (nullTracer)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Database.KV.Transaction (fromList)
import Database.RocksDB (BatchOp, ColumnFamily)

-- | The columns of a store without caller columns.
type PlainColumns =
    EmbeddedColumns
        NoColumns
        ()
        Point
        Hash
        LazyByteString
        LazyByteString

-- | The open store.
type PlainStore =
    EmbeddedStore
        NoColumns
        ()
        Point
        Hash
        LazyByteString
        LazyByteString

-- | A transaction over 'PlainColumns'.
type PlainTransaction =
    EmbeddedTransaction
        NoColumns
        ()
        Point
        Hash
        LazyByteString
        LazyByteString

-- | The state of the follower between blocks.
type PlainPhase =
    Phase
        IO
        ColumnFamily
        PlainColumns
        BatchOp
        (EmbeddedBlock Point Hash LazyByteString LazyByteString ())
        (EmbeddedInverse Hash LazyByteString LazyByteString ())
        (Meta Hash)

-- | Open a database for the store, open the store, run the action.
withPlainStore :: FilePath -> (PlainStore -> IO a) -> IO a
withPlainStore path action =
    withRocksDBFamilies
        path
        (embeddedFamilies [])
        (openEmbeddedStore nullTracer config >=> action)
  where
    config =
        EmbeddedConfig
            { embeddedPrisms = prisms
            , embeddedContext = context
            , embeddedJournal = iso BL.toStrict BL.fromStrict
            , embeddedNoHash = noHash armageddonParams
            , embeddedCallerCodecs = fromList []
            , embeddedCallerInverse = prism' (const "") (const (Just ()))
            }

-- | The follower's backend for the store.
plainBackend
    :: PlainStore
    -> Init
        IO
        PlainTransaction
        (EmbeddedBlock Point Hash LazyByteString LazyByteString ())
        (EmbeddedInverse Hash LazyByteString LazyByteString ())
        (Meta Hash)
plainBackend store =
    embeddedBackend
        nullTracer
        nullTracer
        (storeKVOnlyOps store)
        assetTreeOps
        slotHash
        idleBackend
