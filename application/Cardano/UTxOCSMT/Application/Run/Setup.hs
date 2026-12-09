module Cardano.UTxOCSMT.Application.Run.Setup
    ( SetupResult (..)
    , setupDB
    , checkAssetIndex
    , openStore
    )
where

-- \|
-- Module      : Cardano.UTxOCSMT.Application.Run.Setup
-- Description : Database initialization
-- Copyright   : (c) Paolo Veronelli, 2024
-- License     : Apache-2.0
--
-- This module handles database setup, including detection of existing
-- data and initialization of new databases from genesis.

import CSMT.Hashes (Hash)
import CSMT.MTS (DbState (..), Ops, ReadyState (..))
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams
    , setup
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    , LegacyStoreRefused (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Query
    ( getBaseCheckpoint
    , hasAssetIndexMarker
    , putBaseCheckpoint
    , utxoSetIsEmpty
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , CSMTOps (..)
    , RunTransaction (..)
    , openCSMTOps
    )
import Cardano.UTxOCSMT.Application.Database.RocksDB
    ( newRunRocksDBTransaction
    , newRunRocksDBTransactionUnguarded
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( assetTreeOps
    , context
    , decodePoint
    , encodePoint
    , prisms
    )
import Cardano.UTxOCSMT.Application.Run.Traces
    ( MainTraces (..)
    )
import Cardano.UTxOCSMT.Bootstrap.Genesis
    ( genesisEpochSlots
    , genesisNetworkMagic
    , genesisSecurityParam
    , genesisStabilityWindow
    , genesisUtxoPairs
    , readByronGenesisUtxoPairs
    , readShelleyGenesis
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import Control.Exception (throwIO)
import Control.Lens (iso)
import Control.Monad (forM_, when)
import Control.Tracer (Tracer)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Tracer.TraceWith
    ( contra
    , trace
    , pattern TraceWith
    )
import Data.Word (Word64)
import Database.KV.Transaction qualified as L
import Database.RocksDB (BatchOp, ColumnFamily, DB)
import MTS.Interface qualified as MTS (Mode (..))
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Magic (NetworkMagic)
import Ouroboros.Network.Point (WithOrigin (..))

{- | Result of database setup containing the starting point
for chain sync.
-}
data SetupResult = SetupResult
    { setupStartingPoint :: Point
    -- ^ Starting point for chain sync (Origin or stored checkpoint)
    , setupIsGenesis :: Bool
    -- ^ True if the DB was freshly initialized (no prior data)
    , setupSecurityParam :: Word64
    -- ^ Security parameter k from genesis
    , setupStabilityWindow :: Word64
    -- ^ Stability window in slots: @ceiling(3k\/f)@
    , setupNetworkMagic :: NetworkMagic
    -- ^ Network magic derived from shelley-genesis.json
    , setupEpochSlots :: Word64
    -- ^ Byron epoch slots derived from genesis (10 * k)
    }

{- | Set up the database, potentially bootstrapping from genesis.

This function handles three scenarios:

  1. Existing database: Returns the stored checkpoint
  2. New database with genesis file: Inserts genesis UTxOs,
     starts from Origin
  3. New database without bootstrap: Initializes empty database
-}
setupDB
    :: Tracer IO MainTraces
    -- ^ Tracer for logging setup events
    -> FilePath
    -- ^ Path to shelley-genesis.json (always required)
    -> Maybe FilePath
    {- ^ Optional path to byron-genesis.json for genesis
    bootstrap
    -}
    -> ArmageddonParams Hash
    -- ^ Parameters for database initialization
    -> CSMTOps
        ( L.Transaction
            IO
            ColumnFamily
            (Columns Point Hash LazyByteString LazyByteString)
            BatchOp
        )
        LazyByteString
        LazyByteString
        Hash
    -- ^ CSMT operations (insert, delete, root hash)
    -> RunTransaction
        ColumnFamily
        BatchOp
        Point
        Hash
        LazyByteString
        LazyByteString
        IO
    -- ^ Database transaction runner
    -> IO SetupResult
    -- ^ Setup result with starting point
setupDB
    TraceWith{contra, trace}
    genesisFilePath
    mByronGenesisFile
    armageddonParams
    ops
    runner@RunTransaction{transact} = do
        -- Refuse a store written before the asset tree
        checkAssetIndex runner
        -- Check checkpoint first
        mCheckpoint <- transact $ getBaseCheckpoint decodePoint
        case mCheckpoint of
            Just point -> do
                (k, sw, magic, es, _) <- loadGenesis
                trace $ NotEmpty point
                return
                    SetupResult
                        { setupStartingPoint = point
                        , setupIsGenesis = False
                        , setupSecurityParam = k
                        , setupStabilityWindow = sw
                        , setupNetworkMagic = magic
                        , setupEpochSlots = es
                        }
            -- No legacy checkpoint: either fresh DB
            -- or Runner-based follower (stores rollback
            -- points but not legacy checkpoints).
            -- In both cases, regularSetup seeds genesis
            -- only if the CSMT is empty.
            Nothing -> regularSetup
      where
        -- \| Load genesis and extract parameters + UTxO pairs
        loadGenesis
            :: IO
                ( Word64
                , Word64
                , NetworkMagic
                , Word64
                , [(LazyByteString, LazyByteString)]
                )
        loadGenesis = do
            g <- readShelleyGenesis genesisFilePath
            pure
                ( genesisSecurityParam g
                , genesisStabilityWindow g
                , genesisNetworkMagic g
                , genesisEpochSlots g
                , genesisUtxoPairs g
                )

        originPoint :: Point
        originPoint = Network.Point Origin

        regularSetup = do
            setup (contra New) runner armageddonParams
            (k, sw, magic, es, shelleyPairs) <- loadGenesis
            -- Load Byron genesis UTxOs
            byronPairs <- case mByronGenesisFile of
                Just path -> readByronGenesisUtxoPairs path
                Nothing -> pure []
            let pairs = byronPairs ++ shelleyPairs
                hasGenesis = not (null pairs)
            transact $ do
                forM_ pairs $ \(key, value) -> do
                    assetTreeInsert assetTreeOps key value
                    csmtInsert ops key value
                putBaseCheckpoint
                    decodePoint
                    encodePoint
                    originPoint
            when hasGenesis
                $ trace
                $ GenesisBootstrap (length pairs)
            return
                SetupResult
                    { setupStartingPoint = originPoint
                    , setupIsGenesis = True
                    , setupSecurityParam = k
                    , setupStabilityWindow = sw
                    , setupNetworkMagic = magic
                    , setupEpochSlots = es
                    }

{- | Refuse a store whose UTxO set was written without the asset tree.
A store without UTxOs is accepted and left unmarked: its marker is
written in the transaction of its first UTxO.
-}
checkAssetIndex
    :: RunTransaction
        ColumnFamily
        BatchOp
        Point
        Hash
        LazyByteString
        LazyByteString
        IO
    -> IO ()
checkAssetIndex RunTransaction{transact} = do
    legacy <- transact $ do
        marked <- hasAssetIndexMarker
        empty <- utxoSetIsEmpty
        pure (not marked && not empty)
    when legacy $ throwIO LegacyStoreRefused

{- | Open the store's operations the way the application does: run
crash recovery of an interrupted journal replay, then take the KVOnly
operations.
-}
openStore
    :: Tracer IO MainTraces
    -- ^ Tracer for recovery and replay events
    -> DB
    -> IO
        ( RunTransaction
            ColumnFamily
            BatchOp
            Point
            Hash
            LazyByteString
            LazyByteString
            IO
        , Ops
            'MTS.KVOnly
            IO
            ColumnFamily
            (Columns Point Hash LazyByteString LazyByteString)
            BatchOp
            LazyByteString
            LazyByteString
            Hash
        )
openStore TraceWith{trace} db = do
    runner@RunTransaction{transact} <-
        newRunRocksDBTransaction db prisms
    let RunTransaction{transact = transactUnguarded} =
            newRunRocksDBTransactionUnguarded db prisms
        CSMTContext{fromKV = fkv, hashing = h} = context
    dbState <-
        openCSMTOps
            4
            1000
            (iso BL.toStrict BL.fromStrict)
            fkv
            h
            transact
            transactUnguarded
            (trace . JournalReplay)
    let resolve (NeedsRecovery recover) = do
            trace DbNeedsRecovery
            st <- recover
            trace DbRecoveryDone
            resolve st
        resolve (Ready (ChooseKVOnly kvOps)) = do
            trace DbReadyKVOnly
            pure kvOps
        resolve (Ready (ChooseFull _)) =
            fail "openCSMTOps: unexpected ChooseFull"
    kvOnlyOps <- resolve dbState
    pure (runner, kvOnlyOps)
