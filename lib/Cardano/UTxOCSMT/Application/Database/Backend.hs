module Cardano.UTxOCSMT.Application.Database.Backend
    ( -- * Backend Init
      createBackend
    , BackendEvent (..)
    , MutationEvent (..)

      -- * Re-exports for Application.hs
    , Backend.Init (..)
    , Runner.Phase (..)
    , Runner.RunnerEvent (..)
    , Runner.processBlock
    , Runner.rollbackTo
    , Runner.rollbackCount
    , Store.RollbackResult (..)
    , Store.queryTip
    , Store.armageddonCleanup
    , Store.armageddonSetup
    , Store.queryHistory
    ) where

-- \|
-- Module      : Cardano.UTxOCSMT.Application.Database.Backend
-- Description : Chain follower backend for UTxO CSMT
-- Copyright   : (c) Paolo Veronelli, 2026
-- License     : Apache-2.0
--
-- Builds a 'Backend.Init' for the UTxO CSMT application
-- using the chain-follower Runner API. This replaces the
-- old Update\/State\/SplitMode machinery.
--
-- The backend provides:
--
-- \* __Restoring__: KVOnly CSMT operations (no inverses)
-- \* __Following__: Full CSMT operations with inverse
--   computation and merkle root metadata
--
-- The Runner handles all rollback infrastructure:
-- storing rollback points, rollbackTo, pruning.

import CSMT.MTS (Ops, kvCommon, toFull)
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTOps (..)
    , fullOpsToCSMTOps
    , kvCommonToCSMTOps
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    )
import ChainFollower.Backend qualified as Backend
import ChainFollower.Rollbacks.Store qualified as Store
import ChainFollower.Runner qualified as Runner
import Control.Monad (forM, forM_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Tracer (Tracer, traceWith)
import Database.KV.Transaction
    ( Transaction
    , query
    )
import MTS.Interface qualified as MTS (Mode (..))

-- | Events emitted by the CSMT backend.
data BackendEvent
    = -- | MTS journal replay started.
      ReplayStarted
    | -- | MTS journal replay completed.
      ReplayCompleted
    deriving stock (Show, Eq)

-- | Per-mutation trace events.
data MutationEvent slot key value
    = -- | Key inserted during restoration.
      RestoreInsert slot key value
    | -- | Key deleted during restoration.
      RestoreDelete slot key
    | -- | Key inserted during following.
      FollowInsert slot key value
    | -- | Key deleted during following.
      FollowDelete slot key
    deriving stock (Show, Eq)

-- | Create the backend Init for UTxO CSMT.
createBackend
    :: ( Ord key
       , Show slot
       , MonadFail m
       , MonadIO m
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
        ( Transaction
            m
            cf
            (Columns slot hash key value)
            op
        )
        key
        value
        hash
    -> (slot -> hash)
    -> Backend.Init
        m
        ( Transaction
            m
            cf
            (Columns slot hash key value)
            op
        )
        (slot, [Operation key value])
        [Operation key value]
        (hash, Maybe hash)
createBackend backendTracer mutationTracer ops assetOps slotHash =
    Backend.Init
        { Backend.start =
            pure $ mkRestoring kvCSMTOps
        }
  where
    kvCSMTOps = kvCommonToCSMTOps (kvCommon ops)

    -- The asset tree follows every change of the UTxO column, in the
    -- same transaction, reading the replaced value before it goes.
    putAsset k v = do
        old <- query KVCol k
        forM_ old (assetTreeDelete assetOps k)
        assetTreeInsert assetOps k v
    dropAsset k =
        query KVCol k >>= mapM_ (assetTreeDelete assetOps k)

    mkRestoring csmtOps =
        Backend.Restoring
            { Backend.restore =
                \(slot, operations) -> do
                    forM_ operations $ \case
                        Insert k v -> do
                            liftIO
                                $ traceWith
                                    mutationTracer
                                    (RestoreInsert slot k v)
                            putAsset k v
                            csmtInsert csmtOps k v
                        Delete k -> do
                            liftIO
                                $ traceWith
                                    mutationTracer
                                    (RestoreDelete slot k)
                            dropAsset k
                            csmtDelete csmtOps k
                    pure $ mkRestoring csmtOps
            , Backend.toFollowing = do
                liftIO $ traceWith backendTracer ReplayStarted
                mFull <- liftIO (toFull ops)
                liftIO $ traceWith backendTracer ReplayCompleted
                case mFull of
                    Just fullOps ->
                        pure
                            $ mkFollowing
                                (fullOpsToCSMTOps fullOps)
                    Nothing ->
                        fail
                            "mkRestoring: toFull failed"
            }

    mkFollowing csmtOps =
        Backend.Following
            { Backend.follow =
                \(slot, operations) -> do
                    invs <-
                        forM operations $ \case
                            Insert k v -> do
                                liftIO
                                    $ traceWith
                                        mutationTracer
                                        (FollowInsert slot k v)
                                putAsset k v
                                csmtInsert csmtOps k v
                                pure [Delete k]
                            Delete k -> do
                                liftIO
                                    $ traceWith
                                        mutationTracer
                                        (FollowDelete slot k)
                                mx <- query KVCol k
                                forM_ mx (assetTreeDelete assetOps k)
                                csmtDelete csmtOps k
                                case mx of
                                    Nothing ->
                                        error
                                            $ "Backend.follow:"
                                                <> " cannot invert"
                                                <> " Delete at slot "
                                                <> show slot
                                    Just x ->
                                        pure [Insert k x]
                    let inverseOps =
                            reverse (concat invs)
                    merkleRoot <-
                        csmtRootHash csmtOps
                    pure
                        ( inverseOps
                        , Just
                            ( slotHash slot
                            , merkleRoot
                            )
                        , mkFollowing csmtOps
                        )
            , Backend.toRestoring =
                pure $ mkRestoring kvCSMTOps
            , Backend.applyInverse =
                \inverseOps ->
                    forM_ inverseOps $ \case
                        Insert k v -> do
                            putAsset k v
                            csmtInsert csmtOps k v
                        Delete k -> do
                            dropAsset k
                            csmtDelete csmtOps k
            }
