{- |
Module      : Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
Description : Maintenance of the asset tree column

The asset tree holds one leaf per (live output, distinct native asset
the output carries with positive quantity). Its leaf keys follow asset
key layout v1 ('assetLeafKey') and its leaf values are the address leaf
values of the same outputs.

This module writes only the asset tree column and, for the first UTxO of
a store, the marker in the configuration column; it reads the UTxO and
configuration columns and never writes the UTxO column. The caller owns
the transaction and the UTxO writes.
-}
module Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    , AssetTreeFailure (..)
    , LegacyStoreRefused (..)
    , mkAssetTreeOps
    )
where

import CSMT (FromKV (..), Hashing)
import CSMT.Deletion (deletingTreeOnly)
import CSMT.Insertion (insertingTreeOnly)
import CSMT.Interface (root)
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetDecodeFailure
    , assetPrefix
    , outputAssets
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Query
    ( hasAssetIndexMarker
    , putAssetIndexMarker
    , utxoSetIsEmpty
    )
import Control.Exception (Exception (..), throwIO)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import Database.KV.Transaction (Transaction)

-- | A stored output that the asset extraction refused.
newtype AssetTreeFailure
    = AssetOutputRefused AssetDecodeFailure
    deriving stock (Eq, Show)

instance Exception AssetTreeFailure

{- | The store holds a UTxO set that was written without the asset
tree. It is never answered from; it has to be re-synced.
-}
data LegacyStoreRefused = LegacyStoreRefused
    deriving stock (Eq, Show)

instance Exception LegacyStoreRefused where
    displayException LegacyStoreRefused =
        "the store holds a UTxO set written before the asset index"
            <> " existed; a re-sync is required: remove the database"
            <> " directory and sync again"

{- | Asset tree operations inside the caller's transaction.

'assetTreeInsert' takes the stored key and the stored value of an
output that is being created. 'assetTreeDelete' takes the stored key
and the stored value the output had.
-}
data AssetTreeOps m key value hash = AssetTreeOps
    { assetTreeInsert :: key -> value -> m ()
    , assetTreeDelete :: key -> value -> m ()
    , assetRootHash :: m (Maybe hash)
    }

{- | Build the operations from the address context of the store.

Every leaf is written with the key iso and the leaf value of the
address context, so an asset leaf carries the same value as the address
leaf of the same output and its key ends with the same tree key. An
output the extraction refuses fails the transaction.
-}
mkAssetTreeOps
    :: (MonadIO m)
    => FromKV key value hash
    -- ^ Key iso and leaf value of the address tree
    -> Hashing hash
    -> (value -> ByteString)
    -- ^ The stored output bytes of a value
    -> AssetTreeOps
        (Transaction m cf (Columns slot hash key value) op)
        key
        value
        hash
mkAssetTreeOps fromKV hashing storedBytes =
    AssetTreeOps
        { assetTreeInsert = \k v -> do
            ensureMarked
            forEachAsset v $ \prefix ->
                insertingTreeOnly
                    []
                    fromKV{treePrefix = const prefix}
                    hashing
                    AssetsCol
                    k
                    v
        , assetTreeDelete = \k v ->
            forEachAsset v $ \prefix ->
                deletingTreeOnly
                    []
                    fromKV{treePrefix = const prefix}
                    hashing
                    AssetsCol
                    k
                    v
        , assetRootHash = root hashing AssetsCol []
        }
  where
    -- The marker is written in the transaction of the first UTxO of a
    -- store; a store that holds UTxOs without it was written before the
    -- asset tree and fails closed.
    ensureMarked = do
        marked <- hasAssetIndexMarker
        unless marked $ do
            empty <- utxoSetIsEmpty
            if empty
                then putAssetIndexMarker
                else liftIO $ throwIO LegacyStoreRefused

    forEachAsset v act =
        case outputAssets (storedBytes v) of
            Left failure ->
                liftIO $ throwIO $ AssetOutputRefused failure
            Right assets ->
                mapM_ (act . assetPrefix . fst) assets
