{- |
Module      : Embed.Smoke
Description : The embedder's store: the trees plus transactions by identifier

Wires the embedder's column ("Embed.Smoke.Transactions") to the
embedding surface of cardano-utxo-csmt: one store, one follower, and
reads that run inside one transaction.
-}
module Embed.Smoke
    ( -- * Types
      SmokeColumns
    , SmokeStore
    , SmokeTransaction
    , SmokeBlock
    , SmokePhase

      -- * Lifecycle
    , withSmokeStore
    , smokeBackend

      -- * Reads
    , AddressReads (..)
    , addressReads
    , assetReads
    , assetContext
    , transactionRead
    )
where

import CSMT.Hashes (Hash, generateInclusionProof)
import Cardano.UTxOCSMT.Application.Database.AssetQuery
    ( AssetAnswer
    , AssetContext (..)
    , queryAssetHolders
    )
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock
    , EmbeddedColumns (..)
    , EmbeddedConfig (..)
    , EmbeddedInverse
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , embeddedBackend
    , embeddedFamilies
    , openEmbeddedStore
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( Meta
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , queryByAddress
    , queryMerkleRoot
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( WithSentinel
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , hashAddressKey
    , prisms
    , slotHash
    , withRocksDBFamilies
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend (Init)
import ChainFollower.Runner (Phase)
import Control.Lens (iso)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Database.KV.Transaction (mapColumns)
import Database.RocksDB (BatchOp, ColumnFamily)
import Embed.Smoke.Transactions
    ( TransactionBlock
    , TransactionColumns
    , TransactionInverse
    , lookupTransaction
    , transactionCodecs
    , transactionFamilies
    , transactionInversePrism
    , transactionsBackend
    )

-- | The columns of the store: the trees' and the embedder's.
type SmokeColumns =
    EmbeddedColumns
        TransactionColumns
        TransactionInverse
        Point
        Hash
        LazyByteString
        LazyByteString

-- | The open store.
type SmokeStore =
    EmbeddedStore
        TransactionColumns
        TransactionInverse
        Point
        Hash
        LazyByteString
        LazyByteString

-- | A transaction over 'SmokeColumns'.
type SmokeTransaction =
    EmbeddedTransaction
        TransactionColumns
        TransactionInverse
        Point
        Hash
        LazyByteString
        LazyByteString

-- | One block: UTxO operations and transactions.
type SmokeBlock =
    EmbeddedBlock Point LazyByteString LazyByteString TransactionBlock

-- | The state of the follower between blocks.
type SmokePhase =
    Phase
        IO
        ColumnFamily
        SmokeColumns
        BatchOp
        SmokeBlock
        ( EmbeddedInverse
            LazyByteString
            LazyByteString
            TransactionInverse
        )
        (Meta Hash)

-- | Open a database for the store, open the store, run the action.
withSmokeStore :: FilePath -> (SmokeStore -> IO a) -> IO a
withSmokeStore path action =
    withRocksDBFamilies path (embeddedFamilies transactionFamilies)
        $ \db -> openEmbeddedStore nullTracer config db >>= action
  where
    config =
        EmbeddedConfig
            { embeddedPrisms = prisms
            , embeddedContext = context
            , embeddedJournal = iso BL.toStrict BL.fromStrict
            , embeddedNoHash = noHash armageddonParams
            , embeddedCallerCodecs = transactionCodecs
            , embeddedCallerInverse = transactionInversePrism
            }

-- | The follower's backend for the store.
smokeBackend
    :: SmokeStore
    -> Init
        IO
        (SmokeTransaction)
        SmokeBlock
        ( EmbeddedInverse
            LazyByteString
            LazyByteString
            TransactionInverse
        )
        (Meta Hash)
smokeBackend store =
    embeddedBackend
        nullTracer
        nullTracer
        (storeKVOnlyOps store)
        assetTreeOps
        slotHash
        transactionsBackend

-- | What an address query answers.
data AddressReads = AddressReads
    { addressUtxos :: [(LazyByteString, LazyByteString)]
    -- ^ Outputs at the address: reference and stored bytes
    , addressProof :: Maybe (LazyByteString, ByteString)
    -- ^ Inclusion proof of the first of them, with its bytes
    , addressRoot :: Maybe Hash
    -- ^ The address root the proof is against
    }

-- | The outputs at an address (raw address bytes), one proof and the root.
addressReads :: ByteString -> SmokeTransaction AddressReads
addressReads addressBytes = mapColumns InUtxo $ do
    let CSMTContext{fromKV, hashing} = context
    utxos <- queryByAddress fromKV (hashAddressKey addressBytes)
    proof <- case utxos of
        [] -> pure Nothing
        (k, _) : _ -> generateInclusionProof fromKV KVCol CSMTCol k
    root <- queryMerkleRoot hashing
    pure
        AddressReads
            { addressUtxos = utxos
            , addressProof = proof
            , addressRoot = root
            }

-- | How asset answers are built and checked for this store.
assetContext :: AssetContext LazyByteString LazyByteString Hash
assetContext =
    AssetContext
        { assetFromKV = fromKV context
        , assetHashing = hashing context
        , assetStoredBytes = BL.toStrict
        , assetFromBytes = BL.fromStrict
        }

{- | The holders of an asset at the given point, and the asset root the
answer is verified against.
-}
assetReads
    :: Maybe (WithSentinel Point)
    -> AssetId
    -> SmokeTransaction
        (AssetAnswer Point LazyByteString Hash, Maybe Hash)
assetReads tip asset =
    mapColumns InUtxo
        $ (,)
            <$> queryAssetHolders assetContext tip asset
            <*> assetRootHash assetTreeOps

-- | The transaction stored under an identifier.
transactionRead :: ByteString -> SmokeTransaction (Maybe ByteString)
transactionRead = mapColumns InCaller . lookupTransaction
