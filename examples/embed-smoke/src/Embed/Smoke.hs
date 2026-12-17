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
    , SmokeDatabase
    , withSmokeDatabase
    , withSmokeDatabaseVia
    , withSmokeStore
    , smokeBackend

      -- * Reads
    , AddressEntry (..)
    , AddressReads (..)
    , addressReads
    , verifyAddressEntry
    , assetReads
    , assetContext
    , transactionRead
    )
where

import CSMT.Hashes (Hash, generateInclusionProof, parseProof)
import CSMT.Interface (FromKV (..))
import CSMT.Proof.Insertion (InclusionProof (..))
import CSMT.Proof.Insertion qualified as Proof
import Cardano.UTxOCSMT.Application.Database.AssetQuery
    ( AssetAnswer
    , AssetContext (..)
    , queryAssetHolders
    )
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock
    , EmbeddedColumns (..)
    , EmbeddedConfig (..)
    , EmbeddedDatabase
    , EmbeddedInverse
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , embeddedBackend
    , embeddedDatabase
    , embeddedFamilies
    , openEmbeddedStoreOn
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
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
import Control.Lens (iso, view)
import Control.Monad (forM)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Database.KV.Transaction (mapColumns)
import Database.RocksDB (BatchOp, ColumnFamily, DB)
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
    EmbeddedBlock
        Point
        Hash
        LazyByteString
        LazyByteString
        TransactionBlock

-- | The state of the follower between blocks.
type SmokePhase =
    Phase
        IO
        ColumnFamily
        SmokeColumns
        BatchOp
        SmokeBlock
        ( EmbeddedInverse
            Hash
            LazyByteString
            LazyByteString
            TransactionInverse
        )
        (Meta Hash)

-- | Open a database for the store, open the store, run the action.
withSmokeStore :: FilePath -> (SmokeStore -> IO a) -> IO a
withSmokeStore path action = withSmokeDatabase path (const action)

-- | The same, with the database handle for the action to see.
withSmokeDatabase :: FilePath -> (DB -> SmokeStore -> IO a) -> IO a
withSmokeDatabase = withSmokeDatabaseVia id

-- | The database of the store as the column library sees it.
type SmokeDatabase =
    EmbeddedDatabase
        TransactionColumns
        TransactionInverse
        Point
        Hash
        LazyByteString
        LazyByteString

{- | The same, with a wrapper around the database the store is opened on
(to trace or count what the store does to it).
-}
withSmokeDatabaseVia
    :: (SmokeDatabase -> SmokeDatabase)
    -> FilePath
    -> (DB -> SmokeStore -> IO a)
    -> IO a
withSmokeDatabaseVia wrap path action =
    withRocksDBFamilies
        path
        (embeddedFamilies transactionFamilies)
        ( \db ->
            openEmbeddedStoreOn
                nullTracer
                smokeConfig
                (wrap (embeddedDatabase smokeConfig db))
                >>= action db
        )

-- | What the store needs to know about its columns.
smokeConfig
    :: EmbeddedConfig
        TransactionColumns
        TransactionInverse
        Point
        Hash
        LazyByteString
        LazyByteString
smokeConfig =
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
        SmokeTransaction
        SmokeBlock
        ( EmbeddedInverse
            Hash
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

-- | One output at an address with the proof that it is a leaf of the tree.
data AddressEntry = AddressEntry
    { entryOutput :: LazyByteString
    -- ^ The output reference
    , entryBytes :: LazyByteString
    -- ^ The stored output bytes
    , entryProof :: Maybe ByteString
    -- ^ Inclusion proof of the output; absent if the tree has none
    }
    deriving stock (Eq, Show)

-- | What an address query answers.
data AddressReads = AddressReads
    { addressEntries :: [AddressEntry]
    -- ^ Every output at the address, each with its own proof
    , addressRoot :: Maybe Hash
    -- ^ The address root the proofs are against
    }

-- | The outputs at an address (raw address bytes), each with a proof, and the root.
addressReads :: ByteString -> SmokeTransaction AddressReads
addressReads addressBytes = mapColumns InUtxo $ do
    let CSMTContext{fromKV, hashing} = context
    utxos <- queryByAddress fromKV (hashAddressKey addressBytes)
    entries <- forM utxos $ \(output, bytes) -> do
        proved <- generateInclusionProof fromKV KVCol CSMTCol output
        pure
            AddressEntry
                { entryOutput = output
                , entryBytes = bytes
                , entryProof = snd <$> proved
                }
    root <- queryMerkleRoot hashing
    pure AddressReads{addressEntries = entries, addressRoot = root}

{- | Does the proof show that this output, with these bytes, is a leaf of
the address tree under this address and this root? The key the proof
proves is the address key followed by the output reference, the value it
proves is the leaf value of the bytes, and the root it computes is the
trusted one. A proof of another output, of an output at another address
or against another root is refused.
-}
verifyAddressEntry
    :: ByteString
    -- ^ The address that was queried, raw bytes
    -> Maybe Hash
    -- ^ The trusted address root
    -> AddressEntry
    -> Bool
verifyAddressEntry
    addressBytes
    trusted
    AddressEntry{entryOutput, entryBytes, entryProof} =
        fromMaybe False $ do
            root <- trusted
            proof <- entryProof >>= parseProof
            let FromKV{isoK, fromV} = fromKV context
            pure
                $ proofKey proof
                    == hashAddressKey addressBytes <> view isoK entryOutput
                    && proofValue proof == fromV entryBytes
                    && Proof.verifyInclusionProof (hashing context) root proof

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
