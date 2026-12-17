{- | A small generated chain, the way blocks are fed to a store, and what
is read back from it. Nothing here is expected to be right about the
store: expected values come from the chain, not from a run.
-}
module Embed.Smoke.Fixture
    ( -- * The chain
      Output (..)
    , Block (..)
    , chain
    , outputsOf
    , unspentAfter
    , txId
    , txBytes
    , outputKey
    , outputBytes
    , addressOf
    , coinAsset
    , otherAsset

      -- * Feeding blocks
    , point
    , smokeBlock
    , plainBlock
    , serviceBlock
    , feed

      -- * Reading back
    , Observed (..)
    , observeCommon
    , observeState
    , observeSmoke
    , observeSmokeState
    )
where

import CSMT.Hashes (Hash)
import Cardano.Crypto.Hash.Class qualified as Crypto
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Tx.Out (mkBasicTxOut)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Binary (natVersion, serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , PolicyID (..)
    , multiAssetFromList
    )
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock (..)
    , EmbeddedColumns (..)
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , embeddedTip
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    , mkAssetId
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , queryMerkleRoot
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    , WithSentinel (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , decodePoint
    , slotHash
    )
import Cardano.UTxOCSMT.Application.UTxOs (unsafeMkTxIn)
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Rollbacks.Column (RollbackCol)
import ChainFollower.Rollbacks.Store qualified as Store
import ChainFollower.Runner
    ( Phase
    , processBlock
    )
import Codec.Serialise (serialise)
import Control.Monad (foldM)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Database.KV.Transaction
    ( GCompare
    , Transaction
    , mapColumns
    , query
    )
import Database.RocksDB (BatchOp, ColumnFamily)
import Embed.Smoke (SmokeBlock, SmokeStore, transactionRead)
import Embed.Smoke.Transactions (TransactionBlock)

-- | An output: its number, the number of its address and an asset it holds.
data Output = Output
    { outputNumber :: Int
    , outputAddress :: Int
    , outputAsset :: Maybe (ByteString, Integer)
    }

-- | A block creates outputs and spends outputs of earlier blocks.
data Block = Block
    { blockNumber :: Int
    , blockCreates :: [Output]
    , blockSpends :: [Int]
    }

{- | Six blocks, nine outputs, two assets and two addresses (1 and 2).
Block 5 spends two outputs, block 6 creates an output at address 1 with
the asset that block 3 and block 1 already put there.
-}
chain :: [Block]
chain =
    [ Block 1 [Output 1 1 (Just ("coin", 25)), Output 2 2 Nothing] []
    , Block
        2
        [Output 3 1 (Just ("coin", 7)), Output 4 2 (Just ("other", 5))]
        []
    , Block 3 [Output 5 1 (Just ("coin", 11))] [1]
    , Block
        4
        [Output 6 2 (Just ("coin", 3)), Output 7 1 (Just ("other", 2))]
        [3]
    , Block 5 [Output 8 1 (Just ("coin", 1))] [2, 4]
    , Block 6 [Output 9 1 (Just ("coin", 4))] []
    ]

-- | Every output of the chain, by number.
outputsOf :: [Block] -> [Output]
outputsOf = concatMap blockCreates

-- | The outputs that are unspent after the given blocks.
unspentAfter :: [Block] -> [Int]
unspentAfter blocks =
    [ outputNumber o
    | o <- outputsOf blocks
    , outputNumber o `notElem` concatMap blockSpends blocks
    ]

-- | The identifier of the transaction that created output @n@.
txId :: Int -> ByteString
txId n = BS.pack (fromIntegral n : replicate 31 9)

-- | The bytes of that transaction.
txBytes :: Int -> ByteString
txBytes n = "transaction " <> BS8.pack (show n)

-- | The reference of output @n@, as the store keys it.
outputKey :: Int -> LazyByteString
outputKey n = unsafeMkTxIn (SBS.toShort (txId n)) 0

coinPolicy :: ByteString
coinPolicy = BS.replicate 28 0xC0

-- | The asset named @coin@.
coinAsset :: AssetId
coinAsset = either (error . show) id (mkAssetId coinPolicy "coin")

-- | The asset named @other@.
otherAsset :: AssetId
otherAsset = either (error . show) id (mkAssetId coinPolicy "other")

address :: Int -> Addr
address a =
    Addr
        Mainnet
        ( KeyHashObj
            ( KeyHash
                ( Crypto.UnsafeHash
                    (SBS.pack (replicate 28 (fromIntegral a)))
                )
            )
        )
        StakeRefNull

-- | The raw bytes of address number @a@.
addressOf :: Int -> ByteString
addressOf = serialiseAddr . address

-- | The stored bytes of an output.
outputBytes :: Output -> LazyByteString
outputBytes Output{outputAddress, outputAsset} =
    BL.fromStrict
        $ serialize' (natVersion @11)
        $ mkBasicTxOut @ConwayEra
            (address outputAddress)
            ( MaryValue
                (Coin 2_000_000)
                ( multiAssetFromList
                    [ ( PolicyID
                            ( ScriptHash
                                (Crypto.UnsafeHash (SBS.toShort coinPolicy))
                            )
                      , AssetName (SBS.toShort name)
                      , quantity
                      )
                    | Just (name, quantity) <- [outputAsset]
                    ]
                )
            )

-- | The chain point of the n-th block.
point :: Int -> Point
point n =
    fromMaybe (error "point")
        $ decodePoint
        $ BL.toStrict
        $ serialise
            ( 1 :: Word
            , fromIntegral n :: Word64
            , BS.pack (replicate 31 0 <> [fromIntegral n])
            )

-- | What the service backend receives.
serviceBlock
    :: Block -> (Point, [Operation LazyByteString LazyByteString])
serviceBlock Block{blockNumber, blockCreates, blockSpends} =
    ( point blockNumber
    , [Delete (outputKey n) | n <- blockSpends]
        <> [ Insert (outputKey (outputNumber o)) (outputBytes o)
           | o <- blockCreates
           ]
    )

-- | The hash the header of block @n@ names as its parent's.
parentOf :: Int -> Hash
parentOf 1 = noHash armageddonParams
parentOf n = slotHash (point (n - 1))

-- | What the embedded backend receives: also one transaction per output.
smokeBlock :: Block -> SmokeBlock
smokeBlock b =
    EmbeddedBlock
        { embeddedSlot = slot
        , embeddedParent = parentOf (blockNumber b)
        , embeddedOperations = operations
        , embeddedPayload = transactions
        }
  where
    (slot, operations) = serviceBlock b
    transactions :: TransactionBlock
    transactions =
        [ (txId n, txBytes n)
        | n <- outputNumber <$> blockCreates b
        ]

-- | What the embedded backend receives when it has no caller columns.
plainBlock
    :: Block
    -> EmbeddedBlock Point Hash LazyByteString LazyByteString ()
plainBlock b = (smokeBlock b){embeddedPayload = ()}

{- | Feed blocks through the chain follower's runner: the first
@restoring@ blocks in restoration, the next one starts following.
-}
feed
    :: (GCompare col)
    => (forall a. Transaction IO ColumnFamily col BatchOp a -> IO a)
    -> RollbackCol col (WithSentinel Point) inv meta
    -> (Block -> block)
    -> Int
    -> [Block]
    -> Phase IO ColumnFamily col BatchOp block inv meta
    -> IO (Phase IO ColumnFamily col BatchOp block inv meta)
feed write rollbackCol toBlock restoring blocks phase0 =
    foldM step phase0 blocks
  where
    step phase b =
        processBlock
            nullTracer
            (blockNumber b > restoring)
            write
            rollbackCol
            1000
            (Value (point (blockNumber b)))
            (toBlock b)
            phase

-- | What is read back, in one snapshot.
data Observed = Observed
    { observedOutputs :: [Maybe LazyByteString]
    -- ^ Output 1 to 9 as stored
    , observedAddressRoot :: Maybe Hash
    , observedAssetRoot :: Maybe Hash
    , observedTip :: Maybe (WithSentinel Point)
    , observedPoints :: Int
    -- ^ Rollback points held
    , observedTransactions :: [Maybe ByteString]
    -- ^ Transaction 1 to 9, empty when the store has no such column
    }
    deriving stock (Eq, Show)

-- | The part of the observation every embedded store has.
observeCommon
    :: (GCompare ext)
    => EmbeddedTransaction
        ext
        inv
        Point
        Hash
        LazyByteString
        LazyByteString
        Observed
observeCommon = do
    state <- observeState
    points <- length <$> Store.queryHistory EmbeddedRollbacks
    pure state{observedPoints = points}

{- | The observation without the rollback history: it reads no rollback
record but the last one, so it can be taken of a store that holds an
unreadable record. The number of points is left at zero.
-}
observeState
    :: (GCompare ext)
    => EmbeddedTransaction
        ext
        inv
        Point
        Hash
        LazyByteString
        LazyByteString
        Observed
observeState = do
    outputs <-
        mapM
            (mapColumns InUtxo . query KVCol . outputKey)
            [1 .. 9]
    let CSMTContext{hashing} = context
    addressRoot <- mapColumns InUtxo (queryMerkleRoot hashing)
    assetRoot <- mapColumns InUtxo (assetRootHash assetTreeOps)
    tip <- embeddedTip
    pure
        Observed
            { observedOutputs = outputs
            , observedAddressRoot = addressRoot
            , observedAssetRoot = assetRoot
            , observedTip = tip
            , observedPoints = 0
            , observedTransactions = []
            }

-- | The observation of the store with transactions.
observeSmoke :: SmokeStore -> IO Observed
observeSmoke store = storeRead store $ do
    observed <- observeCommon
    transactions <- mapM (transactionRead . txId) [1 .. 9]
    pure observed{observedTransactions = transactions}

-- | The observation of the store with transactions, without the history.
observeSmokeState :: SmokeStore -> IO Observed
observeSmokeState store = storeRead store $ do
    observed <- observeState
    transactions <- mapM (transactionRead . txId) [1 .. 9]
    pure observed{observedTransactions = transactions}
