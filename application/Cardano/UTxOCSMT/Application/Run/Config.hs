module Cardano.UTxOCSMT.Application.Run.Config
    ( withRocksDB
    , withRocksDBFamilies
    , config
    , armageddonParams
    , context
    , assetTreeOps
    , prisms
    , slotHash
    , encodePoint
    , decodePoint
    , hashAddressKey
    )
where

-- \|
-- Module      : Cardano.UTxOCSMT.Application.Run.Config
-- Description : Database configuration and schema definitions
-- Copyright   : (c) Paolo Veronelli, 2024
-- License     : Apache-2.0
--
-- This module provides the database configuration for RocksDB, including
-- column family setup, serialization prisms for encoding/decoding values,
-- and the CSMT context for hashing operations.

import CSMT (FromKV (..), Key)
import CSMT.Hashes
    ( Hash (..)
    , byteStringToKey
    , fromKVHashes
    , hashHashing
    , isoHash
    , mkHash
    , renderHash
    )
import Cardano.Ledger.Address (unCompactAddr)
import Cardano.Ledger.Babbage.TxOut (BabbageTxOut)
import Cardano.Ledger.Binary (decodeFull, natVersion)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (compactAddrTxOutL)
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps
    , LegacyStoreRefused (..)
    , mkAssetTreeOps
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns
    , Prisms (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import Codec.CBOR.Decoding qualified as CBOR
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Write qualified as CBOR
import Control.Exception (IOException, catch, throwIO)
import Control.Lens
    ( Prism'
    , lazy
    , preview
    , prism'
    , review
    , strict
    , view
    , (^.)
    )
import Data.ByteString (StrictByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (fromShort, toShort)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Database.KV.Transaction (Transaction)
import Database.RocksDB
    ( BatchOp
    , ColumnFamily
    , Config (..)
    , DB
    , withDBCF
    )
import Ouroboros.Consensus.HardFork.Combinator
    ( OneEraHash (..)
    )
import Ouroboros.Network.Block (SlotNo (..))
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))
import Ouroboros.Network.Point qualified as Network

{- | Open a RocksDB database with the required column families.

The database uses seven column families:

  * @kv@ - Key-value store for UTxO data
  * @csmt@ - Compact Sparse Merkle Tree nodes
  * @config@ - Application configuration data
  * @journal@ - Journal entries for KVOnly mode replay
  * @metrics@ - Journal size counter
  * @rollbacks@ - Rollback points for chain reorganizations
  * @assets@ - Asset tree nodes (asset key layout v1)
-}
withRocksDB
    :: FilePath
    -- ^ Path to the database directory
    -> (DB -> IO b)
    -- ^ Action to run with the database handle
    -> IO b
withRocksDB path = withRocksDBFamilies path []

{- | Open the same database with further column families after the
seven of 'withRocksDB', for a store that embeds this one.
-}
withRocksDBFamilies
    :: FilePath
    -- ^ Path to the database directory
    -> [String]
    -- ^ Names of the further families, in column order
    -> (DB -> IO b)
    -> IO b
withRocksDBFamilies path further action = do
    opened <- newIORef False
    withDBCF
        path
        config
        ( [ ("kv", config)
          , ("csmt", config)
          , ("config", config)
          , ("journal", config)
          , ("metrics", config)
          , ("rollbacks", config)
          , ("assets", config)
          ]
            <> [(name, config) | name <- further]
        )
        (\db -> writeIORef opened True >> action db)
        `catch` \e -> do
            wasOpen <- readIORef opened
            -- A store written before the asset tree has no @assets@
            -- family and RocksDB refuses to open it with that name.
            if not wasOpen && missingAssets e
                then throwIO LegacyStoreRefused
                else throwIO e
  where
    missingAssets :: IOException -> Bool
    missingAssets e =
        "Column family not found: assets" `isInfixOf` show e

{- | Default RocksDB configuration.

Creates the database if it doesn't exist, without paranoid checks
or bloom filters for simpler operation.
-}
config :: Config
config =
    Config
        { createIfMissing = True
        , errorIfExists = False
        , paranoidChecks = False
        , maxFiles = Nothing
        , prefixLength = Nothing
        , bloomFilter = True
        }

{- | Parameters for the armageddon (database reset) operation.

Configures:

  * @noHash@ - Empty hash used as a sentinel value
  * @armageddonBatchSize@ - Number of operations per batch (1000)
-}
armageddonParams :: ArmageddonParams Hash
armageddonParams =
    ArmageddonParams
        { noHash = mkHash ""
        , armageddonBatchSize = 1000
        }

{- | CSMT context for hashing operations.

Configures how keys and values are converted to hashable form
using the standard hash functions from 'CSMT.Hashes'.
The tree key is prefixed with address bytes for by-address queries.
-}
context :: CSMTContext Hash LazyByteString LazyByteString
context =
    CSMTContext
        { fromKV =
            FromKV
                { isoK = strict . isoK fromKVHashes
                , fromV = fromV fromKVHashes . view strict
                , treePrefix =
                    addressPrefix . view strict
                }
        , hashing = hashHashing
        }

{- | Hash raw address bytes to a CSMT key.

Hashing produces uniform prefix distribution
regardless of address type byte, enabling even
bucket splits for parallel replay.
-}
hashAddressKey :: StrictByteString -> Key
hashAddressKey =
    byteStringToKey . renderHash . mkHash

-- | Extract address bytes from a CBOR-encoded Conway TxOut, convert to tree key prefix.
addressPrefix :: StrictByteString -> Key
addressPrefix cborTxOut = hashAddressKey addressBytes
  where
    addressBytes =
        case decodeFull
            (natVersion @11)
            (view lazy cborTxOut) of
            Left e ->
                error
                    $ "addressPrefix: decode failed: "
                        <> show e
            Right (txOut :: BabbageTxOut ConwayEra) ->
                fromShort
                    $ unCompactAddr (txOut ^. compactAddrTxOutL)

-- | Encode a CBOR value to strict 'ByteString'.
encodeCBOR :: CBOR.Encoding -> StrictByteString
encodeCBOR = BL.toStrict . CBOR.toLazyByteString

-- | Decode a strict 'ByteString' with a CBOR decoder.
decodeCBOR
    :: (forall s. CBOR.Decoder s a)
    -> StrictByteString
    -> Maybe a
decodeCBOR decoder bs =
    case CBOR.deserialiseFromBytes
        decoder
        (BL.fromStrict bs) of
        Right (_, x) -> Just x
        Left _ -> Nothing

{- | Prisms for encoding and decoding database values.

Provides bidirectional transformations between Haskell types
and their binary representations in RocksDB:

  * @slotP@ - Encodes 'Point' as CBOR
  * @hashP@ - Encodes 'Hash' using the standard iso
  * @keyP@, @valueP@ - Identity transformations for lazy bytestrings
-}
prisms
    :: Prisms Point Hash LazyByteString LazyByteString
prisms = Prisms{..}
  where
    slotP :: Prism' StrictByteString Point
    slotP = prism' encode decode
      where
        encode :: Point -> StrictByteString
        encode (Network.Point Origin) =
            encodeCBOR
                $ CBOR.encodeListLen 1
                    <> CBOR.encodeWord 0
        encode
            ( Network.Point
                    ( At
                            ( Network.Block
                                    (SlotNo slot)
                                    (OneEraHash h)
                                )
                        )
                ) =
                encodeCBOR
                    $ CBOR.encodeListLen 3
                        <> CBOR.encodeWord 1
                        <> CBOR.encodeWord64 slot
                        <> CBOR.encodeBytes
                            (fromShort h)

        decode
            :: StrictByteString -> Maybe Point
        decode = decodeCBOR $ do
            len <- CBOR.decodeListLen
            tag <- CBOR.decodeWord
            case (tag, len) of
                (0, 1) ->
                    pure $ Network.Point Origin
                (1, 3) -> do
                    slot <-
                        SlotNo <$> CBOR.decodeWord64
                    h <-
                        OneEraHash
                            . toShort
                            <$> CBOR.decodeBytes
                    pure
                        $ Network.Point
                            ( At
                                (Network.Block slot h)
                            )
                _ ->
                    fail
                        "slotP: invalid CBOR\
                        \ encoding"

    hashP :: Prism' StrictByteString Hash
    hashP = isoHash

    keyP :: Prism' StrictByteString LazyByteString
    keyP = lazy

    valueP :: Prism' StrictByteString LazyByteString
    valueP = lazy

{- | Extract the block hash from a 'Point'.

Fails with an error if called on 'Origin' since it has no hash.
-}
slotHash
    :: Point
    -- ^ The point to extract the hash from
    -> Hash
    -- ^ The block hash
slotHash (Network.Point Origin) =
    error "slotHash: Origin has no hash"
slotHash
    ( Network.Point
            (At (Network.Block _ (OneEraHash h)))
        ) =
        Hash $ fromShort h

-- | Encode a Point to ByteString for config storage
encodePoint :: Point -> StrictByteString
encodePoint = review (slotP prisms)

-- | Decode a ByteString to Point for config storage
decodePoint :: StrictByteString -> Maybe Point
decodePoint = preview (slotP prisms)

{- | Asset tree maintenance for the production store, built from the
address 'context' so that asset leaf keys and values agree with it.
-}
assetTreeOps
    :: AssetTreeOps
        ( Transaction
            IO
            ColumnFamily
            (Columns Point Hash LazyByteString LazyByteString)
            BatchOp
        )
        LazyByteString
        LazyByteString
        Hash
assetTreeOps =
    mkAssetTreeOps
        (fromKV context)
        (hashing context)
        BL.toStrict
