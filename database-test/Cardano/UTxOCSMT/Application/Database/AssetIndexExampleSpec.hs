{- | Example: who holds this asset, and can I check the answer?

A library client follows blocks into a store, asks for the holders of one
asset inside a transaction it owns, and verifies the answer against an
asset root. The documentation page @docs/asset-index.md@ quotes the
marked part of this file; the hosted database-tests job runs it.
-}
module Cardano.UTxOCSMT.Application.Database.AssetIndexExampleSpec
    ( spec
    )
where

import CSMT.Hashes (Hash)
import Cardano.Crypto.Hash.Class qualified as Crypto
import Cardano.Ledger.Address (Addr (..))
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
import Cardano.UTxOCSMT.Application.Database.AssetQuery
    ( AssetAnswer (..)
    , AssetContext (..)
    , AssetQuery (..)
    , Holder (..)
    , atStoreTip
    , queryAssetHolders
    , verifyAssetAnswer
    )
import Cardano.UTxOCSMT.Application.Database.Backend
    ( createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( mkAssetId
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , RunTransaction (..)
    , mkCSMTOps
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
    , withRocksDB
    )
import Cardano.UTxOCSMT.Application.Run.Setup
    ( openStore
    , setupDB
    )
import Cardano.UTxOCSMT.Application.UTxOs (unsafeMkTxIn)
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend qualified as Backend
import ChainFollower.Runner
    ( Phase (..)
    , processBlock
    )
import Codec.Serialise (serialise)
import Control.Tracer (nullTracer)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    )

-- ---------------------------------------------------------------------
-- Scaffolding: two outputs and the chain points that create them

-- | A policy and an asset name, as the ledger sees them.
coinPolicy :: BS.ByteString
coinPolicy = BS.replicate 28 0xC0

-- | An output, keyed by its number, carrying @quantity@ of a named asset.
assetOutput
    :: Int -> BS.ByteString -> Integer -> (BL.ByteString, BL.ByteString)
assetOutput n name quantity =
    ( unsafeMkTxIn
        (SBS.toShort (BS.pack (fromIntegral n : replicate 31 9)))
        0
    , BL.fromStrict
        $ serialize' (natVersion @11)
        $ mkBasicTxOut @ConwayEra
            ( Addr
                Mainnet
                ( KeyHashObj
                    ( KeyHash
                        (Crypto.UnsafeHash (SBS.pack (replicate 28 (fromIntegral n))))
                    )
                )
                StakeRefNull
            )
            ( MaryValue
                (Coin 2_000_000)
                ( multiAssetFromList
                    [
                        ( PolicyID
                            ( ScriptHash
                                (Crypto.UnsafeHash (SBS.toShort coinPolicy))
                            )
                        , AssetName (SBS.toShort name)
                        , quantity
                        )
                    ]
                )
            )
    )

-- | The chain point of the n-th block.
blockPoint :: Int -> Point
blockPoint n =
    fromMaybe (error "blockPoint")
        $ decodePoint
        $ BL.toStrict
        $ serialise
            ( 1 :: Word
            , fromIntegral n :: Word64
            , BS.pack (replicate 31 0 <> [fromIntegral n])
            )

spec :: Spec
spec = describe "AssetIndexExample" $ do
    it "follows blocks, asks who holds an asset, and verifies the answer"
        $ withSystemTempDirectory "asset-index-example"
        $ \dir -> withRocksDB dir $ \db -> do
            -- --8<-- [start:example]
            -- Open the store the way the application does, then start
            -- following the chain.
            (runner@RunTransaction{transact}, kvOps) <-
                openStore nullTracer db
            _ <-
                setupDB
                    nullTracer
                    "e2e-test/genesis/shelley-genesis.json"
                    Nothing
                    armageddonParams
                    (mkCSMTOps (fromKV context) (hashing context))
                    runner
            restoring <-
                Backend.start
                    $ createBackend nullTracer nullTracer kvOps assetTreeOps slotHash

            -- Two blocks: the first creates an output holding the asset,
            -- the second creates an output holding another asset.
            let (holderRef, holderOutputBytes) = assetOutput 1 "coin" 25
                (otherRef, otherOutputBytes) = assetOutput 2 "other" 5
                apply phase n ops =
                    processBlock
                        nullTracer
                        True
                        transact
                        Rollbacks
                        1000
                        (Value (blockPoint n))
                        (blockPoint n, ops)
                        phase
            phase1 <-
                apply
                    (InRestoration restoring)
                    1
                    [Insert holderRef holderOutputBytes]
            _ <- apply phase1 2 [Insert otherRef otherOutputBytes]

            -- The asset root a verifier trusts. A deployment receives it
            -- from somewhere the verifier already trusts; here it is read
            -- back from the store.
            trustedRoot <- transact (assetRootHash assetTreeOps)

            -- Ask inside a transaction of ours: tip point, asset root,
            -- the holders with their stored bytes and quantity, and the
            -- proof that the list is complete.
            let coin = either (error . show) id (mkAssetId coinPolicy "coin")
                assetContext =
                    AssetContext
                        { assetFromKV = fromKV context
                        , assetHashing = hashing context
                        , assetStoredBytes = BL.toStrict
                        , assetFromBytes = BL.fromStrict
                        }
            answer <-
                transact
                    ( atStoreTip $ \tip ->
                        queryAssetHolders assetContext tip coin
                    )

            -- Verify against the trusted root, with no access to the store.
            verifyAssetAnswer assetContext trustedRoot (ByAsset coin) answer
                `shouldBe` True
            -- --8<-- [end:example]
            -- What the answer says, checked against what was fed.
            answerTip answer `shouldBe` Just (Value (blockPoint 2))
            [ (holderOutput h, holderBytes h, holderQuantity h)
              | h <- answerHolders answer
              ]
                `shouldBe` [(holderRef, BL.toStrict holderOutputBytes, 25)]
            -- The same answer is refused against another root.
            verifyAssetAnswer
                assetContext
                (Nothing :: Maybe Hash)
                (ByAsset coin)
                answer
                `shouldBe` False
