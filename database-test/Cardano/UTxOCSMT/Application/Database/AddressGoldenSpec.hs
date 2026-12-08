{- | Control for the address tree: for a fixed UTxO set the root and one
inclusion proof are pinned to the bytes the code produced before the
asset tree existed, so any later change that disturbs the address tree
is visible as a failure here.

The expected values are constants captured by running the production
configuration ('context' from the application, address-prefixed keys)
over @test/assets/golden-utxos.cbor@ at commit f513705.
-}
module Cardano.UTxOCSMT.Application.Database.AddressGoldenSpec
    ( spec
    )
where

import CSMT.Hashes
    ( generateInclusionProof
    , renderHash
    )
import CSMT.Verify qualified as Verify
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , CSMTOps (..)
    , RunTransaction (..)
    , mkCSMTOps
    )
import Cardano.UTxOCSMT.Application.Database.RocksDB
    ( newRunRocksDBTransaction
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( context
    , prisms
    )
import Codec.Serialise (deserialise)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BL
import Database.KV.Database ()
import Database.KV.RocksDB ()
import Database.RocksDB
    ( Config (..)
    , withDBCF
    )
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Number of UTxOs in the fixed set.
goldenCount :: Int
goldenCount = 1000

-- | Base16 of the address tree root over the whole fixed set.
goldenRootHex :: ByteString
goldenRootHex =
    "5dd5ccf148c1eac42989d1adbfe25e5dc2a565fc736ec797179eb4227cd7f17e"

{- | Base16 of the inclusion proof, as produced by the
production proof generator, for the first UTxO of the fixed set.
-}
goldenProofHex :: ByteString
goldenProofHex =
    "849902200100000000010101000101000001010100010000000001010101"
        <> "000100000000010100010000000000000001000001010000000101010100"
        <> "010101000000010000010000000001000100010101010100010101010100"
        <> "010101000000010001000000010001000000010000000000010000000000"
        <> "010101010000010000010000010101000101010001000000010100010100"
        <> "010100000000010101010001000001010001010000000001010000000100"
        <> "000000010000000101000000010000000000010000010100000100000000"
        <> "000000010100010100000100000001010100010101010000010100000001"
        <> "010000000100000000000101010101000100000001000000000001000001"
        <> "000101000000000001000000000000000000000000000000000000000000"
        <> "000000000101000000000101000001010100000101000100000101010101"
        <> "000100000100010000000101010000000000010000000000000000010100"
        <> "000000000100010000010100010000010101010000000101010100010100"
        <> "000101000100010100010101010100000001000101000100000000010000"
        <> "000101000000010101000000000001000101010100010001010000010100"
        <> "010000010000010100010000010100000100000000010101010101000000"
        <> "010001010100000100010001010000000000000001010101010101010101"
        <> "000101000101000100010100000100010101010100000000000001000101"
        <> "00000000000000015820abbe0f8863f46574978178c67c6ffa5518c3fb92"
        <> "cb261b5ccc5faec8897ee7ed8a8219021782805820e7535c348b2fea4565"
        <> "697480d54dee4c921a7dc39b0f2e3b5f7528539ecef58582018280582035"
        <> "317000962210061f216c818aee783d15f7585f42851534cad1b5e73dd6c1"
        <> "978201829902180001010101000100000001010001000100000100000101"
        <> "010101000101000001000001010100010100000100000101010000000000"
        <> "010100000000010101010100010101000100010101000100010000000000"
        <> "000000010001000001000000010000010000010001010000010100010100"
        <> "000101000100000101010000000100010001010001010101000000010000"
        <> "000100010100010100000000000101000001000100000101010001010001"
        <> "000001000100000101000101000000010000000100010101000001010100"
        <> "010100010000000100000100000100000000000100000100000101010101"
        <> "010001000100000100000101010000010000000000010000010001010000"
        <> "000000010000000000000000000000000000000001000000000100000101"
        <> "010000010001010100000000010001000100000000000101000100010001"
        <> "000100000001000100000101010000000100010000000100010101000000"
        <> "000101000100010000010101000001010100010000010001000100010000"
        <> "010000000001000100000001000100000000010001010000010101010001"
        <> "000000010100010000000000000001010101010101010001010001000000"
        <> "000100010000000000010100000101010100010001010001000000010001"
        <> "010100010001010101010101000000010101010001000101010100010000"
        <> "000100010100010100010000000000000000010100000001000000000000"
        <> "000001582084b4f8d928b1048f5aa84b3f6055f19370b7c0707d33b8058d"
        <> "269ecfa7f8d42c820182805820c9d8169f8993872b6e9347064faed6b226"
        <> "8654c1b3d4266c835dd3cb3ac40c1e8201828058207db951c8cbfb55a8db"
        <> "4dd6d5e4fbf97c7377c69ca2a99c20dc262d948ce4cd0f82018280582028"
        <> "057257110c03efa3c96f57424e733037bf03cea096168c9e1032e537123c"
        <> "9d820182805820b467a1621cf09d29a028697d3dd204208afe5adf94f107"
        <> "dc6aed8f443a29e10c820182805820c32c5d398508e0453d9ada4e33951c"
        <> "ebb9231ec1f455f84630e782a38e5dc40182018280582090ff7f7059974c"
        <> "3fee15246a8553f7fcba0f8cf66b469f7d0883801d4e96061e8201828058"
        <> "200fcd6d1f636835cc37fe24b17da38e5c07f9a939ce1c588fac53311f3e"
        <> "6e87ed80"

rocksConfig :: Config
rocksConfig =
    Config
        { createIfMissing = True
        , errorIfExists = False
        , paranoidChecks = False
        , maxFiles = Just 1
        , prefixLength = Nothing
        , bloomFilter = False
        }

columnFamilies :: [(String, Config)]
columnFamilies =
    [ ("kv", rocksConfig)
    , ("csmt", rocksConfig)
    , ("config", rocksConfig)
    , ("journal", rocksConfig)
    , ("metrics", rocksConfig)
    , ("rollbacks", rocksConfig)
    ]

{- | Insert the fixed set through the production context and return its
size, the root and the proof of its first UTxO, all in base16.
-}
runGolden :: IO (Int, ByteString, ByteString)
runGolden = do
    utxos <-
        deserialise
            <$> BL.readFile "test/assets/golden-utxos.cbor"
            :: IO [(BL.ByteString, BL.ByteString)]
    withSystemTempDirectory "address-golden" $ \dir ->
        withDBCF dir rocksConfig columnFamilies $ \db -> do
            RunTransaction{transact} <-
                newRunRocksDBTransaction db prisms
            let CSMTContext{fromKV, hashing} = context
                CSMTOps{csmtInsert, csmtRootHash} =
                    mkCSMTOps fromKV hashing
            forM_ utxos $ \(k, v) -> transact $ csmtInsert k v
            mroot <- transact csmtRootHash
            firstKey <- case utxos of
                (k, _) : _ -> pure k
                [] -> fail "golden UTxO set is empty"
            mproof <-
                transact
                    $ generateInclusionProof
                        fromKV
                        KVCol
                        CSMTCol
                        firstKey
            case (mroot, mproof) of
                (Just r, Just (_, proof)) -> do
                    Verify.verifyInclusionProof (renderHash r) proof
                        `shouldBe` True
                    pure
                        ( length utxos
                        , B16.encode (renderHash r)
                        , B16.encode proof
                        )
                _ -> fail "golden set produced no root or no proof"

spec :: Spec
spec = describe "AddressGolden" $ do
    it "holds the fixed UTxO set" $ do
        (n, _, _) <- runGolden
        n `shouldBe` goldenCount
    it "keeps the address root byte for byte" $ do
        (_, root, _) <- runGolden
        root `shouldBe` goldenRootHex
    it "keeps the inclusion proof byte for byte" $ do
        (_, _, proof) <- runGolden
        proof `shouldBe` goldenProofHex
