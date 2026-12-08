module Cardano.UTxOCSMT.Application.Database.Implementation.AssetKeySpec
    ( spec
    )
where

import CSMT.Interface (Direction (..), Key)
import Cardano.Crypto.Hash.Class (Hash (..))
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
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetDecodeFailure (..)
    , AssetId
    , AssetIdFailure (..)
    , assetLeafKey
    , assetName
    , assetPolicy
    , assetPrefix
    , mkAssetId
    , outputAssets
    , policyPrefix
    )
import Cardano.UTxOCSMT.Application.UTxOs (unsafeMkTxIn)
import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Either (isRight)
import Data.List (isPrefixOf, nub, sort)
import Data.Word (Word16, Word8)
import Numeric.Natural (Natural)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck
    ( Gen
    , choose
    , elements
    , forAll
    , listOf
    , vectorOf
    )

-- ---------------------------------------------------------------------
-- Independent oracle: the layout definition, most significant bit first

{- | Bits of a byte string, most significant bit first (L = 0, R = 1).
Every expected key below is this function applied to literal bytes.
-}
bitsOf :: ByteString -> Key
bitsOf = concatMap byteBits . BS.unpack
  where
    byteBits :: Word8 -> Key
    byteBits w = [if testBit w i then R else L | i <- [7, 6 .. 0]]

-- | The 28-byte policies used by the known-bytes fixtures.
policyA, policyB :: ByteString
policyA = BS.replicate 28 0xAB
policyB = BS.replicate 28 0xCD

-- | A raw asset: policy bytes and name bytes exactly as written.
type Raw = (ByteString, ByteString)

{- | Build an identity from raw bytes. Only the input of a fixture goes
through the code under test; every expected value is taken from the
raw bytes, never from an identity the code constructed.
-}
asset :: Raw -> AssetId
asset (p, n) =
    either (error . ("fixture refused: " <>) . show) id (mkAssetId p n)

-- | The key layout definition applied to literal bytes.
expectedPrefix :: Raw -> Key
expectedPrefix (p, n) =
    bitsOf (p <> BS.singleton (fromIntegral (BS.length n)) <> n)

-- ---------------------------------------------------------------------
-- Output fixtures, built with the ledger and encoded as the store does

holderAddr :: Addr
holderAddr =
    Addr
        Mainnet
        ( KeyHashObj
            (KeyHash (UnsafeHash (SBS.pack (replicate 28 0x11))))
        )
        StakeRefNull

-- | A stored output: ADA plus the given (policy, name, quantity) list.
mkOutput :: [(ByteString, ByteString, Integer)] -> ByteString
mkOutput assets =
    serialize' (natVersion @11)
        $ mkBasicTxOut @ConwayEra
            holderAddr
            ( MaryValue
                (Coin 2_000_000)
                ( multiAssetFromList
                    [ (policyId p, AssetName (SBS.toShort n), q)
                    | (p, n, q) <- assets
                    ]
                )
            )
  where
    policyId = PolicyID . ScriptHash . UnsafeHash . SBS.toShort

{- | What extraction found, as raw bytes read back through the accessors,
order erased and duplicates kept.
-}
extracted
    :: ByteString -> Either String [(ByteString, ByteString, Natural)]
extracted =
    either
        (Left . show)
        ( Right
            . sort
            . fmap (\(a, q) -> (assetPolicy a, assetName a, q))
        )
        . outputAssets

-- | What extraction must find, written from the fixture input alone.
expectedTriples
    :: [(ByteString, ByteString, Integer)]
    -> [(ByteString, ByteString, Natural)]
expectedTriples xs = sort [(p, n, fromInteger q) | (p, n, q) <- xs]

-- | Names that stress the layout: NUL bytes, non-text, prefixes of each other.
trickyNames :: [ByteString]
trickyNames =
    [ BS.empty
    , BS.pack [0x00]
    , BS.pack [0x00, 0x00]
    , BS.pack [0x61]
    , BS.pack [0x61, 0x00]
    , BS.pack [0x61, 0x00, 0x62]
    , BS.pack [0x61, 0x62]
    , BS.pack [0x61, 0x62, 0x63]
    , BS.pack [0xFF, 0xFE, 0x00, 0xC3, 0x28]
    , BS.replicate 32 0x00
    , BS.replicate 32 0xEE
    ]

-- ---------------------------------------------------------------------
-- Generators

genPolicy :: Gen ByteString
genPolicy = BS.replicate 28 <$> elements [1, 2, 3]

genName :: Gen ByteString
genName = do
    n <- choose (0, 32)
    BS.pack <$> vectorOf n (elements [0x00, 0x61, 0x62, 0xFF])

genRaw :: Gen Raw
genRaw = (,) <$> genPolicy <*> genName

genAssets :: Gen [(ByteString, ByteString, Integer)]
genAssets = do
    xs <-
        listOf
            $ (,,)
                <$> genPolicy
                <*> genName
                <*> choose (1, 2 ^ (62 :: Int))
    pure $ nubOnKey xs
  where
    nubOnKey = reverse . go [] . reverse
    go _ [] = []
    go seen ((p, n, q) : rest)
        | (p, n) `elem` seen = go seen rest
        | otherwise = (p, n, q) : go ((p, n) : seen) rest

noneIsPrefixOfAnother :: [Key] -> Bool
noneIsPrefixOfAnother ks =
    and
        [ not (a `isPrefixOf` b)
        | (i, a) <- zip [0 :: Int ..] ks
        , (j, b) <- zip [0 ..] ks
        , i /= j
        ]

spec :: Spec
spec = describe "AssetKey" $ do
    describe "oracle" $ do
        it "reads bits most significant first"
            $ bitsOf (BS.pack [0xA5])
            `shouldBe` [R, L, R, L, L, R, L, R]

    describe "asset identity" $ do
        it "keeps policy and name bytes exactly as given"
            $ mapM_
                ( \n ->
                    fmap
                        (\a -> (assetPolicy a, assetName a))
                        (mkAssetId policyA n)
                        `shouldBe` Right (policyA, n)
                )
                trickyNames
        it "refuses a policy that is not 28 bytes"
            $ mapM_
                ( \len ->
                    mkAssetId (BS.replicate len 1) "x"
                        `shouldBe` Left (PolicyLengthInvalid len)
                )
                [0, 1, 27, 29, 32]
        it "refuses a name longer than 32 bytes, never truncating it"
            $ mapM_
                ( \len ->
                    mkAssetId policyA (BS.replicate len 1)
                        `shouldBe` Left (NameTooLong len)
                )
                [33, 34, 64]

    describe "key layout v1 (known bytes)" $ do
        let storedKey = BS.pack [0x82, 0x58, 0x20, 0x01]
        it "policy prefix is the policy bits"
            $ policyPrefix policyA
            `shouldBe` (Right (bitsOf policyA) :: Either AssetIdFailure Key)
        it "asset prefix is policy || length || name"
            $ assetPrefix (asset (policyA, BS.pack [0x5A, 0x7A]))
            `shouldBe` bitsOf
                (policyA <> BS.pack [2] <> BS.pack [0x5A, 0x7A])
        it "the empty name has a zero length byte and no name bits"
            $ assetPrefix (asset (policyA, BS.empty))
            `shouldBe` bitsOf (policyA <> BS.pack [0])
        it "a 32-byte name states its length as 0x20"
            $ assetPrefix (asset (policyB, BS.replicate 32 0xEE))
            `shouldBe` bitsOf
                ( policyB
                    <> BS.pack [0x20]
                    <> BS.replicate 32 0xEE
                )
        it
            "every tricky name keeps its own bytes in the prefix and the leaf key"
            $ mapM_
                ( \n -> do
                    assetPrefix (asset (policyA, n))
                        `shouldBe` expectedPrefix (policyA, n)
                    assetLeafKey
                        (asset (policyA, n))
                        (bitsOf storedKey)
                        `shouldBe` bitsOf
                            ( policyA
                                <> BS.singleton
                                    (fromIntegral (BS.length n))
                                <> n
                                <> storedKey
                            )
                )
                trickyNames
        it "an embedded NUL byte is not rewritten"
            $ assetPrefix (asset (policyA, BS.pack [0x61, 0x00, 0x62]))
            `shouldBe` bitsOf
                ( policyA
                    <> BS.pack [3, 0x61, 0x00, 0x62]
                )
        it "key bytes depend on the triple and stored key alone"
            $ forAll
                ( (,)
                    <$> genRaw
                    <*> (BS.pack <$> listOf (choose (0, 255)))
                )
            $ \(raw@(_, n), sk) ->
                assetLeafKey (asset raw) (bitsOf sk)
                    `shouldBe` bitsOf
                        ( fst raw
                            <> BS.singleton (fromIntegral (BS.length n))
                            <> n
                            <> sk
                        )

    describe "key layout v1 (prefix-freeness)" $ do
        it "a name that begins with another name is not a prefix of it" $ do
            let short = assetPrefix (asset (policyA, "ab"))
                long = assetPrefix (asset (policyA, "abc"))
            short `shouldSatisfy` (not . (`isPrefixOf` long))
            long `shouldSatisfy` (not . (`isPrefixOf` short))
        it "a name followed by a NUL is not a prefix of the name"
            $ do
                let short = assetPrefix (asset (policyA, "a"))
                    long =
                        assetPrefix (asset (policyA, BS.pack [0x61, 0x00]))
                short `shouldSatisfy` (not . (`isPrefixOf` long))
                long `shouldSatisfy` (not . (`isPrefixOf` short))
        it "the empty name is not a prefix of a non-empty name"
            $ assetPrefix (asset (policyA, ""))
            `shouldSatisfy` ( not
                                . (`isPrefixOf` assetPrefix (asset (policyA, "a")))
                            )
        it "the same name under two policies gives unrelated keys" $ do
            let a = assetPrefix (asset (policyA, "same"))
                b = assetPrefix (asset (policyB, "same"))
            (a `isPrefixOf` b, b `isPrefixOf` a) `shouldBe` (False, False)
        it "no tricky name's prefix is a prefix of another's"
            $ noneIsPrefixOfAnother
                [assetPrefix (asset (policyA, n)) | n <- trickyNames]
            `shouldBe` True
        it "no asset prefix is a prefix of another asset's prefix"
            $ forAll (vectorOf 12 genRaw)
            $ \raws ->
                noneIsPrefixOfAnother (assetPrefix . asset <$> nub raws)
                    `shouldBe` True
        it "the policy prefix covers exactly the assets of that policy"
            $ forAll ((,) <$> genRaw <*> genRaw)
            $ \(ra, rb) ->
                case policyPrefix (fst ra) of
                    Left e -> error (show e)
                    Right pp ->
                        (pp `isPrefixOf` assetPrefix (asset rb))
                            `shouldBe` (fst ra == fst rb)
        it "stored keys of distinct outputs are never prefixes of each other" $ do
            -- the leaf keys of one asset differ only in the stored key, so
            -- the stored key encoding must be prefix-free over its extent
            let txId = SBS.pack [1 .. 32]
                txId' = SBS.pack (replicate 32 0)
                keys =
                    sort
                        [ BL.toStrict (unsafeMkTxIn t ix)
                        | t <- [txId, txId']
                        , ix <- [0 .. maxBound :: Word16]
                        ]
            length keys `shouldBe` 2 * 65536
            and (zipWith (\a b -> not (a `BS.isPrefixOf` b)) keys (drop 1 keys))
                `shouldBe` True

    describe "extraction" $ do
        it "ADA-only output has no assets"
            $ extracted (mkOutput [])
            `shouldBe` Right []
        it "reads one asset with an empty name"
            $ extracted (mkOutput [(policyA, "", 5)])
            `shouldBe` Right (expectedTriples [(policyA, "", 5)])
        it "reads a non-text name byte for byte" $ do
            let n = BS.pack [0xFF, 0xFE, 0x00, 0xC3, 0x28]
            extracted (mkOutput [(policyA, n, 9)])
                `shouldBe` Right (expectedTriples [(policyA, n, 9)])
        it "keeps identical names under two policies apart"
            $ extracted
                (mkOutput [(policyA, "tok", 1), (policyB, "tok", 2)])
            `shouldBe` Right
                ( expectedTriples
                    [(policyA, "tok", 1), (policyB, "tok", 2)]
                )
        it "returns every asset of a multi-asset output once" $ do
            let xs =
                    [ (policyA, "", 1)
                    , (policyA, "a", 2)
                    , (policyA, "ab", 3)
                    , (policyB, "a", 4)
                    , (policyB, BS.replicate 32 7, 5)
                    ]
            extracted (mkOutput xs) `shouldBe` Right (expectedTriples xs)
        it "reads the same asset from several holders" $ do
            let holders =
                    [ mkOutput [(policyA, "tok", q)]
                    | q <- [1, 10, 100]
                    ]
            mapM extracted holders
                `shouldBe` Right
                    [ expectedTriples [(policyA, "tok", q)]
                    | q <- [1, 10, 100]
                    ]
        it "reads exactly the generated assets, duplicate-free"
            $ forAll genAssets
            $ \xs -> do
                let r = extracted (mkOutput xs)
                r `shouldBe` Right (expectedTriples xs)
                fmap (\ys -> length ys == length (nub ys)) r
                    `shouldBe` Right True
        it "carries every tricky name from the output bytes to its leaf key" $ do
            let storedKey = BS.pack [0x82, 0x58, 0x20, 0x07]
            mapM_
                ( \n ->
                    case outputAssets (mkOutput [(policyA, n, 3)]) of
                        Right [(a, 3)] ->
                            assetLeafKey a (bitsOf storedKey)
                                `shouldBe` bitsOf
                                    ( policyA
                                        <> BS.singleton
                                            (fromIntegral (BS.length n))
                                        <> n
                                        <> storedKey
                                    )
                        other -> fail ("unexpected extraction: " <> show other)
                )
                trickyNames
        it "refuses bytes that do not decode instead of returning no assets" $ do
            let valid = mkOutput [(policyA, "tok", 1)]
            outputAssets valid `shouldSatisfy` isRight
            mapM_
                ( \bs ->
                    outputAssets bs
                        `shouldSatisfy` \case
                            Left (OutputUndecodable _) -> True
                            _ -> False
                )
                [ BS.empty
                , BS.pack [0xFF]
                , BS.pack [0x00, 0x01, 0x02]
                , BS.take (BS.length valid - 3) valid
                ]
