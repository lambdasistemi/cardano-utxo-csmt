{- | The asset query contract and its verifier.

Every expected value comes from one of three places: the model of the
live UTxO set, built from the (policy, name, quantity) triples the
fixtures put into the outputs; the production address context from the
application ('context'); or a second store in which the layout bytes are
inserted with the generic insertion ('independentRoot'), which supplies
the trusted asset root. None comes from the code that answers or
verifies.

Stores are opened through the production startup path ('openStore',
then 'setupDB') and fed through the production backend.
-}
module Cardano.UTxOCSMT.Application.Database.AssetQuerySpec
    ( spec
    )
where

import CSMT (FromKV (..))
import CSMT.Hashes (Hash, keyToByteString)
import CSMT.Interface
    ( Direction (..)
    , Indirect (..)
    , Key
    , oppositeDirection
    , root
    )
import CSMT.Proof.Completeness
    ( CompletenessProof (..)
    , foldCompletenessProof
    )
import CSMT.Proof.Exclusion
    ( ExclusionProof (..)
    , verifyExclusionProof
    )
import CSMT.Proof.Insertion (InclusionProof (..), ProofStep (..))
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
    , queryPolicyHolders
    , verifyAssetAnswer
    )
import Cardano.UTxOCSMT.Application.Database.Backend
    ( createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( setup
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    , AssetIdFailure
    , assetLeafKey
    , assetName
    , assetPolicy
    , assetPrefix
    , mkAssetId
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( LegacyStoreRefused (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Query
    ( putBaseCheckpoint
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , CSMTOps (..)
    , RunTransaction (..)
    , mkCSMTOps
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    , WithSentinel (..)
    )
import Cardano.UTxOCSMT.Application.Database.RocksDB
    ( newRunRocksDBTransaction
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , decodePoint
    , encodePoint
    , prisms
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
import ChainFollower.Rollbacks.Store qualified as Store
import ChainFollower.Rollbacks.Types (RollbackPoint (..))
import ChainFollower.Runner
    ( Phase (..)
    , processBlock
    )
import Codec.Serialise (deserialise, serialise)
import Control.Exception
    ( Exception
    , evaluate
    , throwIO
    , try
    )
import Control.Lens (view)
import Control.Monad (foldM, forM, forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Tracer (nullTracer)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.IORef
    ( IORef
    , modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (nub, sortOn, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word64, Word8)
import Database.KV.Cursor (Entry (..), firstEntry, nextEntry)
import Database.KV.Transaction (iterating)
import Database.KV.Transaction qualified as KV
import Database.RocksDB
    ( BatchOp
    , ColumnFamily
    )
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldReturn
    , shouldSatisfy
    )
import Test.QuickCheck
    ( Gen
    , Result (..)
    , choose
    , elements
    , forAll
    , ioProperty
    , quickCheckWithResult
    , stdArgs
    , sublistOf
    )
import Test.QuickCheck qualified as QC

-- ---------------------------------------------------------------------
-- Types of the production store

type Cols = Columns Point Hash BL.ByteString BL.ByteString

type Tx a = KV.Transaction IO ColumnFamily Cols BatchOp a

type Runner =
    RunTransaction
        ColumnFamily
        BatchOp
        Point
        Hash
        BL.ByteString
        BL.ByteString
        IO

type Op = Operation BL.ByteString BL.ByteString

type TestPhase =
    Phase
        IO
        ColumnFamily
        Cols
        BatchOp
        (Point, [Op])
        [Op]
        (Hash, Maybe Hash)

type Answer = AssetAnswer Point BL.ByteString Hash

-- | The production address context, read as an asset context.
ctx :: AssetContext BL.ByteString BL.ByteString Hash
ctx =
    AssetContext
        { assetFromKV = fromKV context
        , assetHashing = hashing context
        , assetStoredBytes = BL.toStrict
        , assetFromBytes = BL.fromStrict
        }

-- | The point of the n-th block, decoded by the production decoder.
mkPoint :: Int -> Point
mkPoint n =
    fromMaybe (error "mkPoint")
        $ decodePoint
        $ BL.toStrict
        $ serialise
            ( 1 :: Word
            , fromIntegral n :: Word64
            , BS.pack (replicate 31 0 <> [fromIntegral n])
            )

-- | Shelley genesis of the devnet used by the end-to-end tests.
genesisPath :: FilePath
genesisPath = "e2e-test/genesis/shelley-genesis.json"

-- ---------------------------------------------------------------------
-- Opening the store as the application does

-- | The model of the live set: stored bytes and the triples they carry.
type Model = Map BL.ByteString (BL.ByteString, [Triple])

type Triple = (ByteString, ByteString, Integer)

{- | Open the store through the production startup path, then run an
action with the runner, the model of what the genesis left and a fresh
restoration continuation.
-}
withStore
    :: FilePath -> (Runner -> Model -> TestPhase -> IO a) -> IO a
withStore dir act =
    withRocksDB dir $ \db -> do
        (runner, kvOps) <- openStore nullTracer db
        let CSMTContext{fromKV = fkv, hashing = h} = context
        _ <-
            setupDB
                nullTracer
                genesisPath
                Nothing
                armageddonParams
                (mkCSMTOps fkv h)
                runner
        restoring <-
            Backend.start
                $ createBackend
                    nullTracer
                    nullTracer
                    kvOps
                    assetTreeOps
                    slotHash
        genesis <- transact' runner readKV
        act
            runner
            (Map.fromList [(k, (v, [])) | (k, v) <- genesis])
            (InRestoration restoring)

transact' :: Runner -> Tx a -> IO a
transact' RunTransaction{transact} = transact

-- | The whole UTxO column.
readKV :: Tx [(BL.ByteString, BL.ByteString)]
readKV = iterating KVCol $ do
    first <- firstEntry
    let go acc Nothing = pure (reverse acc)
        go acc (Just Entry{entryKey, entryValue}) = do
            next <- nextEntry
            go ((entryKey, entryValue) : acc) next
    go [] first

withTmp :: (FilePath -> IO a) -> IO a
withTmp = withSystemTempDirectory "asset-query"

-- ---------------------------------------------------------------------
-- Fixtures: outputs built with the ledger, encoded as the store does

holder :: Word8 -> Addr
holder b =
    Addr
        Mainnet
        ( KeyHashObj
            (KeyHash (Crypto.UnsafeHash (SBS.pack (replicate 28 b))))
        )
        StakeRefNull

holders :: [Addr]
holders = holder <$> [0x11, 0x22, 0x33]

policy :: Word8 -> ByteString
policy = BS.replicate 28

policies :: [ByteString]
policies = policy <$> [0xA1, 0xB2, 0xC3]

names :: [ByteString]
names = ["", "A", "X", BS.pack [0, 1, 255]]

-- | Every (policy, name) of the generators, held or not.
universe :: [(ByteString, ByteString)]
universe = [(p, n) | p <- policies, n <- names]

mkOutput :: Addr -> [Triple] -> BL.ByteString
mkOutput owner assets =
    BL.fromStrict
        $ serialize' (natVersion @11)
        $ mkBasicTxOut @ConwayEra
            owner
            ( MaryValue
                (Coin 2_000_000)
                ( multiAssetFromList
                    [ (policyId p, AssetName (SBS.toShort n), q)
                    | (p, n, q) <- assets
                    ]
                )
            )
  where
    policyId = PolicyID . ScriptHash . Crypto.UnsafeHash . SBS.toShort

mkKey :: Int -> BL.ByteString
mkKey i =
    unsafeMkTxIn
        (SBS.toShort (BS.pack (fromIntegral i : replicate 31 7)))
        (fromIntegral (i `mod` 3))

-- | A block step with the triples the created output carries.
data Step = Create BL.ByteString Addr [Triple] | Spend BL.ByteString
    deriving stock (Show)

stepOp :: Step -> Op
stepOp (Create k a ts) = Insert k (mkOutput a ts)
stepOp (Spend k) = Delete k

applyStep :: Model -> Step -> Model
applyStep m (Create k a ts) = Map.insert k (mkOutput a ts, ts) m
applyStep m (Spend k) = Map.delete k m

applySteps :: Model -> [Step] -> Model
applySteps = foldl applyStep

pA, pB, pC :: ByteString
pA = policy 0xA1
pB = policy 0xB2
pC = policy 0xC3

{- | Three holders of (pA, ""), two assets under pA, two assets under pB,
one ADA-only output.
-}
fixtureSteps :: [Step]
fixtureSteps =
    [ Create (mkKey 1) (holder 0x11) [(pA, "", 10), (pB, "A", 5)]
    , Create (mkKey 2) (holder 0x22) [(pA, "", 20)]
    , Create (mkKey 3) (holder 0x11) [(pA, "", 30), (pC, "AB", 7)]
    , Create (mkKey 4) (holder 0x33) []
    , Create (mkKey 5) (holder 0x33) [(pB, "A", 1), (pB, "", 9)]
    , Create (mkKey 6) (holder 0x22) [(pA, "X", 4)]
    ]

-- | Creates the first holder of (pA, "A"), which the first state lacks.
fixtureMint :: [Step]
fixtureMint = [Create (mkKey 8) (holder 0x33) [(pA, "A", 2)]]

-- | Every query the verifier tests may need, answered in one state.
allQueries :: [AssetQuery]
allQueries = (byAsset <$> universe) <> (ByPolicy <$> policies)

-- | Spends the two-asset output and adds a holder of (pA, "").
fixtureNext :: [Step]
fixtureNext =
    [ Spend (mkKey 1)
    , Create (mkKey 7) (holder 0x22) [(pA, "", 3)]
    ]

assetOf :: ByteString -> ByteString -> AssetId
assetOf p n = either (error . show) id (mkAssetId p n)

-- ---------------------------------------------------------------------
-- The model of an answer

treeKey :: BL.ByteString -> Key
treeKey = view (isoKOf context)
  where
    isoKOf CSMTContext{fromKV = FromKV{isoK}} = isoK

type Expected = (AssetId, BL.ByteString, ByteString, Integer)

-- | Every (asset, output, bytes, quantity) of the model, in leaf-key order.
modelAll :: Model -> [Expected]
modelAll m =
    sortOn
        (\(a, k, _, _) -> assetLeafKey a (treeKey k))
        [ (assetOf p n, k, BL.toStrict v, q)
        | (k, (v, ts)) <- Map.toList m
        , (p, n, q) <- ts
        , q > 0
        ]

modelAsset :: Model -> (ByteString, ByteString) -> [Expected]
modelAsset m (p, n) =
    [e | e@(a, _, _, _) <- modelAll m, a == assetOf p n]

modelPolicy :: Model -> ByteString -> [Expected]
modelPolicy m p =
    [e | e@(a, _, _, _) <- modelAll m, assetPolicy a == p]

answerExpected :: Answer -> [Expected]
answerExpected a =
    [ ( holderAsset h
      , holderOutput h
      , holderBytes h
      , toInteger (holderQuantity h)
      )
    | h <- answerHolders a
    ]

-- ---------------------------------------------------------------------
-- Independent oracles

{- | The asset root of a model, from a second store in which the layout
bytes (policy, name length, name, stored key) are inserted with the
generic insertion. Shares no code with the asset tree maintenance, the
query or 'assetLeafKey'.
-}
independentRoot :: Model -> IO (Maybe Hash)
independentRoot m =
    withSystemTempDirectory "asset-query-oracle" $ \dir ->
        withRocksDB dir $ \db -> do
            (runner, _) <- openStore nullTracer db
            let CSMTContext{fromKV, hashing = h} = context
                CSMTOps{csmtInsert} =
                    mkCSMTOps fromKV{treePrefix = const []} h
            forM_ (Map.toList m) $ \(k, (v, ts)) ->
                forM_ (nub [(p, n) | (p, n, q) <- ts, q > 0]) $ \(p, n) ->
                    transact' runner $ csmtInsert (layoutBytes p n k) v
            transact' runner $ root h CSMTCol []
  where
    layoutBytes p n k =
        BL.fromStrict p
            <> BL.singleton (fromIntegral (BS.length n))
            <> BL.fromStrict n
            <> k

-- | The address root of the store (a different namespace).
addressRoot :: Runner -> IO (Maybe Hash)
addressRoot runner = transact' runner $ root (hashing context) CSMTCol []

-- ---------------------------------------------------------------------
-- Driving blocks through the production backend

feed :: Runner -> Bool -> Int -> [Step] -> TestPhase -> IO TestPhase
feed RunTransaction{transact} withinWindow n steps =
    processBlock
        nullTracer
        withinWindow
        transact
        Rollbacks
        1000
        (Value (mkPoint n))
        (mkPoint n, stepOp <$> steps)

-- | Ask a query in its own transaction.
ask :: Runner -> AssetQuery -> IO Answer
ask runner = transact' runner . askTx

-- | A query at the tip of the transaction's own snapshot (read-only use).
askTx :: AssetQuery -> Tx Answer
askTx q = atStoreTip (`askAt` q)

-- | A query at the chain point the caller states.
askAt :: Maybe (WithSentinel Point) -> AssetQuery -> Tx Answer
askAt tip (ByAsset a) = queryAssetHolders ctx tip a
askAt tip (ByPolicy p) =
    either (error . show) id <$> queryPolicyHolders ctx tip p

verify :: Maybe Hash -> AssetQuery -> Answer -> Bool
verify = verifyAssetAnswer ctx

byAsset :: (ByteString, ByteString) -> AssetQuery
byAsset (p, n) = ByAsset (assetOf p n)

-- ---------------------------------------------------------------------
-- Generators

genTriples :: Gen [Triple]
genTriples = do
    chosen <- sublistOf universe
    forM (take 4 chosen) $ \(p, n) -> do
        q <- choose (1, 1000)
        pure (p, n, q)

{- | 3..6 blocks of creations, spends and creations spent in the same
block. The first block creates something.
-}
genBlocks :: Gen [[Step]]
genBlocks = do
    n <- choose (3, 6 :: Int)
    go True n 0 []
  where
    go _ 0 _ _ = pure []
    go isFirst left next live = do
        c <- choose (if isFirst then 1 else 0, 4)
        creates <- forM [next .. next + c - 1] $ \i ->
            Create (mkKey i) <$> elements holders <*> genTriples
        spends <- sublistOf live
        let created = [k | Create k _ _ <- creates]
        within <- sublistOf created
        let block =
                creates
                    <> [Spend k | k <- spends]
                    <> [Spend k | k <- within]
            live' = (live \\ spends) <> created \\ within
        (block :) <$> go False (left - 1) (next + c) live'

-- ---------------------------------------------------------------------
-- Mutations of an answer

flipByte :: Int -> ByteString -> ByteString
flipByte i bs =
    BS.take i bs
        <> BS.singleton (BS.index bs i `xor` 1)
        <> BS.drop (i + 1) bs

-- | Replace the n-th element.
setAt :: Int -> a -> [a] -> [a]
setAt i x xs = take i xs <> [x] <> drop (i + 1) xs

dropAt :: Int -> [a] -> [a]
dropAt i xs = take i xs <> drop (i + 1) xs

-- | Whether a proof is the emptiness proof of a populated tree.
isEmptinessProof :: Maybe (CompletenessProof Hash) -> Bool
isEmptinessProof (Just (CompletenessEmpty ExclusionWitness{})) = True
isEmptinessProof _ = False

-- | The original is accepted; the mutation of it is not.
rejectsMutation
    :: Maybe Hash
    -> AssetQuery
    -> Answer
    -> (AssetQuery, Answer, Maybe Hash)
    -> IO ()
rejectsMutation trusted q a (q', a', trusted') = do
    verify trusted q a `shouldBe` True
    verify trusted' q' a' `shouldBe` False

data Abort = Abort
    deriving stock (Eq, Show)

instance Exception Abort

-- ---------------------------------------------------------------------
-- Legacy store: written the way the release before the asset tree did

writeLegacy :: FilePath -> IO ()
writeLegacy dir =
    withRocksDB dir $ \db -> do
        utxos <-
            take 5 . deserialise <$> BL.readFile "test/assets/golden-utxos.cbor"
        runner@RunTransaction{transact} <-
            newRunRocksDBTransaction db prisms
        setup nullTracer runner armageddonParams
        let CSMTContext{fromKV = fkv, hashing = h} = context
            CSMTOps{csmtInsert} = mkCSMTOps fkv h
        transact $ do
            mapM_ (uncurry csmtInsert) utxos
            putBaseCheckpoint
                decodePoint
                encodePoint
                (Network.Point Origin :: Point)

-- ---------------------------------------------------------------------
-- Scenarios

-- | A store holding the fixture after its first block.
withFixture :: (Runner -> Model -> IO a) -> IO a
withFixture act =
    withTmp $ \dir -> withStore dir $ \runner live0 phase -> do
        _ <- feed runner True 1 fixtureSteps phase
        act runner (applySteps live0 fixtureSteps)

-- | What a verifier test needs: the answer and independent references.
data Env = Env
    { envAt :: AssetQuery -> Answer
    -- ^ any query, answered in the same state as 'envAnswer'
    , envTrusted :: Maybe Hash
    -- ^ the asset root of the state, from the independent store
    , envOtherRoot :: Maybe Hash
    -- ^ the asset root of a later state
    , envAnswer :: Answer
    , envLater :: Answer
    -- ^ the same query, answered in the later state
    , envAddressRoot :: Maybe Hash
    }

withAnswered :: AssetQuery -> (Env -> IO a) -> IO a
withAnswered q act =
    withTmp $ \dir -> withStore dir $ \runner live0 phase -> do
        phase1 <- feed runner True 1 fixtureSteps phase
        let model1 = applySteps live0 fixtureSteps
            model2 = applySteps model1 fixtureNext
        trusted <- independentRoot model1
        other <- independentRoot model2
        answer <- ask runner q
        sameState <-
            forM allQueries $ \x -> (,) x <$> ask runner x
        addr <- addressRoot runner
        _ <- feed runner True 2 fixtureNext phase1
        later <- ask runner q
        act
            Env
                { envAt = \x ->
                    fromMaybe
                        (error "query not precomputed")
                        (lookup x sameState)
                , envTrusted = trusted
                , envOtherRoot = other
                , envAnswer = answer
                , envLater = later
                , envAddressRoot = addr
                }

-- | The answer's holders, exactly three for (pA, "") in the fixture.
threeHolders
    :: Answer
    -> ( Holder BL.ByteString
         -> Holder BL.ByteString
         -> Holder BL.ByteString
         -> IO ()
       )
    -> IO ()
threeHolders a k = case answerHolders a of
    [h1, h2, h3] -> k h1 h2 h3
    hs ->
        expectationFailure
            ("expected three holders, got " <> show (length hs))

-- | The step with another length.
stepsOf :: Int -> ProofStep a -> ProofStep a
stepsOf n (ProofStep _ sibling) = ProofStep n sibling

-- | A genuine first step, then a step that takes no bit.
zeroAfterFirst :: [ProofStep a] -> [ProofStep a]
zeroAfterFirst steps = case steps of
    first : rest ->
        first : ProofStep 0 (stepSibling first) : rest
    [] -> []

{- | Positive lengths whose sum wraps around the word size to the genuine
total: two of the largest length and one that brings the wrapped sum back.
-}
overflowing :: [ProofStep a] -> [ProofStep a]
overflowing steps = case steps of
    first : _ ->
        [ ProofStep maxBound (stepSibling first)
        , ProofStep maxBound (stepSibling first)
        , ProofStep (2 + sum (stepConsumed <$> steps)) (stepSibling first)
        ]
    [] -> []

spec :: Spec
spec = describe "AssetQuery" $ do
    describe "answer" $ do
        it "lists the holders of an asset: output, stored bytes, quantity"
            $ withFixture
            $ \runner model -> do
                forM_ universe $ \u -> do
                    a <- ask runner (byAsset u)
                    answerExpected a `shouldBe` modelAsset model u
                length (modelAsset model (pA, "")) `shouldBe` 3
                a <- ask runner (byAsset (pA, ""))
                length (answerHolders a) `shouldBe` 3

        it "returns the stored bytes of each holder, byte for byte"
            $ withFixture
            $ \runner _ -> do
                stored <- transact' runner readKV
                a <- ask runner (byAsset (pA, ""))
                length (answerHolders a) `shouldBe` 3
                forM_ (answerHolders a) $ \h ->
                    lookup (holderOutput h) stored
                        `shouldBe` Just (BL.fromStrict (holderBytes h))

        it "lists the holders of every asset of a policy"
            $ withFixture
            $ \runner model -> do
                forM_ policies $ \p -> do
                    a <- ask runner (ByPolicy p)
                    answerExpected a `shouldBe` modelPolicy model p
                a <- ask runner (ByPolicy pA)
                nub (holderAsset <$> answerHolders a)
                    `shouldBe` [assetOf pA "", assetOf pA "X"]

        it "carries the tip point and the asset root of the store"
            $ withFixture
            $ \runner model -> do
                trusted <- independentRoot model
                trusted `shouldSatisfy` isJust
                forM_ [byAsset (pA, ""), ByPolicy pB] $ \q -> do
                    a <- ask runner q
                    answerTip a `shouldBe` Just (Value (mkPoint 1))
                    answerRoot a `shouldBe` trusted

        it "follows the tip across blocks"
            $ withFixture
            $ \runner _ -> do
                a1 <- ask runner (byAsset (pA, ""))
                answerTip a1 `shouldBe` Just (Value (mkPoint 1))
                withTmp $ \dir -> withStore dir $ \r2 _ phase -> do
                    p1 <- feed r2 True 1 fixtureSteps phase
                    _ <- feed r2 True 2 fixtureNext p1
                    a2 <- ask r2 (byAsset (pA, ""))
                    answerTip a2 `shouldBe` Just (Value (mkPoint 2))

        it "reads tip, root, holders and proof in the caller's transaction"
            $ withTmp
            $ \dir -> withStore dir $ \runner live0 phase -> do
                phase1 <- feed runner True 1 fixtureSteps phase
                following <- case phase1 of
                    InFollowing _ f -> pure f
                    InRestoration _ -> fail "expected following"
                let q = byAsset (pA, "")
                    model2 =
                        applySteps
                            (applySteps live0 fixtureSteps)
                            fixtureNext
                before <- ask runner q
                seen <- newIORef Nothing
                r <- try $ transact' runner $ do
                    -- the production follow step: the block, then its
                    -- rollback point, which moves the tip
                    (inverse, meta, _) <-
                        Backend.follow
                            following
                            (mkPoint 2, stepOp <$> fixtureNext)
                    Store.storeRollbackPoint
                        Rollbacks
                        (Value (mkPoint 2))
                        RollbackPoint
                            { rpInverses = [inverse]
                            , rpMeta = meta
                            }
                    -- the caller states the point of the block it applied
                    inside <- askAt (Just (Value (mkPoint 2))) q
                    -- the read-only helper reads the transaction's snapshot
                    viaHelper <- askTx q
                    rootInside <- root (hashing context) AssetsCol []
                    liftIO $ writeIORef seen (Just (inside, viaHelper, rootInside))
                    liftIO $ throwIO Abort
                (r :: Either Abort ()) `shouldBe` Left Abort
                after <- ask runner q
                after `shouldBe` before
                answerTip before `shouldBe` Just (Value (mkPoint 1))
                answerTip after `shouldBe` Just (Value (mkPoint 1))
                readIORef seen >>= \case
                    Nothing -> expectationFailure "the query did not run"
                    Just (inside, viaHelper, rootInside) -> do
                        -- the answer carries the caller's point with the new root
                        answerTip inside `shouldBe` Just (Value (mkPoint 2))
                        answerRoot inside `shouldBe` rootInside
                        -- the helper reports the snapshot's tip, and the
                        -- same holders and root as the explicit query
                        answerTip viaHelper `shouldBe` Just (Value (mkPoint 1))
                        answerHolders viaHelper `shouldBe` answerHolders inside
                        answerRoot viaHelper `shouldBe` rootInside
                        answerExpected inside
                            `shouldBe` modelAsset model2 (pA, "")
                        answerRoot inside `shouldBe` rootInside
                        answerRoot inside `shouldSatisfy` (/= answerRoot before)
                        verify rootInside q inside `shouldBe` True

    describe "properties" $ do
        it "matches the model and verifies after restoring and following"
            $ do
                counters <- newIORef (Counters 0 0 0 0)
                result <-
                    quickCheckWithResult
                        stdArgs{QC.maxSuccess = 15, QC.chatty = False}
                        $ forAll genBlocks
                        $ \blocks ->
                            forAll (choose (0, length blocks)) $ \restoreCount ->
                                ioProperty
                                    $ withTmp
                                    $ \dir -> withStore dir $ \runner live0 phase0 -> do
                                        (_, model) <-
                                            foldM
                                                ( \(ph, m) (n, b) -> do
                                                    ph' <- feed runner (n > restoreCount) n b ph
                                                    pure (ph', applySteps m b)
                                                )
                                                (phase0, live0)
                                                (zip [1 ..] blocks)
                                        checkAll counters runner model (length blocks)
                case result of
                    Success{} -> pure ()
                    _ -> expectationFailure (show result)
                Counters{..} <- readIORef counters
                putStrLn
                    $ "asset queries: "
                        <> show cTotal
                        <> ", with several holders: "
                        <> show cMulti
                        <> ", empty in a populated tree: "
                        <> show cEmptyPopulated
                        <> ", empty tree: "
                        <> show cEmptyTree

    describe "verifier" $ do
        let q = byAsset (pA, "")
        it "accepts the answer against the independent root"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} -> do
                envTrusted `shouldSatisfy` isJust
                length (answerHolders envAnswer) `shouldBe` 3
                verify envTrusted q envAnswer `shouldBe` True

        it "rejects a changed output byte in any holder"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                threeHolders envAnswer $ \_ _ _ ->
                    forM_ [0 .. 2] $ \i ->
                        forM_ [0, 20, -1] $ \pos -> do
                            let h = answerHolders envAnswer !! i
                                at = if pos < 0 then BS.length (holderBytes h) - 1 else pos
                                h' = h{holderBytes = flipByte at (holderBytes h)}
                            rejectsMutation
                                envTrusted
                                q
                                envAnswer
                                ( q
                                , envAnswer{answerHolders = setAt i h' (answerHolders envAnswer)}
                                , envTrusted
                                )

        it "rejects a changed policy"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                threeHolders envAnswer $ \h _ _ -> do
                    let moved = h{holderAsset = assetOf pB ""}
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        (byAsset (pB, ""), envAnswer, envTrusted)
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        ( q
                        , envAnswer{answerHolders = setAt 0 moved (answerHolders envAnswer)}
                        , envTrusted
                        )

        it "rejects a changed name"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                threeHolders envAnswer $ \h _ _ -> do
                    let moved = h{holderAsset = assetOf pA "X"}
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        (byAsset (pA, "X"), envAnswer, envTrusted)
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        ( q
                        , envAnswer{answerHolders = setAt 0 moved (answerHolders envAnswer)}
                        , envTrusted
                        )

        it "rejects a changed output reference"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                threeHolders envAnswer $ \_ _ _ ->
                    forM_ [0 .. 2] $ \i -> do
                        let h = answerHolders envAnswer !! i
                            h' = h{holderOutput = mkKey 99}
                        rejectsMutation
                            envTrusted
                            q
                            envAnswer
                            ( q
                            , envAnswer{answerHolders = setAt i h' (answerHolders envAnswer)}
                            , envTrusted
                            )

        it "rejects a dropped holder, whichever it is"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                threeHolders envAnswer $ \_ _ _ ->
                    forM_ [0 .. 2] $ \i ->
                        rejectsMutation
                            envTrusted
                            q
                            envAnswer
                            ( q
                            , envAnswer{answerHolders = dropAt i (answerHolders envAnswer)}
                            , envTrusted
                            )

        it "rejects an added holder"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer, envLater} ->
                threeHolders envAnswer $ \h _ _ -> do
                    let invented = h{holderOutput = mkKey 99}
                        withExtra extra =
                            envAnswer
                                { answerHolders = answerHolders envAnswer <> [extra]
                                }
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        (q, withExtra invented, envTrusted)
                    -- a holder that exists, but only in a later state
                    length (answerHolders envLater) `shouldBe` 3
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        ( q
                        , envAnswer{answerHolders = answerHolders envLater}
                        , envTrusted
                        )

        it "rejects a different asset root"
            $ withAnswered q
            $ \Env{envTrusted, envOtherRoot, envAnswer} -> do
                envOtherRoot `shouldSatisfy` (/= envTrusted)
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    (q, envAnswer, envOtherRoot)
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    (q, envAnswer, Nothing)
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    (q, envAnswer{answerRoot = envOtherRoot}, envTrusted)

        it "rejects the address root of the same state"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer, envAddressRoot} -> do
                envAddressRoot `shouldSatisfy` isJust
                envAddressRoot `shouldSatisfy` (/= envTrusted)
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    (q, envAnswer, envAddressRoot)

        it "rejects a changed quantity, a reordered list and a bad proof"
            $ withAnswered q
            $ \Env{envAt, envTrusted, envAnswer} -> do
                threeHolders envAnswer $ \h1 h2 h3 -> do
                    let h1' = h1{holderQuantity = holderQuantity h1 + 1}
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        ( q
                        , envAnswer{answerHolders = [h1', h2, h3]}
                        , envTrusted
                        )
                    rejectsMutation
                        envTrusted
                        q
                        envAnswer
                        ( q
                        , envAnswer{answerHolders = [h2, h1, h3]}
                        , envTrusted
                        )
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    (q, envAnswer{answerProof = Nothing}, envTrusted)
                -- the proof of another prefix, with the right holders
                let other = envAt (byAsset (pA, "X"))
                answerProof other `shouldSatisfy` isJust
                rejectsMutation
                    envTrusted
                    q
                    envAnswer
                    ( q
                    , envAnswer{answerProof = answerProof other}
                    , envTrusted
                    )

        it
            "rejects holders whose references disagree with the merge positions"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                case (answerProof envAnswer, answerHolders envAnswer) of
                    (Just proof@(CompletenessWitness ((i, j) : _) _), hs)
                        | length hs == 3 -> do
                            rootHash <- maybe (fail "no root") pure envTrusted
                            let hi = hs !! i
                                hj = hs !! j
                                ki = treeKey (holderOutput hi)
                                kj = treeKey (holderOutput hj)
                                split = length (takeWhile id (zipWith (==) ki kj))
                                flipAt n key =
                                    take n key
                                        <> [oppositeDirection (key !! n)]
                                        <> drop (n + 1) key
                                refOf = BL.fromStrict . keyToByteString
                                hi' = hi{holderOutput = refOf (flipAt split ki)}
                                hj' = hj{holderOutput = refOf (flipAt split kj)}
                                forged =
                                    setAt i hi' (setAt j hj' hs)
                                leafOfHolder h =
                                    Indirect
                                        ( assetLeafKey
                                            (holderAsset h)
                                            (treeKey (holderOutput h))
                                        )
                                        ( fromV
                                            (fromKV context)
                                            (BL.fromStrict (holderBytes h))
                                        )
                            -- the references really differ, in the split bit only
                            treeKey (holderOutput hi') `shouldBe` flipAt split ki
                            holderOutput hi' `shouldSatisfy` (/= holderOutput hi)
                            -- the proof library's fold alone accepts this
                            foldCompletenessProof
                                (hashing context)
                                rootHash
                                (assetPrefix (assetOf pA ""))
                                (leafOfHolder <$> forged)
                                proof
                                `shouldBe` Just rootHash
                            verify envTrusted q envAnswer `shouldBe` True
                            verify envTrusted q envAnswer{answerHolders = forged}
                                `shouldBe` False
                    _ -> expectationFailure "expected a witness over three holders"

        it "answers False, never raises, on malformed witness steps"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} -> do
                verify envTrusted q envAnswer `shouldBe` True
                let withProof p = envAnswer{answerProof = Just p}
                    total a = evaluate (verify envTrusted q a) `shouldReturn` False
                case answerProof envAnswer of
                    Just (CompletenessWitness ops steps) -> do
                        length steps `shouldSatisfy` (> 0)
                        total (withProof (CompletenessWitness ops (stepsOf 0 <$> steps)))
                        total (withProof (CompletenessWitness ops (stepsOf 100000 <$> steps)))
                        total (withProof (CompletenessWitness [(0, 99)] steps))
                        total (withProof (CompletenessWitness [(0, 1), (0, 1)] steps))
                        total (withProof (CompletenessWitness [] steps))
                    _ -> expectationFailure "expected a witness"

        it
            "answers False, never raises, on a witness step that takes no bit after a genuine one"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} -> do
                verify envTrusted q envAnswer `shouldBe` True
                case answerProof envAnswer of
                    Just (CompletenessWitness ops steps) -> do
                        steps `shouldSatisfy` (not . null)
                        evaluate
                            ( verify
                                envTrusted
                                q
                                envAnswer
                                    { answerProof =
                                        Just (CompletenessWitness ops (zeroAfterFirst steps))
                                    }
                            )
                            `shouldReturn` False
                    _ -> expectationFailure "expected a witness"

        it
            "answers False, never raises, on witness steps whose lengths overflow the sum"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} -> do
                verify envTrusted q envAnswer `shouldBe` True
                case answerProof envAnswer of
                    Just (CompletenessWitness ops steps) -> do
                        steps `shouldSatisfy` (not . null)
                        let wrapped = overflowing steps
                        -- the lengths add up, modulo the word size, to the genuine total
                        sum (stepConsumed <$> wrapped)
                            `shouldBe` sum (stepConsumed <$> steps)
                        evaluate
                            ( verify
                                envTrusted
                                q
                                envAnswer
                                    { answerProof =
                                        Just (CompletenessWitness ops wrapped)
                                    }
                            )
                            `shouldReturn` False
                    _ -> expectationFailure "expected a witness"

        it
            "rejects an added holder inside the subtree, never named by the merges"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer} ->
                case (answerProof envAnswer, answerHolders envAnswer) of
                    (Just proof@(CompletenessWitness _ _), hs@(h : _))
                        | length hs == 3 -> do
                            rootHash <- maybe (fail "no root") pure envTrusted
                            let key = treeKey (holderOutput h)
                                nearby =
                                    h
                                        { holderOutput =
                                            BL.fromStrict
                                                ( keyToByteString
                                                    ( init key
                                                        <> [oppositeDirection (last key)]
                                                    )
                                                )
                                        }
                                leafOfHolder x =
                                    Indirect
                                        ( assetLeafKey
                                            (holderAsset x)
                                            (treeKey (holderOutput x))
                                        )
                                        ( fromV
                                            (fromKV context)
                                            (BL.fromStrict (holderBytes x))
                                        )
                                relative x = drop (length (assetPrefix (assetOf pA ""))) (jump (leafOfHolder x))
                                lcp = foldr1 (\a b -> map fst (takeWhile (uncurry (==)) (zip a b)))
                            -- the extra reference is new, and keeps the common prefix
                            holderOutput nearby `shouldSatisfy` (`notElem` (holderOutput <$> hs))
                            lcp (relative <$> hs <> [nearby]) `shouldBe` lcp (relative <$> hs)
                            -- the proof library's fold alone ignores the extra leaf
                            foldCompletenessProof
                                (hashing context)
                                rootHash
                                (assetPrefix (assetOf pA ""))
                                (leafOfHolder <$> hs <> [nearby])
                                proof
                                `shouldBe` Just rootHash
                            verify envTrusted q envAnswer `shouldBe` True
                            verify
                                envTrusted
                                q
                                envAnswer{answerHolders = hs <> [nearby]}
                                `shouldBe` False
                    _ -> expectationFailure "expected a witness over three holders"

    describe "exclusion proof" $ do
        let missing = byAsset (pA, "A")
            -- the genuine answer for an asset the first state lacks
            withGenuine act =
                withAnswered missing $ \env@Env{envTrusted, envAnswer} -> do
                    verify envTrusted missing envAnswer `shouldBe` True
                    case answerProof envAnswer of
                        Just (CompletenessEmpty (ExclusionWitness target ip)) -> do
                            proofSteps ip `shouldSatisfy` (not . null)
                            act env target ip
                        _ -> expectationFailure "expected an exclusion witness"
            replaced Env{envAnswer} target ip steps =
                envAnswer
                    { answerProof =
                        Just
                            ( CompletenessEmpty
                                (ExclusionWitness target ip{proofSteps = steps})
                            )
                    }
            rejected env@Env{envTrusted} target ip steps =
                evaluate (verify envTrusted missing (replaced env target ip steps))
                    `shouldReturn` False
        it "answers False, never raises, on malformed exclusion steps"
            $ withGenuine
            $ \env target ip -> do
                rejected env target ip (stepsOf 0 <$> proofSteps ip)
                rejected env target ip (stepsOf 100000 <$> proofSteps ip)
                rejected env target ip (drop 1 (proofSteps ip))
        it
            "answers False, never raises, on an exclusion step that takes no bit after a genuine one"
            $ withGenuine
            $ \env target ip ->
                rejected env target ip (zeroAfterFirst (proofSteps ip))
        it
            "answers False, never raises, on exclusion steps whose lengths overflow the sum"
            $ withGenuine
            $ \env target ip -> do
                let wrapped = overflowing (proofSteps ip)
                sum (stepConsumed <$> wrapped)
                    `shouldBe` sum (stepConsumed <$> proofSteps ip)
                rejected env target ip wrapped

    describe "policy answer" $ do
        let q = ByPolicy pA
        it "rejects an answer that omits one asset of the policy"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer, envAt} -> do
                let isX h = holderAsset h == assetOf pA "X"
                    hs = answerHolders envAnswer
                length (filter isX hs) `shouldBe` 1
                length (filter (not . isX) hs) `shouldBe` 3
                verify envTrusted q envAnswer `shouldBe` True
                -- without the second asset, proof kept
                verify
                    envTrusted
                    q
                    envAnswer{answerHolders = filter (not . isX) hs}
                    `shouldBe` False
                -- without the first asset, proof kept
                verify
                    envTrusted
                    q
                    envAnswer{answerHolders = filter isX hs}
                    `shouldBe` False
                -- the complete answer for one asset, offered as the policy's
                let one = envAt (byAsset (pA, ""))
                length (answerHolders one) `shouldBe` 3
                -- genuine answers of the same state, each narrower than
                -- the policy answer, each proved against the same root
                let onlyX = envAt (byAsset (pA, "X"))
                length (answerHolders onlyX) `shouldBe` 1
                answerRoot one `shouldBe` envTrusted
                answerRoot onlyX `shouldBe` envTrusted
                verify envTrusted (byAsset (pA, "")) one `shouldBe` True
                verify envTrusted (byAsset (pA, "X")) onlyX `shouldBe` True
                verify envTrusted q one `shouldBe` False
                verify envTrusted q onlyX `shouldBe` False

        it "rejects a holder of another policy"
            $ withAnswered q
            $ \Env{envTrusted, envAnswer, envAt} -> do
                verify envTrusted q envAnswer `shouldBe` True
                let elsewhere = envAt (byAsset (pB, "A"))
                length (answerHolders elsewhere) `shouldBe` 2
                verify
                    envTrusted
                    q
                    envAnswer
                        { answerHolders =
                            answerHolders envAnswer <> take 1 (answerHolders elsewhere)
                        }
                    `shouldBe` False

    describe "empty answers" $ do
        it "proves an empty tree: no root, no holders, no proof"
            $ withTmp
            $ \dir -> withStore dir $ \runner live0 _ -> do
                trusted <- independentRoot live0
                trusted `shouldBe` Nothing
                someRoot <- withFixture (\_ m -> independentRoot m)
                someRoot `shouldSatisfy` isJust
                forM_ [byAsset (pA, ""), ByPolicy pA] $ \q -> do
                    a <- ask runner q
                    answerRoot a `shouldBe` Nothing
                    answerHolders a `shouldBe` []
                    answerProof a `shouldBe` Nothing
                    verify Nothing q a `shouldBe` True
                    verify someRoot q a `shouldBe` False

        it "answers a store with no UTxO at all instead of refusing it"
            $ withTmp
            $ \dir -> do
                withRocksDB dir $ \db -> do
                    runner@RunTransaction{transact} <-
                        newRunRocksDBTransaction db prisms
                    setup nullTracer runner armageddonParams
                    a <- transact (queryAssetHolders ctx Nothing (assetOf pA ""))
                    answerHolders a `shouldBe` []
                    verify Nothing (byAsset (pA, "")) a `shouldBe` True

        it "proves a missing asset or policy in a populated tree"
            $ withFixture
            $ \runner model -> do
                trusted <- independentRoot model
                trusted `shouldSatisfy` isJust
                let missing =
                        [ byAsset (pA, "A") -- policy held, name not
                        , byAsset (pB, "X") -- name held elsewhere
                        , byAsset (pC, "") -- empty name under a held policy
                        , ByPolicy (policy 0xD4) -- policy not held
                        , byAsset (policy 0xD4, "")
                        ]
                forM_ missing $ \q -> do
                    a <- ask runner q
                    answerHolders a `shouldBe` []
                    answerRoot a `shouldBe` trusted
                    answerProof a `shouldSatisfy` isEmptinessProof
                    verify trusted q a `shouldBe` True
                -- the same answers are not accepted against another root
                other <- independentRoot (applySteps model fixtureNext)
                forM_ missing $ \q -> do
                    a <- ask runner q
                    verify other q a `shouldBe` False
                    verify Nothing q a `shouldBe` False

        it "never accepts an empty list as absence without the proof"
            $ withAnswered (byAsset (pA, ""))
            $ \Env{envAt, envTrusted, envAnswer} -> do
                let q = byAsset (pA, "")
                    emptied p = envAnswer{answerHolders = [], answerProof = p}
                verify envTrusted q envAnswer `shouldBe` True
                -- (a) no proof
                verify envTrusted q (emptied Nothing) `shouldBe` False
                -- (b) the vacuous exclusion proof
                verify
                    envTrusted
                    q
                    (emptied (Just (CompletenessEmpty ExclusionEmpty)))
                    `shouldBe` False
                -- (c) the proof that another asset is absent
                let gone = envAt (byAsset (pA, "A"))
                answerProof gone `shouldSatisfy` isEmptinessProof
                verify envTrusted q (emptied (answerProof gone))
                    `shouldBe` False
                -- (d) the empty-tree answer against the populated root
                verify
                    envTrusted
                    q
                    (AssetAnswer (answerTip envAnswer) Nothing [] Nothing)
                    `shouldBe` False

        it "rejects a stale proof of absence once the asset is minted"
            $ withTmp
            $ \dir -> withStore dir $ \runner live0 phase -> do
                let q = byAsset (pA, "A")
                    model1 = applySteps live0 fixtureSteps
                    model2 = applySteps model1 fixtureMint
                phase1 <- feed runner True 1 fixtureSteps phase
                before <- ask runner q
                _ <- feed runner True 2 fixtureMint phase1
                after <- ask runner q
                r1 <- independentRoot model1
                r2 <- independentRoot model2
                r2 `shouldSatisfy` (/= r1)
                -- absent at the first root, held at the second
                answerHolders before `shouldBe` []
                answerProof before `shouldSatisfy` isEmptinessProof
                verify r1 q before `shouldBe` True
                length (answerHolders after) `shouldBe` 1
                verify r2 q after `shouldBe` True
                -- the old exclusion proof under the new root
                let stale =
                        after
                            { answerHolders = []
                            , answerProof = answerProof before
                            }
                answerRoot stale `shouldBe` r2
                verify r2 q stale `shouldBe` False
                -- and the old answer, root included, under the new root
                verify r2 q before `shouldBe` False

        it
            "rejects an exclusion witness whose declared path contradicts its steps"
            $ withAnswered (byAsset (pA, ""))
            $ \Env{envAt, envTrusted, envAnswer} -> do
                let q = byAsset (pA, "")
                    target = assetPrefix (assetOf pA "")
                    gone = envAt (byAsset (pA, "A"))
                rootHash <- maybe (fail "no root") pure envTrusted
                length (answerHolders envAnswer) `shouldBe` 3
                case answerProof gone of
                    Just (CompletenessEmpty (ExclusionWitness _ ip)) -> do
                        let key = proofKey ip
                            rootJump = length (proofRootJump ip)
                            forge k =
                                ExclusionWitness target ip{proofKey = k}
                            flipped =
                                [ take n key
                                    <> [oppositeDirection (key !! n)]
                                    <> drop (n + 1) key
                                | n <- [0 .. rootJump - 1]
                                ]
                            inserted =
                                [ take n key <> [d] <> drop n key
                                | n <- [rootJump .. length key]
                                , d <- [L, R]
                                ]
                            deleted =
                                [ take n key <> drop (n + 1) key
                                | n <- [rootJump .. length key - 1]
                                ]
                            forged = forge <$> (flipped <> inserted <> deleted)
                            fooled =
                                [ f
                                | f <- forged
                                , verifyExclusionProof
                                    (hashing context)
                                    rootHash
                                    f
                                ]
                        -- the asset is held, so absence must never verify
                        verify envTrusted q envAnswer `shouldBe` True
                        rootJump `shouldSatisfy` (>= 1)
                        -- the proof library alone is fooled by some of them
                        fooled `shouldSatisfy` (not . null)
                        forM_ fooled $ \f ->
                            verify
                                envTrusted
                                q
                                envAnswer
                                    { answerHolders = []
                                    , answerProof = Just (CompletenessEmpty f)
                                    }
                                `shouldBe` False
                    _ -> expectationFailure "expected an exclusion witness"

        it "refuses to answer from a store written before the asset tree"
            $ withTmp
            $ \dir -> do
                writeLegacy dir
                withRocksDB dir $ \db -> do
                    RunTransaction{transact} <-
                        newRunRocksDBTransaction db prisms
                    r <-
                        try
                            $ transact
                            $ queryAssetHolders ctx Nothing (assetOf pA "")
                    case r of
                        Left LegacyStoreRefused -> pure ()
                        Right (a :: Answer) ->
                            expectationFailure
                                ("answered from a legacy store: " <> show a)
                    r2 <-
                        try
                            $ transact
                            $ queryPolicyHolders ctx Nothing pA
                    case r2 of
                        Left LegacyStoreRefused -> pure ()
                        Right (a :: Either AssetIdFailure Answer) ->
                            expectationFailure
                                ("answered from a legacy store: " <> show a)

-- ---------------------------------------------------------------------
-- The property's checks and counters

data Counters = Counters
    { cTotal :: Int
    , cMulti :: Int
    , cEmptyPopulated :: Int
    , cEmptyTree :: Int
    }

{- | Every asset and policy of the universe, against the model and the
independent root; counts the interesting answers it reaches.
-}
checkAll :: IORef Counters -> Runner -> Model -> Int -> IO Bool
checkAll counters runner model blocks = do
    trusted <- independentRoot model
    let queries =
            (byAsset <$> universe) <> (ByPolicy <$> policies)
        expectedFor (ByAsset a) =
            modelAsset model (assetPolicy a, assetName a)
        expectedFor (ByPolicy p) = modelPolicy model p
    forM_ queries $ \q -> do
        a <- ask runner q
        answerExpected a `shouldBe` expectedFor q
        verify trusted q a `shouldBe` True
        answerRoot a `shouldBe` trusted
        answerTip a `shouldBe` Just (Value (mkPoint blocks))
        modifyIORef' counters $ \c ->
            c
                { cTotal = cTotal c + 1
                , cMulti =
                    cMulti c + fromEnum (length (answerHolders a) > 1)
                , cEmptyPopulated =
                    cEmptyPopulated c
                        + fromEnum (null (answerHolders a) && isJust trusted)
                , cEmptyTree =
                    cEmptyTree c + fromEnum (isNothing trusted)
                }
    pure True
