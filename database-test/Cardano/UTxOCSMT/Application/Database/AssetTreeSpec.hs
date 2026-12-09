{-# LANGUAGE TupleSections #-}

{- | The asset tree follows the UTxO set.

Every expected value in this module comes from one of three places:
the model of the live UTxO set ('modelLeaves'), the production address
context ('context' from the application: its key iso and leaf value),
or a second tree built independently from the layout bytes
('independentRoot'). None comes from the code that maintains the tree.

Stores are opened through the production startup path: 'openStore'
(crash recovery included) and 'setupDB'.
-}
module Cardano.UTxOCSMT.Application.Database.AssetTreeSpec
    ( spec
    )
where

import CSMT (FromKV (..))
import CSMT.Hashes
    ( Hash
    , renderHash
    )
import CSMT.Interface (Indirect (..), Key, root)
import CSMT.MTS (ReplayEvent (..))
import CSMT.Proof.Completeness (collectValues)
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
import Cardano.UTxOCSMT.Application.Database.Backend
    ( BackendEvent (..)
    , createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( armageddon
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    , assetLeafKey
    , assetName
    , assetPolicy
    , outputAssets
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeFailure (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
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
import Cardano.UTxOCSMT.Application.Run.Traces (MainTraces (..))
import Cardano.UTxOCSMT.Application.UTxOs (unsafeMkTxIn)
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend qualified as Backend
import ChainFollower.Rollbacks.Store qualified as Store
import ChainFollower.Runner
    ( Phase (..)
    , processBlock
    , rollbackTo
    )
import Codec.Serialise (serialise)
import Control.Exception
    ( Exception
    , SomeException
    , fromException
    , throwIO
    , try
    )
import Control.Lens (view)
import Control.Monad (foldM, forM, forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Tracer (Tracer (..), nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.IORef
    ( atomicModifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (sort, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word64, Word8)
import Database.KV.Cursor (Entry (..), firstEntry, nextEntry)
import Database.KV.Transaction (iterating)
import Database.KV.Transaction qualified as KV
import Database.RocksDB (BatchOp, ColumnFamily)
import Numeric.Natural (Natural)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )
import Test.QuickCheck
    ( Gen
    , choose
    , elements
    , forAll
    , ioProperty
    , sublistOf
    , tabulate
    , withMaxSuccess
    )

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

type Block = [Op]

type TestPhase =
    Phase
        IO
        ColumnFamily
        Cols
        BatchOp
        (Point, Block)
        [Op]
        (Hash, Maybe Hash)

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

{- | Open the store through the production startup path ('openStore',
then 'setupDB'), then run an action with the runner, the UTxO set the
genesis left, and a fresh restoration continuation.
-}
withStore
    :: FilePath
    -> Tracer IO MainTraces
    -> Tracer IO BackendEvent
    -> (Runner -> Live -> TestPhase -> IO a)
    -> IO a
withStore dir mainTracer backendTracer act =
    withRocksDB dir $ \db -> do
        (runner, kvOps) <- openStore mainTracer db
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
                    backendTracer
                    nullTracer
                    kvOps
                    assetTreeOps
                    slotHash
        live0 <- Map.fromList <$> transact' runner readKV
        act runner live0 (InRestoration restoring)

withQuietStore
    :: FilePath -> (Runner -> Live -> TestPhase -> IO a) -> IO a
withQuietStore dir = withStore dir nullTracer nullTracer

transact' :: Runner -> Tx a -> IO a
transact' RunTransaction{transact} = transact

-- ---------------------------------------------------------------------
-- Reading the store (independent of the code that maintains it)

-- | Leaves of the asset tree: absolute key and leaf hash, sorted.
assetLeaves :: Tx [(Key, ByteString)]
assetLeaves =
    sort
        . fmap (\(Indirect j v) -> (j, renderHash v))
        <$> collectValues AssetsCol [] []

assetRoot :: Tx (Maybe ByteString)
assetRoot = fmap renderHash <$> root hashing AssetsCol []
  where
    CSMTContext{hashing} = context

-- | Every record of the asset column, reachable or not.
assetRecords :: Tx [Key]
assetRecords = iterating AssetsCol $ do
    first <- firstEntry
    let go acc Nothing = pure (reverse acc)
        go acc (Just Entry{entryKey}) = do
            next <- nextEntry
            go (entryKey : acc) next
    go [] first

-- | The whole UTxO column.
readKV :: Tx [(BL.ByteString, BL.ByteString)]
readKV = iterating KVCol $ do
    first <- firstEntry
    let go acc Nothing = pure (reverse acc)
        go acc (Just Entry{entryKey, entryValue}) = do
            next <- nextEntry
            go ((entryKey, entryValue) : acc) next
    go [] first

-- | Everything the invariants compare, in one read.
data Snapshot = Snapshot
    { snapKV :: [(BL.ByteString, BL.ByteString)]
    , snapLeaves :: [(Key, ByteString)]
    , snapAssetRoot :: Maybe ByteString
    }
    deriving stock (Eq, Show)

snapshot :: Runner -> IO Snapshot
snapshot runner =
    transact' runner
        $ Snapshot <$> readKV <*> assetLeaves <*> assetRoot

-- ---------------------------------------------------------------------
-- The model: the live UTxO set and what the asset tree must hold

type Live = Map BL.ByteString BL.ByteString

applyOps :: Live -> Block -> Live
applyOps = foldl step
  where
    step m (Insert k v) = Map.insert k v m
    step m (Delete k) = Map.delete k m

{- | The leaf set the layout prescribes for a live set. Key iso and leaf
value are the production address context's; the assets are the accepted
extraction of slice one.
-}
modelLeaves :: Live -> [(Key, ByteString)]
modelLeaves live =
    sort
        [ (assetLeafKey a (view isoK k), renderHash (fromV v))
        | (k, v) <- Map.toList live
        , (a, _) <- extractOrFail v
        ]
  where
    CSMTContext{fromKV = FromKV{isoK, fromV}} = context

extractOrFail :: BL.ByteString -> [(AssetId, Natural)]
extractOrFail v =
    either
        (error . ("fixture does not decode: " <>) . show)
        id
        (outputAssets (BL.toStrict v))

{- | Root of the asset tree for a live set, built in a second store by
inserting the layout bytes (policy, name length, name, stored key) as
plain keys with the generic insertion. Shares no code with the asset
tree maintenance and none with 'assetLeafKey'.
-}
independentRoot :: Live -> IO (Maybe ByteString)
independentRoot live =
    withSystemTempDirectory "asset-tree-oracle" $ \dir ->
        withRocksDB dir $ \db -> do
            (runner, _) <- openStore nullTracer db
            let CSMTContext{fromKV, hashing} = context
                CSMTOps{csmtInsert} =
                    mkCSMTOps fromKV{treePrefix = const []} hashing
            forM_ (Map.toList live) $ \(k, v) ->
                forM_ (extractOrFail v) $ \(a, _) ->
                    transact' runner $ csmtInsert (layoutBytes a k) v
            transact' runner
                $ fmap renderHash <$> root hashing CSMTCol []
  where
    layoutBytes a k =
        BL.fromStrict (assetPolicy a)
            <> BL.singleton (fromIntegral (BS.length (assetName a)))
            <> BL.fromStrict (assetName a)
            <> k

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
names = ["", "A", "AB", BS.pack [0, 1, 255]]

mkOutput
    :: Addr -> [(ByteString, ByteString, Integer)] -> BL.ByteString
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

-- | A hand-written state: n > 1 outputs, assets, holders per asset.
fixtureBlock :: Block
fixtureBlock =
    [ Insert (mkKey 1) (mkOutput h1 [(pA, "", 10), (pB, "A", 5)])
    , Insert (mkKey 2) (mkOutput h2 [(pA, "", 20)])
    , Insert (mkKey 3) (mkOutput h1 [(pA, "", 30), (pC, "AB", 7)])
    , Insert (mkKey 4) (mkOutput h3 [])
    , Insert (mkKey 5) (mkOutput h3 [(pB, "A", 1)])
    ]
  where
    h1 = holder 0x11
    h2 = holder 0x22
    h3 = holder 0x33
    pA = policy 0xA1
    pB = policy 0xB2
    pC = policy 0xC3

-- | Leaves in 'fixtureBlock': 2 + 1 + 2 + 0 + 1.
fixtureLeafCount :: Int
fixtureLeafCount = 6

-- | Spends the two-asset output and adds one more holder of an asset.
fixtureNext :: Block
fixtureNext =
    [ Delete (mkKey 1)
    , Insert (mkKey 6) (mkOutput (holder 0x22) [(policy 0xA1, "", 3)])
    ]

-- | Moves an asset holder: spend and re-create in one block.
fixtureLast :: Block
fixtureLast =
    [ Delete (mkKey 2)
    , Insert (mkKey 7) (mkOutput (holder 0x11) [(policy 0xC3, "", 8)])
    ]

-- | Bytes that are not an output.
garbage :: BL.ByteString
garbage = "not an output"

-- ---------------------------------------------------------------------
-- Generators

genAssets :: Gen [(ByteString, ByteString, Integer)]
genAssets = do
    chosen <- sublistOf [(p, n) | p <- policies, n <- names]
    forM (take 4 chosen) $ \(p, n) -> do
        q <- choose (1, 1000)
        pure (p, n, q)

genOutput :: Gen BL.ByteString
genOutput = mkOutput <$> elements holders <*> genAssets

{- | A sequence of 3..7 blocks over a live set: creations of fresh
outputs, spends of live ones, and creations spent in the same block.
The first block creates at least one output.
-}
genBlocks :: Gen [Block]
genBlocks = do
    n <- choose (3, 7)
    go True n 0 []
  where
    go :: Bool -> Int -> Int -> [BL.ByteString] -> Gen [Block]
    go _ 0 _ _ = pure []
    go isFirst left next live = do
        c <- choose (if isFirst then 1 else 0, 4)
        creates <-
            forM [next .. next + c - 1] $ \i -> (,) (mkKey i) <$> genOutput
        spends <- sublistOf live
        within <- sublistOf (fst <$> creates)
        let block =
                [Insert k v | (k, v) <- creates]
                    <> [Delete k | k <- spends]
                    <> [Delete k | k <- within]
            live' = (live \\ spends) <> (fst <$> creates) \\ within
        (block :) <$> go False (left - 1) (next + c) live'

-- ---------------------------------------------------------------------
-- Driving blocks through the production backend

feed :: Runner -> Bool -> Int -> Block -> TestPhase -> IO TestPhase
feed RunTransaction{transact} withinWindow n block =
    processBlock
        nullTracer
        withinWindow
        transact
        Rollbacks
        1000
        (Value (mkPoint n))
        (mkPoint n, block)

{- | Feed blocks; the first @restoreCount@ are restored, the others
followed. After every block the store is compared with the model.
-}
runChecked
    :: Runner
    -> Live
    -> Int
    -> [Block]
    -> TestPhase
    -> IO (TestPhase, [Live])
runChecked runner live0 restoreCount blocks phase0 = do
    (phase, _, lives) <-
        foldM step (phase0, live0, []) (zip [1 ..] blocks)
    pure (phase, reverse lives)
  where
    step (phase, live, lives) (n, block) = do
        phase' <- feed runner (n > restoreCount) n block phase
        let live' = applyOps live block
        Snapshot{snapKV, snapLeaves} <- snapshot runner
        snapKV `shouldBe` Map.toAscList live'
        snapLeaves `shouldBe` modelLeaves live'
        pure (phase', live', live' : lives)

followFrom
    :: Runner -> Int -> [Block] -> TestPhase -> IO TestPhase
followFrom runner firstN blocks phase =
    foldM
        (\p (n, b) -> feed runner True n b p)
        phase
        (zip [firstN ..] blocks)

-- | Roll the following phase back to the point of block @target@.
rollbackOnce :: Runner -> TestPhase -> Int -> IO Snapshot
rollbackOnce runner phase target = do
    case phase of
        InFollowing n following -> do
            (result, _) <-
                transact' runner
                    $ rollbackTo
                        Rollbacks
                        following
                        n
                        (Value (mkPoint target))
            case result of
                Store.RollbackSucceeded _ -> pure ()
                Store.RollbackImpossible ->
                    fail "unexpected RollbackImpossible"
        InRestoration _ -> fail "expected following"
    snapshot runner

withTmp :: (FilePath -> IO a) -> IO a
withTmp = withSystemTempDirectory "asset-tree"

data Abort = Abort
    deriving stock (Eq, Show)

instance Exception Abort

data Interrupted = Interrupted
    deriving stock (Eq, Show)

instance Exception Interrupted

-- | Where inside the restore-to-follow transition to interrupt.
data Cut
    = -- | before the journal replay starts
      BeforeReplay
    | {- | after the replay sentinel and the tree expansion committed,
      at the first replay chunk
      -}
      AtFirstChunk
    | -- | when the replay loop is done, before the merge
      AtReplayStop
    | -- | after the whole replay
      AfterReplay
    deriving stock (Eq, Show)

-- | Tracers that raise 'Interrupted' once, at the cut.
interruptAt
    :: Cut -> IO (Tracer IO MainTraces, Tracer IO BackendEvent)
interruptAt cut = do
    armed <- newIORef True
    let fire = do
            live <- atomicModifyIORef' armed (False,)
            when live $ throwIO Interrupted
        mainTracer = Tracer $ \case
            JournalReplay ReplayStart{} | cut == AtFirstChunk -> fire
            JournalReplay ReplayStop | cut == AtReplayStop -> fire
            _ -> pure ()
        backendTracer = Tracer $ \case
            ReplayStarted | cut == BeforeReplay -> fire
            ReplayCompleted | cut == AfterReplay -> fire
            _ -> pure ()
    pure (mainTracer, backendTracer)

-- | Whether an exception is the asset failure, not another error.
isAssetFailure :: SomeException -> Bool
isAssetFailure e = isJust (fromException e :: Maybe AssetTreeFailure)

spec :: Spec
spec = describe "AssetTree" $ do
    describe "contents" $ do
        it "holds one leaf per holder and asset of the fixture"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner live0 phase -> do
                _ <- feed runner True 1 fixtureBlock phase
                Snapshot{snapLeaves} <- snapshot runner
                length snapLeaves `shouldBe` fixtureLeafCount
                snapLeaves
                    `shouldBe` modelLeaves (applyOps live0 fixtureBlock)

        it "leaves ADA-only outputs out of the tree"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                let adaOnly = [Insert (mkKey 4) (mkOutput (holder 0x11) [])]
                _ <- feed runner True 1 adaOnly phase
                Snapshot{snapKV, snapLeaves, snapAssetRoot} <-
                    snapshot runner
                length snapKV `shouldSatisfy` (> 1)
                snapLeaves `shouldBe` []
                snapAssetRoot `shouldBe` Nothing

        it "tracks the model after every restored and followed block"
            $ withMaxSuccess 25
            $ forAll genBlocks
            $ \blocks -> forAll (choose (0, length blocks))
                $ \restoreCount -> ioProperty $ withTmp $ \dir ->
                    withQuietStore dir $ \runner live0 phase ->
                        void (runChecked runner live0 restoreCount blocks phase)

        it "gives every leaf the address leaf value of its output"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                _ <- feed runner True 1 fixtureBlock phase
                Snapshot{snapKV, snapLeaves} <- snapshot runner
                let CSMTContext{fromKV = FromKV{fromV}} = context
                    addressLeafValues =
                        [renderHash (fromV v) | (_, v) <- snapKV]
                length snapLeaves `shouldBe` fixtureLeafCount
                forM_ snapLeaves $ \(_, leafValue) ->
                    addressLeafValues `shouldSatisfy` elem leafValue

        it "ends every leaf key with the production key of the output"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                _ <- feed runner True 1 fixtureBlock phase
                Snapshot{snapKV, snapLeaves} <- snapshot runner
                let CSMTContext{fromKV = FromKV{isoK}} = context
                    tails = [view isoK k | (k, _) <- snapKV]
                length snapLeaves `shouldBe` fixtureLeafCount
                forM_ snapLeaves $ \(key, _) ->
                    [ ()
                    | t <- tails
                    , drop (length key - length t) key == t
                    ]
                        `shouldSatisfy` (not . null)

        it "has the root of a tree built independently from the layout bytes"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner live0 phase -> do
                _ <- feed runner True 1 fixtureBlock phase
                Snapshot{snapAssetRoot} <- snapshot runner
                expected <-
                    independentRoot (applyOps live0 fixtureBlock)
                snapAssetRoot `shouldSatisfy` isJust
                snapAssetRoot `shouldBe` expected

    describe "same transaction" $ do
        it "undoes the asset writes when the transaction aborts"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                phase1 <- feed runner True 1 fixtureBlock phase
                before <- snapshot runner
                following <- case phase1 of
                    InFollowing _ f -> pure f
                    InRestoration _ -> fail "expected following"
                seen <- newIORef Nothing
                let extra =
                        [ Insert
                            (mkKey 9)
                            (mkOutput (holder 0x11) [(policy 0xA1, "Z", 3)])
                        , Delete (mkKey 2)
                        ]
                r <-
                    try
                        $ transact' runner
                        $ do
                            _ <- Backend.follow following (mkPoint 2, extra)
                            inside <- (,) <$> assetLeaves <*> assetRoot
                            liftIO $ writeIORef seen (Just inside)
                            liftIO $ throwIO Abort
                (r :: Either Abort ()) `shouldBe` Left Abort
                after <- snapshot runner
                after `shouldBe` before
                inside <- readIORef seen
                -- the block did reach the asset tree before the abort
                fmap snd inside
                    `shouldSatisfy` (/= Just (snapAssetRoot before))
                fmap fst inside
                    `shouldSatisfy` (/= Just (snapLeaves before))

    describe "undecodable output" $ do
        it "fails a restored insertion with the asset failure"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                before <- snapshot runner
                r <- try $ feed runner False 1 [Insert (mkKey 1) garbage] phase
                case r of
                    Left e -> e `shouldSatisfy` isAssetFailure
                    Right _ ->
                        expectationFailure "the undecodable output was accepted"
                snapshot runner >>= (`shouldBe` before)

        it "fails a restored deletion of an undecodable entry"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                -- an entry that is in the UTxO column but cannot be read
                transact' runner $ KV.insert KVCol (mkKey 1) garbage
                before <- snapshot runner
                r <- try $ feed runner False 1 [Delete (mkKey 1)] phase
                case r of
                    Left e -> e `shouldSatisfy` isAssetFailure
                    Right _ ->
                        expectationFailure "the undecodable entry was dropped"
                snapshot runner >>= (`shouldBe` before)

        it "fails a followed insertion with the asset failure"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                phase1 <- feed runner True 1 fixtureBlock phase
                before <- snapshot runner
                r <- try $ feed runner True 2 [Insert (mkKey 8) garbage] phase1
                case r of
                    Left e -> e `shouldSatisfy` isAssetFailure
                    Right _ ->
                        expectationFailure "the undecodable output was accepted"
                snapshot runner >>= (`shouldBe` before)

        it "fails a followed deletion of an undecodable entry"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                phase1 <- feed runner True 1 fixtureBlock phase
                transact' runner $ KV.insert KVCol (mkKey 8) garbage
                before <- snapshot runner
                r <- try $ feed runner True 2 [Delete (mkKey 8)] phase1
                case r of
                    Left e -> e `shouldSatisfy` isAssetFailure
                    Right _ ->
                        expectationFailure "the undecodable entry was dropped"
                snapshot runner >>= (`shouldBe` before)

    describe "create and spend in one block" $ do
        it "leaves no leaf and the inverse restores the prior root"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                phase1 <- feed runner True 1 fixtureBlock phase
                before <- snapshot runner
                let k1 = mkKey 20
                    k2 = mkKey 21
                    v1 = mkOutput (holder 0x11) [(policy 0xA1, "N", 4)]
                    v2 = mkOutput (holder 0x22) [(policy 0xA1, "N", 9)]
                phase2 <-
                    feed
                        runner
                        True
                        2
                        [Insert k1 v1, Insert k2 v2, Delete k1, Delete k2]
                        phase1
                during <- snapshot runner
                snapLeaves during `shouldBe` snapLeaves before
                snapAssetRoot during `shouldBe` snapAssetRoot before
                -- a surviving partner keeps its own leaf, in either order
                phase3 <-
                    feed
                        runner
                        True
                        3
                        [Insert k1 v1, Delete k1, Insert k2 v2]
                        phase2
                withPartner <- snapshot runner
                length (snapLeaves withPartner)
                    `shouldBe` length (snapLeaves before) + 1
                back <- rollbackOnce runner phase3 2
                snapAssetRoot back `shouldBe` snapAssetRoot before
                snapLeaves back `shouldBe` snapLeaves before

    describe "rollback" $ do
        it "restores the root of a multi-leaf state"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner live0 phase -> do
                phase1 <- feed runner True 1 fixtureBlock phase
                atTarget <- snapshot runner
                phase2 <- feed runner True 2 fixtureNext phase1
                phase3 <- feed runner True 3 fixtureLast phase2
                latest <- snapshot runner
                snapAssetRoot latest
                    `shouldSatisfy` (/= snapAssetRoot atTarget)
                back <- rollbackOnce runner phase3 1
                let live1 = applyOps live0 fixtureBlock
                snapLeaves back `shouldBe` modelLeaves live1
                length (snapLeaves back) `shouldBe` fixtureLeafCount
                expected <- independentRoot live1
                snapAssetRoot back `shouldSatisfy` isJust
                snapAssetRoot back `shouldBe` expected
                back `shouldBe` atTarget

        it "restores the asset root and holders of the target point"
            $ withMaxSuccess 15
            $ forAll genBlocks
            $ \blocks -> forAll (choose (1, length blocks - 1))
                $ \target -> ioProperty $ withTmp $ \dir ->
                    withQuietStore dir $ \runner live0 phase0 -> do
                        (phase, lives) <- runChecked runner live0 0 blocks phase0
                        after <- rollbackOnce runner phase target
                        let expectedLive = lives !! (target - 1)
                        snapKV after `shouldBe` Map.toAscList expectedLive
                        snapLeaves after `shouldBe` modelLeaves expectedLive
                        expected <- independentRoot expectedLive
                        snapAssetRoot after `shouldBe` expected

    describe "restoration followed by replay" $ do
        it "converges with following from the start"
            $ withMaxSuccess 20
            $ forAll genBlocks
            $ \blocks -> forAll (choose (1, length blocks))
                $ \restoreCount -> ioProperty $ do
                    direct <- withTmp $ \dir ->
                        withQuietStore dir $ \runner _ phase -> do
                            _ <- followFrom runner 1 blocks phase
                            snapshot runner
                    replayed <- withTmp $ \dir ->
                        withQuietStore dir $ \runner live0 phase -> do
                            _ <- runChecked runner live0 restoreCount blocks phase
                            snapshot runner
                    replayed `shouldBe` direct

        it "converges after a transition interrupted inside the replay"
            $ withMaxSuccess 16
            $ forAll genBlocks
            $ \blocks -> forAll (choose (2, length blocks))
                $ \restoreCount -> forAll
                    (elements (cutsFor blocks restoreCount))
                    $ \cut ->
                        tabulate "interrupted at" [show cut]
                            $ ioProperty
                            $ interruptedConverges blocks restoreCount cut

        forM_ [BeforeReplay, AtFirstChunk, AtReplayStop, AfterReplay] $ \cut ->
            it ("converges after a transition interrupted " <> show cut)
                $ interruptedConverges
                    [fixtureBlock, fixtureNext, fixtureLast]
                    2
                    cut

    describe "database reset" $ do
        it "leaves the asset column physically empty"
            $ withTmp
            $ \dir -> withQuietStore dir $ \runner _ phase -> do
                _ <- feed runner True 1 fixtureBlock phase
                before <- transact' runner assetRecords
                length before `shouldSatisfy` (> fixtureLeafCount)
                armageddon nullTracer runner armageddonParams
                after <- transact' runner assetRecords
                after `shouldBe` []
                Snapshot{snapKV, snapLeaves, snapAssetRoot} <-
                    snapshot runner
                snapKV `shouldBe` []
                snapLeaves `shouldBe` []
                snapAssetRoot `shouldSatisfy` isNothing

{- | The cuts that can fire for a restored prefix. The cuts inside the
replay need a journal entry to replay: some output created by the
restored prefix and still live at its end.
-}
cutsFor :: [Block] -> Int -> [Cut]
cutsFor blocks restoreCount =
    [BeforeReplay, AfterReplay]
        <> [ cut
           | not (Map.null (applyOps Map.empty (concat early)))
           , cut <- [AtFirstChunk, AtReplayStop]
           ]
  where
    early = take (restoreCount - 1) blocks

{- | Restore the blocks before @restoreCount@, interrupt the transition
started by the next one at the cut, reopen through the production
startup path, transition again, follow the rest, and compare with
following everything from the start and with the model.
-}
interruptedConverges :: [Block] -> Int -> Cut -> IO ()
interruptedConverges blocks restoreCount cut = do
    (live0, direct) <- withTmp $ \dir ->
        withQuietStore dir $ \runner live0 phase -> do
            _ <- followFrom runner 1 blocks phase
            (,) live0 <$> snapshot runner
    recovered <- withTmp $ \dir -> do
        let early = take (restoreCount - 1) blocks
            trigger = blocks !! (restoreCount - 1)
            rest = drop restoreCount blocks
        (mainTracer, backendTracer) <- interruptAt cut
        r <- try
            $ withStore dir mainTracer backendTracer
            $ \runner _ phase -> do
                phase1 <-
                    foldM
                        (\p (n, b) -> feed runner False n b p)
                        phase
                        (zip [1 ..] early)
                -- the next block starts the transition
                void (feed runner True restoreCount trigger phase1)
        case r of
            Left Interrupted -> pure ()
            Right () ->
                expectationFailure
                    ("the transition was not interrupted at " <> show cut)
        -- reopen through the production startup path
        withQuietStore dir $ \runner _ phase -> do
            phase1 <- feed runner True restoreCount trigger phase
            _ <- followFrom runner (restoreCount + 1) rest phase1
            snapshot runner
    recovered `shouldBe` direct
    snapLeaves recovered
        `shouldBe` modelLeaves (foldl applyOps live0 blocks)
