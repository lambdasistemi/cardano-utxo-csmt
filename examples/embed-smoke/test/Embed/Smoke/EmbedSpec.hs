{- | The embedding contract, run from a package that sees only the public
libraries of cardano-utxo-csmt: one store with a column of the
embedder's own, one follower, one transaction per block.
-}
module Embed.Smoke.EmbedSpec
    ( spec
    )
where

import CSMT.Hashes (Hash)
import Cardano.UTxOCSMT.Application.Database.AssetQuery
    ( AssetAnswer (..)
    , AssetQuery (..)
    , verifyAssetAnswer
    )
import Cardano.UTxOCSMT.Application.Database.Backend
    ( createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock (..)
    , EmbeddedColumns (..)
    , EmbeddedStore (..)
    , HeadMismatch (..)
    , MissingRollbackRecord (..)
    , UnreadableRollbackRecord (..)
    , embeddedBackend
    , embeddedRollbackPrism
    , embeddedTip
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( setup
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    , Prisms (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( RollbackPoint (..)
    , withSentinelPrism
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , RunTransaction (..)
    , queryMerkleRoot
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( WithSentinel (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , prisms
    , slotHash
    , withRocksDB
    , withRocksDBFamilies
    )
import Cardano.UTxOCSMT.Application.Run.Setup (openStore)
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )
import ChainFollower.Rollbacks.Store (RollbackResult (..))
import ChainFollower.Runner
    ( Phase (..)
    , processBlock
    , rollbackTo
    )
import Control.Exception (Exception, IOException, throwIO, try)
import Control.Lens (review)
import Control.Monad (replicateM_, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.IORef
    ( IORef
    , modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (sortOn)
import Data.Maybe (isJust)
import Database.KV.Database
    ( Database (..)
    , Pos (..)
    , QueryIterator (..)
    )
import Database.RocksDB (ColumnFamily, DB (..), deleteCF, putCF)
import Embed.Smoke
    ( AddressEntry (..)
    , AddressReads (..)
    , SmokeDatabase
    , SmokePhase
    , SmokeStore
    , SmokeTransaction
    , addressReads
    , assetContext
    , assetReads
    , smokeBackend
    , transactionRead
    , verifyAddressEntry
    , withSmokeDatabase
    , withSmokeDatabaseVia
    , withSmokeStore
    )
import Embed.Smoke.Fixture
import Embed.Smoke.Plain
    ( PlainPhase
    , PlainStore
    , plainBackend
    , withPlainStore
    )
import Embed.Smoke.Transactions
    ( transactionInversePrism
    , transactionsBackend
    )
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    , shouldContain
    , shouldNotBe
    , shouldSatisfy
    )

-- ---------------------------------------------------------------------
-- Driving the stores

-- | Blocks restored before the follower starts following.
restoringBlocks :: Int
restoringBlocks = 2

freshSmoke :: SmokeStore -> IO SmokePhase
freshSmoke store = InRestoration <$> start (smokeBackend store)

followSmoke
    :: SmokeStore -> [Block] -> SmokePhase -> IO SmokePhase
followSmoke store =
    feed (storeWrite store) EmbeddedRollbacks smokeBlock restoringBlocks

rollBackSmoke
    :: SmokeStore -> Int -> SmokePhase -> IO (RollbackResult, SmokePhase)
rollBackSmoke store n (InFollowing count following) = do
    (result, count') <-
        storeRollbackTo store following count (Value (point n))
    pure (result, InFollowing count' following)
rollBackSmoke _ _ (InRestoration _) = fail "rollBackSmoke: restoring"

freshPlain :: PlainStore -> IO PlainPhase
freshPlain store = InRestoration <$> start (plainBackend store)

followPlain
    :: PlainStore -> [Block] -> PlainPhase -> IO PlainPhase
followPlain store =
    feed (storeWrite store) EmbeddedRollbacks plainBlock restoringBlocks

-- | A store that followed the first @n@ blocks of the chain.
smokeAfter
    :: FilePath -> Int -> (SmokeStore -> SmokePhase -> IO a) -> IO a
smokeAfter path n act =
    withSmokeStore path $ \store -> do
        phase <- freshSmoke store >>= followSmoke store (take n chain)
        act store phase

-- | Both roots after the first @n@ blocks, through the service's backend.
serviceRoots :: FilePath -> Int -> IO (Maybe Hash, Maybe Hash)
serviceRoots path n =
    withRocksDB path $ \db -> do
        (runner@RunTransaction{transact}, kvOps) <-
            openStore nullTracer db
        setup nullTracer runner armageddonParams
        let Init{start = startService} =
                createBackend
                    nullTracer
                    nullTracer
                    kvOps
                    assetTreeOps
                    slotHash
        restoring <- startService
        _ <-
            feed
                transact
                Rollbacks
                serviceBlock
                restoringBlocks
                (take n chain)
                (InRestoration restoring)
        transact
            $ (,)
                <$> queryMerkleRoot (hashing context)
                <*> assetRootHash assetTreeOps

-- ---------------------------------------------------------------------
-- What the chain says should be there

expectedOutputs :: Int -> [Maybe LazyByteString]
expectedOutputs n =
    [ if number `elem` unspentAfter blocks
        then Just (outputBytes o)
        else Nothing
    | o <- outputsOf chain
    , let number = outputNumber o
    ]
  where
    blocks = take n chain

expectedTransactions :: Int -> [Maybe ByteString]
expectedTransactions n =
    [ if number `elem` created then Just (txBytes number) else Nothing
    | number <- [1 .. 9]
    ]
  where
    created = outputNumber <$> outputsOf (take n chain)

-- ---------------------------------------------------------------------
-- Reads of the snapshot test

type FirstRead = (Maybe (WithSentinel Point), [AddressEntry], Bool)

type SecondRead =
    ( AssetAnswer Point LazyByteString Hash
    , Bool
    , Maybe ByteString
    )

-- | The tip and an address query with its proof, verified.
firstRead :: SmokeTransaction FirstRead
firstRead = do
    tip <- embeddedTip
    AddressReads{addressEntries, addressRoot} <-
        addressReads (addressOf 1)
    let verified =
            not (null addressEntries)
                && all
                    (verifyAddressEntry (addressOf 1) addressRoot)
                    addressEntries
    pure (tip, addressEntries, verified)

-- | An asset query at the given point, verified, and a transaction lookup.
secondRead
    :: Maybe (WithSentinel Point) -> SmokeTransaction SecondRead
secondRead tip = do
    (answer, root) <- assetReads tip coinAsset
    transaction <- transactionRead (txId 9)
    pure
        ( answer
        , verifyAssetAnswer assetContext root (ByAsset coinAsset) answer
        , transaction
        )

-- ---------------------------------------------------------------------
-- A failure to inject

data Injected = Injected
    deriving stock (Show)

instance Exception Injected

{- | The backend of the embedder's column, failing in the transaction of
a block once the flag is raised. It fails after the UTxO and tree parts
of the same block have been written in that transaction.
-}
failing
    :: (Functor m, MonadIO t)
    => IORef Bool
    -> Init m t block inv meta
    -> Init m t block inv meta
failing armed Init{start} = Init{start = fmap goRestoring start}
  where
    goRestoring Restoring{restore, toFollowing} =
        Restoring
            { restore = fmap goRestoring . restore
            , toFollowing = fmap goFollowing toFollowing
            }
    goFollowing Following{follow, toRestoring, applyInverse} =
        Following
            { follow = \block -> do
                raised <- liftIO (readIORef armed)
                when raised $ liftIO (throwIO Injected)
                (inv, meta, next) <- follow block
                pure (inv, meta, goFollowing next)
            , toRestoring = fmap goRestoring toRestoring
            , applyInverse = applyInverse
            }

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
    describe "an embedded store with a column of the embedder's own" $ do
        it "holds the UTxO set, both trees and the transactions of a chain"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 6 $ \store _ -> do
                    observed <- observeSmoke store
                    observedOutputs observed `shouldBe` expectedOutputs 6
                    observedTransactions observed
                        `shouldBe` expectedTransactions 6
                    observedTip observed `shouldBe` Just (Value (point 6))
                    observedAddressRoot observed `shouldSatisfy` isJust
                    observedAssetRoot observed `shouldSatisfy` isJust

        it "rolls back the transactions, the UTxO set and both roots together"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                independent <-
                    smokeAfter (dir <> "/independent") 3 $ \store _ ->
                        observeSmoke store
                rolledBack <-
                    smokeAfter (dir <> "/rolled-back") 6 $ \store phase -> do
                        before <- observeSmoke store
                        (result, _) <- rollBackSmoke store 3 phase
                        result `shouldBe` RollbackSucceeded 3
                        after <- observeSmoke store
                        after `shouldNotBe` before
                        pure after
                -- the rolled-back transactions are gone, the others kept
                observedTransactions rolledBack
                    `shouldBe` expectedTransactions 3
                observedOutputs rolledBack `shouldBe` expectedOutputs 3
                -- and the store is what a run to block 3 gives
                rolledBack `shouldBe` independent

        it "keeps following after a rollback"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                straight <-
                    smokeAfter (dir <> "/straight") 6 $ \store _ ->
                        observeSmoke store
                again <-
                    smokeAfter (dir <> "/again") 6 $ \store phase -> do
                        (_, phase') <- rollBackSmoke store 3 phase
                        _ <- followSmoke store (drop 3 chain) phase'
                        observeSmoke store
                again `shouldBe` straight

        it
            "shows no part of a block that failed between the trees and the column"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> withSmokeStore dir $ \store -> do
                armed <- newIORef False
                let backend =
                        embeddedBackend
                            nullTracer
                            nullTracer
                            (storeKVOnlyOps store)
                            assetTreeOps
                            slotHash
                            (failing armed transactionsBackend)
                    feedWith =
                        feed (storeWrite store) EmbeddedRollbacks smokeBlock restoringBlocks
                phase <- InRestoration <$> start backend
                phase4 <- feedWith (take 4 chain) phase
                before <- observeSmoke store
                writeIORef armed True
                failure <- try (feedWith [chain !! 4] phase4)
                case failure of
                    Left Injected -> pure ()
                    Right _ -> fail "the injected failure did not happen"
                during <- observeSmoke store
                during `shouldBe` before
                -- the same block goes in once the failure is gone
                writeIORef armed False
                _ <- feedWith [chain !! 4] phase4
                retried <- observeSmoke store
                independent <-
                    smokeAfter (dir <> "/independent") 5 $ \s _ -> observeSmoke s
                retried `shouldBe` independent

        it "can tell a block that reached the trees but not the column"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 4 $ \store phase -> do
                    before <- observeSmoke store
                    let partial = (smokeBlock (chain !! 4)){embeddedPayload = []}
                    _ <-
                        processBlock
                            nullTracer
                            True
                            (storeWrite store)
                            EmbeddedRollbacks
                            1000
                            (Value (point 5))
                            partial
                            phase
                    observed <- observeSmoke store
                    observedOutputs observed
                        `shouldBe` expectedOutputs 5
                    observedTransactions observed
                        `shouldBe` observedTransactions before

        it
            "reads the address, the asset and the transactions from one snapshot"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 5 $ \store phase -> do
                    (baselineTip, baselineAddress, baselineVerified) <-
                        storeRead store firstRead
                    (baselineAnswer, baselineAssetVerified, baselineTransaction) <-
                        storeRead store (secondRead baselineTip)
                    phaseRef <- newIORef phase
                    let commitSuccessor = do
                            current <- readIORef phaseRef
                            next <- followSmoke store [chain !! 5] current
                            writeIORef phaseRef next
                    (tip, address, addressVerified, answer, assetVerified, transaction) <-
                        storeRead store $ do
                            (t, a, v) <- firstRead
                            liftIO commitSuccessor
                            (an, av, tx) <- secondRead t
                            pure (t, a, v, an, av, tx)
                    -- the successor block is committed
                    after <- storeRead store embeddedTip
                    after `shouldBe` Just (Value (point 6))
                    -- yet nothing the snapshot read changed
                    tip `shouldBe` Just (Value (point 5))
                    (tip, address, addressVerified)
                        `shouldBe` (baselineTip, baselineAddress, baselineVerified)
                    (answer, assetVerified, transaction)
                        `shouldBe` ( baselineAnswer
                                   , baselineAssetVerified
                                   , baselineTransaction
                                   )
                    -- the entries are the outputs at the address, no other
                    sortOn fst [(entryOutput e, entryBytes e) | e <- address]
                        `shouldBe` sortOn
                            fst
                            [ (outputKey n, outputBytes o)
                            | o <- outputsOf chain
                            , let n = outputNumber o
                            , outputAddress o == 1
                            , n `elem` unspentAfter (take 5 chain)
                            ]
                    -- and every answer is bound to the snapshot's point
                    answerTip answer `shouldBe` tip
                    (addressVerified, assetVerified) `shouldBe` (True, True)

        it "answers differently when the reads are separate transactions"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 5 $ \store phase -> do
                    (baselineTip, _, _) <- storeRead store firstRead
                    (baselineAnswer, _, baselineTransaction) <-
                        storeRead store (secondRead baselineTip)
                    (tip, _, _) <- storeRead store firstRead
                    _ <- followSmoke store [chain !! 5] phase
                    (answer, _, transaction) <-
                        storeRead store (secondRead tip)
                    -- the control: the answer carries the old point and
                    -- holds the new state
                    answerTip answer `shouldBe` baselineTip
                    answerHolders answer
                        `shouldNotBe` answerHolders baselineAnswer
                    (baselineTransaction, transaction)
                        `shouldBe` (Nothing, Just (txBytes 9))

        it "refuses a proof that is not for the queried address and output"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 5 $ \store _ -> do
                    (one, two, assetRoot) <- storeRead store $ do
                        a <- addressReads (addressOf 1)
                        b <- addressReads (addressOf 2)
                        r <- observeCommon
                        pure (a, b, observedAssetRoot r)
                    let root = addressRoot one
                        verify = verifyAddressEntry
                    case (addressEntries one, addressEntries two) of
                        (e : e' : _, f : _) -> do
                            -- the proof of the queried output is accepted
                            verify (addressOf 1) root e `shouldBe` True
                            verify (addressOf 2) (addressRoot two) f
                                `shouldBe` True
                            -- the proof of an output at the other address
                            verify (addressOf 1) root e{entryProof = entryProof f}
                                `shouldBe` False
                            -- and that output, proof included, under this address
                            verify (addressOf 1) root f `shouldBe` False
                            -- the proof of another output at the same address
                            verify (addressOf 1) root e{entryProof = entryProof e'}
                                `shouldBe` False
                            -- bytes that are not the proved value
                            verify (addressOf 1) root e{entryBytes = entryBytes e'}
                                `shouldBe` False
                            -- a reference that is not the proved key
                            verify
                                (addressOf 1)
                                root
                                e{entryOutput = entryOutput e'}
                                `shouldBe` False
                            -- a root that is not the snapshot's
                            verify (addressOf 1) assetRoot e `shouldBe` False
                            verify (addressOf 1) Nothing e `shouldBe` False
                            -- no proof at all
                            verify (addressOf 1) root e{entryProof = Nothing}
                                `shouldBe` False
                        _ -> fail "expected outputs at both addresses"

        it "refuses to roll back through a record it cannot read"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    before <- observeSmokeState store
                    corruptRecord db 4
                    failure <- try (rollBackSmoke store 3 phase)
                    case failure of
                        Left (UnreadableRollbackRecord _) -> pure ()
                        Right (result, _) ->
                            fail
                                $ "the rollback reported "
                                    <> show result
                                    <> " through a record it cannot read"
                    -- nothing of the rollback was written
                    observeSmokeState store >>= (`shouldBe` before)

        it
            "refuses to roll back when a record between the target and the tip is missing"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    before <- observeSmokeState store
                    removeRecord db 4
                    result <- try (rollBackSmoke store 3 phase)
                    -- undoing blocks 6 and 5 and stopping would leave a state
                    -- that matches no chain point
                    case result of
                        Left MissingRollbackRecord -> pure ()
                        Right (r, _) -> fail ("reported " <> show r)
                    observeSmokeState store >>= (`shouldBe` before)

        it "refuses to hide a lost record behind the next block"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store (take 5 chain)
                    removeRecord db 5
                    before <- observeSmokeState store
                    -- the follower goes on with block 6: it is refused
                    followed <- try (followSmoke store [chain !! 5] phase)
                    case followed of
                        Left HeadMismatch -> pure ()
                        Right _ -> fail "block 6 was followed"
                    observeSmokeState store >>= (`shouldBe` before)
                    -- and so is going back to 4
                    result <- try (rollBackSmoke store 4 phase)
                    case result of
                        Left HeadMismatch -> pure ()
                        Right (r, _) -> fail ("reported " <> show r)
                    observeSmokeState store >>= (`shouldBe` before)

        it "refuses to roll back when the newest record is lost"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    removeRecord db 6
                    before <- observeSmokeState store
                    result <- try (rollBackSmoke store 4 phase)
                    case result of
                        Left HeadMismatch -> pure ()
                        Right (r, _) -> fail ("reported " <> show r)
                    observeSmokeState store >>= (`shouldBe` before)

        it "refuses to roll back past a block the follower skipped"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeStore dir $ \store -> do
                    -- block 6 names block 5 as its parent; block 5 is never
                    -- followed
                    phase <-
                        freshSmoke store
                            >>= followSmoke store (take 4 chain <> [chain !! 5])
                    before <- observeSmokeState store
                    result <- try (rollBackSmoke store 3 phase)
                    case result of
                        Left MissingRollbackRecord -> pure ()
                        Right (r, _) -> fail ("reported " <> show r)
                    observeSmokeState store >>= (`shouldBe` before)

        it "follows no further after the chain follower's own rollback"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 5 $ \store phase -> do
                    -- it removes records and leaves the head where it was
                    case phase of
                        InFollowing count following -> do
                            (result, _) <-
                                storeWrite store
                                    $ rollbackTo
                                        EmbeddedRollbacks
                                        following
                                        count
                                        (Value (point 4))
                            result `shouldBe` RollbackSucceeded 1
                        InRestoration _ -> fail "restoring"
                    before <- observeSmokeState store
                    followed <- try (followSmoke store [chain !! 4] phase)
                    case followed of
                        Left HeadMismatch -> pure ()
                        Right _ -> fail "the block was followed"
                    observeSmokeState store >>= (`shouldBe` before)

        it "follows only one block in a transaction"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 4 $ \store phase -> do
                    before <- observeSmokeState store
                    case phase of
                        InFollowing _ following -> do
                            twice <- try $ storeWrite store $ do
                                (_, _, next) <-
                                    follow following (smokeBlock (chain !! 4))
                                (_, _, _) <-
                                    follow next (smokeBlock (chain !! 5))
                                pure ()
                            case twice of
                                Left HeadMismatch -> pure ()
                                Right () -> fail "two blocks were followed"
                        InRestoration _ -> fail "restoring"
                    observeSmokeState store >>= (`shouldBe` before)

        it "does not open a store that has no head column"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                -- the families of an earlier revision
                withRocksDBFamilies
                    dir
                    ["transactions", "embedded-rollbacks"]
                    (const (pure ()))
                opened <- try (withSmokeStore dir (const (pure ())))
                case opened of
                    Left (e :: IOException) ->
                        show e
                            `shouldContain` "Column family not found: embedded-head"
                    Right () -> fail "the store opened"

        it "answers that a target older than every record cannot be reached"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 6 $ \store phase -> do
                    before <- observeSmokeState store
                    -- block 2 was restored: no record holds it, and the
                    -- oldest record names one that the transition removed
                    (result, _) <- rollBackSmoke store 2 phase
                    result `shouldBe` RollbackImpossible
                    observeSmokeState store >>= (`shouldBe` before)

        it "answers that a target whose record is missing cannot be reached"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    before <- observeSmokeState store
                    removeRecord db 4
                    (result, _) <- rollBackSmoke store 4 phase
                    result `shouldBe` RollbackImpossible
                    observeSmokeState store >>= (`shouldBe` before)

        it "refuses to roll back over a record with nothing to undo its block"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                withSmokeDatabase dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    before <- observeSmokeState store
                    emptyRecord db 4
                    result <- try (rollBackSmoke store 3 phase)
                    case result of
                        Left MissingRollbackRecord -> pure ()
                        Right (r, _) -> fail ("reported " <> show r)
                    observeSmokeState store >>= (`shouldBe` before)

        it "rolls back when only a record before the target is unreadable"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                independent <-
                    smokeAfter (dir <> "/independent") 4 $ \store _ ->
                        observeSmokeState store
                withSmokeDatabase (dir <> "/corrupted") $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    -- never read by this rollback: it stops at the target
                    corruptRecord db 3
                    (result, _) <- rollBackSmoke store 4 phase
                    result `shouldBe` RollbackSucceeded 2
                    observeSmokeState store >>= (`shouldBe` independent)

        it
            "leaves no iterator behind when it refuses a rollback, however often"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                opened <- newIORef (0 :: Int)
                closed <- newIORef (0 :: Int)
                let live = (-) <$> readIORef opened <*> readIORef closed
                withSmokeDatabaseVia (counting opened closed) dir $ \db store -> do
                    phase <- freshSmoke store >>= followSmoke store chain
                    -- ordinary use leaves none
                    live >>= (`shouldBe` 0)
                    before <- observeSmokeState store
                    corruptRecord db 4
                    replicateM_ 50 $ do
                        failure <- try (rollBackSmoke store 3 phase)
                        case failure of
                            Left (UnreadableRollbackRecord _) -> pure ()
                            Right _ -> fail "a refused rollback succeeded"
                    live >>= (`shouldBe` 0)
                    -- and writes nothing
                    observeSmokeState store >>= (`shouldBe` before)
                    -- the control: through the chain follower's own rollback
                    -- the refusal happens inside the cursor, which then
                    -- never releases its iterator
                    case phase of
                        InFollowing count following ->
                            replicateM_ 3 $ do
                                failure <-
                                    try
                                        $ storeWrite store
                                        $ rollbackTo
                                            EmbeddedRollbacks
                                            following
                                            count
                                            (Value (point 3))
                                case failure of
                                    Left (UnreadableRollbackRecord _) -> pure ()
                                    Right _ -> fail "the control did not refuse"
                        InRestoration _ -> fail "restoring"
                    live >>= (`shouldBe` 3)

        it "keeps the store usable after a failing reader"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir ->
                smokeAfter dir 5 $ \store phase -> do
                    failure <- try (storeRead store (liftIO (throwIO Injected)))
                    case failure of
                        Left Injected -> pure ()
                        Right () -> fail "the reader did not fail"
                    _ <- followSmoke store [chain !! 5] phase
                    observed <- observeSmoke store
                    observedTip observed `shouldBe` Just (Value (point 6))

        it "has the roots of the service's own backend"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                composed <-
                    smokeAfter (dir <> "/composed") 6 $ \store _ ->
                        observeSmoke store
                service <- serviceRoots (dir <> "/service") 6
                (observedAddressRoot composed, observedAssetRoot composed)
                    `shouldBe` service
                service `shouldSatisfy` \(a, b) -> isJust a && isJust b

        it "keeps its state across a reopen"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                first <- smokeAfter dir 6 $ \store _ -> observeSmoke store
                second <- withSmokeStore dir observeSmoke
                second `shouldBe` first

    describe "an embedded store with no column of the embedder's own" $ do
        it "follows, answers and rolls back with the trees alone"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                independent <-
                    withPlainStore (dir <> "/independent") $ \store -> do
                        _ <- freshPlain store >>= followPlain store (take 3 chain)
                        storeRead store observeCommon
                rolledBack <-
                    withPlainStore (dir <> "/rolled-back") $ \store -> do
                        phase <- freshPlain store >>= followPlain store chain
                        case phase of
                            InFollowing count following -> do
                                (result, _) <-
                                    storeRollbackTo
                                        store
                                        following
                                        count
                                        (Value (point 3))
                                result `shouldBe` RollbackSucceeded 3
                            InRestoration _ -> fail "restoring"
                        storeRead store observeCommon
                rolledBack `shouldBe` independent
                observedOutputs rolledBack `shouldBe` expectedOutputs 3
        it "has the roots of the service's own backend"
            $ withSystemTempDirectory "embed-smoke"
            $ \dir -> do
                plain <-
                    withPlainStore (dir <> "/plain") $ \store -> do
                        _ <- freshPlain store >>= followPlain store chain
                        storeRead store observeCommon
                service <- serviceRoots (dir <> "/service") 6
                (observedAddressRoot plain, observedAssetRoot plain)
                    `shouldBe` service

-- | The column family of the rollback records: the one before the head's.
rollbackFamily :: DB -> ColumnFamily
rollbackFamily db = columnFamilies db !! (length (columnFamilies db) - 2)

{- | Overwrite the stored rollback record of block @n@ with bytes that are
not a record.
-}
corruptRecord :: DB -> Int -> IO ()
corruptRecord db n =
    putCF
        db
        (rollbackFamily db)
        (review (withSentinelPrism (slotP prisms)) (Value (point n)))
        "not a record"

{- | A database that counts the iterators opened and the iterators released,
also in the snapshots it hands out.
-}
counting :: IORef Int -> IORef Int -> SmokeDatabase -> SmokeDatabase
counting opened closed database@Database{newIterator, withSnapshot} =
    database
        { newIterator = \family -> do
            iterator <- newIterator family
            modifyIORef' opened (+ 1)
            pure
                iterator
                    { step = \position -> do
                        case position of
                            PosDestroy -> modifyIORef' closed (+ 1)
                            _ -> pure ()
                        step iterator position
                    }
        , withSnapshot = \act ->
            withSnapshot (act . counting opened closed)
        }

-- | Remove the stored rollback record of block @n@.
removeRecord :: DB -> Int -> IO ()
removeRecord db n =
    deleteCF
        db
        (rollbackFamily db)
        (review (withSentinelPrism (slotP prisms)) (Value (point n)))

{- | Replace the stored rollback record of block @n@ with a readable record
of the same block that holds no inverse.
-}
emptyRecord :: DB -> Int -> IO ()
emptyRecord db n =
    putCF
        db
        (rollbackFamily db)
        (review (withSentinelPrism (slotP prisms)) (Value (point n)))
        ( review
            recordPrism
            (RollbackPoint [] (Just (slotHash (point n), Nothing)))
        )
  where
    recordPrism =
        embeddedRollbackPrism
            (hashP prisms)
            (keyP prisms)
            (valueP prisms)
            transactionInversePrism
