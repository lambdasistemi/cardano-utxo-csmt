{- | A store written before the asset tree existed is refused.

The legacy stores here are built the way the previous release wrote
them (no asset tree, no marker) and are then opened through the
production startup path: 'openStore' and 'setupDB'.
-}
module Cardano.UTxOCSMT.Application.Database.LegacyStoreSpec
    ( spec
    )
where

import Cardano.UTxOCSMT.Application.Database.Backend
    ( createBackend
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( setup
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    , ConfigKey (..)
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
    ( checkAssetIndex
    , openStore
    , setupDB
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend qualified as Backend
import Codec.Serialise (deserialise, serialise)
import Control.Exception
    ( Exception
    , SomeException
    , displayException
    , throwIO
    , try
    )
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Tracer (nullTracer)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64)
import Database.KV.Cursor (firstEntry)
import Database.KV.Database ()
import Database.KV.RocksDB ()
import Database.KV.Transaction (delete, iterating, query)
import Database.RocksDB
    ( Config (..)
    , DB
    , withDBCF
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
    , shouldSatisfy
    )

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

-- | The column families of the release before the asset tree.
baseFamilies :: [(String, Config)]
baseFamilies =
    [ (name, rocksConfig)
    | name <-
        ["kv", "csmt", "config", "journal", "metrics", "rollbacks"]
    ]

-- | A few outputs of the golden set, as the old release stored them.
someUtxos :: IO [(BL.ByteString, BL.ByteString)]
someUtxos =
    take 5
        . deserialise
        <$> BL.readFile "test/assets/golden-utxos.cbor"

-- | Shelley genesis of the devnet used by the end-to-end tests.
genesisPath :: FilePath
genesisPath = "e2e-test/genesis/shelley-genesis.json"

{- | Write a UTxO set and its base checkpoint the way the previous
release did: no marker, no asset tree.
-}
writeBase :: DB -> IO ()
writeBase db = do
    utxos <- someUtxos
    runner@RunTransaction{transact} <-
        newRunRocksDBTransaction db prisms
    setup nullTracer runner armageddonParams
    let CSMTContext{fromKV, hashing} = context
        CSMTOps{csmtInsert} = mkCSMTOps fromKV hashing
    transact $ do
        mapM_ (uncurry csmtInsert) utxos
        putBaseCheckpoint decodePoint encodePoint originPoint
  where
    originPoint :: Point
    originPoint = Network.Point Origin

{- | Open through the production startup path: crash recovery, then the
setup the application runs before it follows the chain.
-}
openProduction :: FilePath -> IO ()
openProduction dir =
    withRocksDB dir $ \db -> do
        (runner, _) <- openStore nullTracer db
        let CSMTContext{fromKV, hashing} = context
        _ <-
            setupDB
                nullTracer
                genesisPath
                Nothing
                armageddonParams
                (mkCSMTOps fromKV hashing)
                runner
        pure ()

-- | What an error must say: that the store has to be re-synced.
namesResync :: Either SomeException () -> Bool
namesResync (Left e) = "re-sync" `isInfixOf` displayException e
namesResync (Right ()) = False

hasMarker :: FilePath -> IO Bool
hasMarker dir =
    withRocksDB dir $ \db -> do
        RunTransaction{transact} <- newRunRocksDBTransaction db prisms
        isJust <$> transact (query ConfigCol AssetIndexKey)

data Abort = Abort
    deriving stock (Eq, Show)

instance Exception Abort

{- | Run the application's setup with a runner that raises 'Abort' once the
n-th transaction has committed (never, for 'Nothing'); the counter
reports how many transactions were committed.
-}
setupStopping :: IORef Int -> Maybe Int -> FilePath -> IO ()
setupStopping counter limit dir =
    withRocksDB dir $ \db -> do
        (RunTransaction{transact}, _) <- openStore nullTracer db
        let CSMTContext{fromKV, hashing} = context
            stopping =
                RunTransaction
                    { transact = \tx -> do
                        r <- transact tx
                        n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
                        when (Just n == limit) $ throwIO Abort
                        pure r
                    }
        _ <-
            setupDB
                nullTracer
                genesisPath
                Nothing
                armageddonParams
                (mkCSMTOps fromKV hashing)
                stopping
        pure ()

-- | Whether the store holds UTxOs, and whether it carries the marker.
storeState :: FilePath -> IO (Bool, Bool)
storeState dir =
    withRocksDB dir $ \db -> do
        RunTransaction{transact} <- newRunRocksDBTransaction db prisms
        transact $ do
            utxos <- iterating KVCol firstEntry
            marker <- query ConfigCol AssetIndexKey
            pure (isJust utxos, isJust marker)

spec :: Spec
spec = describe "LegacyStore" $ do
    it "is refused when written with the base column families"
        $ withSystemTempDirectory "legacy-base"
        $ \dir -> do
            withDBCF dir rocksConfig baseFamilies writeBase
            r <- try (openProduction dir)
            r `shouldSatisfy` namesResync

    it "is refused when it has the asset family but no marker"
        $ withSystemTempDirectory "legacy-unmarked"
        $ \dir -> do
            withRocksDB dir writeBase
            r <- try (openProduction dir)
            r `shouldSatisfy` namesResync

    it "opens when fresh and is marked with its first UTxO"
        $ withSystemTempDirectory "legacy-fresh"
        $ \dir -> do
            r <- try (openProduction dir)
            case r of
                Left (e :: SomeException) ->
                    expectationFailure
                        ("a fresh store was refused: " <> displayException e)
                Right () -> pure ()
            hasMarker dir >>= (`shouldBe` True)
            r2 <- try (openProduction dir)
            case r2 of
                Left (e :: SomeException) ->
                    expectationFailure
                        ("a marked store was refused: " <> displayException e)
                Right () -> pure ()

    it "is not marked by being opened while it holds no UTxO"
        $ withSystemTempDirectory "legacy-early"
        $ \dir -> do
            withRocksDB dir $ \db -> do
                (runner, _) <- openStore nullTracer db
                checkAssetIndex runner
            hasMarker dir >>= (`shouldBe` False)

    it "is refused when base-style writes follow an empty open"
        $ withSystemTempDirectory "legacy-early-writes"
        $ \dir -> do
            withRocksDB dir $ \db -> do
                (runner, _) <- openStore nullTracer db
                checkAssetIndex runner
            withRocksDB dir writeBase
            r <- try (openProduction dir)
            r `shouldSatisfy` namesResync

    it "is marked in the transaction of its first UTxO, not before"
        $ withSystemTempDirectory "legacy-atomic"
        $ \dir -> do
            withRocksDB dir $ \db -> do
                (RunTransaction{transact}, kvOps) <-
                    openStore nullTracer db
                restoring <-
                    Backend.start
                        $ createBackend
                            nullTracer
                            nullTracer
                            kvOps
                            assetTreeOps
                            slotHash
                utxos <- someUtxos
                let block = [Insert k v | (k, v) <- utxos]
                    firstBlock =
                        Backend.restore
                            restoring
                            (fresh, block)
                -- the transaction that writes the first UTxO aborts
                r <- try $ transact $ do
                    _ <- firstBlock
                    liftIO $ throwIO Abort
                (r :: Either Abort ()) `shouldBe` Left Abort
                markedAfterAbort <-
                    transact (isJust <$> query ConfigCol AssetIndexKey)
                markedAfterAbort `shouldBe` False
                -- the same transaction, committed, writes both
                _ <- transact firstBlock
                marked <-
                    transact (isJust <$> query ConfigCol AssetIndexKey)
                marked `shouldBe` True
                pure ()

    it "is never left refusable by a setup stopped after any commit"
        $ withSystemTempDirectory "legacy-interrupted"
        $ \root -> do
            -- how many transactions a complete setup commits
            total <- do
                counter <- newIORef 0
                setupStopping counter Nothing (root <> "/complete")
                readIORef counter
            total `shouldSatisfy` (> 1)
            forM_ [1 .. total] $ \n -> do
                let dir = root <> "/stopped-" <> show n
                counter <- newIORef 0
                r <- try (setupStopping counter (Just n) dir)
                (r :: Either Abort ()) `shouldBe` Left Abort
                -- whatever was committed, the UTxOs and the marker are
                -- both there or both absent
                (hasUtxos, marked) <- storeState dir
                (hasUtxos, marked) `shouldSatisfy` uncurry (==)
                -- and the application starts on it and finishes seeding
                restart <- try (openProduction dir)
                case restart of
                    Left (e :: SomeException) ->
                        expectationFailure
                            ( "the store stopped after commit "
                                <> show n
                                <> " was refused: "
                                <> displayException e
                            )
                    Right () -> pure ()
                storeState dir >>= (`shouldBe` (True, True))

    it "is refused again when the marker is gone"
        $ withSystemTempDirectory "legacy-unmarked-again"
        $ \dir -> do
            openProduction dir
            withRocksDB dir $ \db -> do
                writeBase db
                RunTransaction{transact} <-
                    newRunRocksDBTransaction db prisms
                transact $ delete ConfigCol AssetIndexKey
            r <- try (openProduction dir)
            r `shouldSatisfy` namesResync
  where
    fresh :: Point
    fresh =
        fromMaybe (error "point")
            $ decodePoint
            $ BL.toStrict
            $ serialise
                (1 :: Word, 1 :: Word64, BS.replicate 32 1)
