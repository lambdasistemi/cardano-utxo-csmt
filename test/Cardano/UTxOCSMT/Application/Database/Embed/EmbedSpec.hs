{- | The rollback record of an embedded block: what is stored is what is
read back, for the restoration sentinel and for blocks that carry
several operations and an inverse of the caller.
-}
module Cardano.UTxOCSMT.Application.Database.Embed.EmbedSpec
    ( spec
    )
where

import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedInverse (..)
    , embeddedFamilies
    , embeddedRollbackPrism
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( RollbackPoint (..)
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    )
import Control.Lens (Prism', preview, prism', review)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck
    ( Gen
    , choose
    , forAll
    , oneof
    , property
    , vectorOf
    , (===)
    )
import Text.Read (readMaybe)

bytes :: Prism' ByteString ByteString
bytes = prism' id Just

callerInverse :: Prism' ByteString [Int]
callerInverse = prism' (BS8.pack . show) (readMaybe . BS8.unpack)

type Inverse =
    EmbeddedInverse ByteString ByteString ByteString [Int]

type Record =
    RollbackPoint Inverse (ByteString, Maybe ByteString)

recordPrism :: Prism' ByteString Record
recordPrism = embeddedRollbackPrism bytes bytes bytes callerInverse

roundTrip :: Record -> Maybe Record
roundTrip = preview recordPrism . review recordPrism

spec :: Spec
spec = do
    completenessSpec
    describe "embedded rollback record" $ do
        it "round-trips a restoration point without inverses" $ do
            let point =
                    RollbackPoint
                        { rpInverses = []
                        , rpMeta = Just ("hash", Nothing)
                        }
            roundTrip point `shouldBe` Just point
        it "round-trips a block with several operations and a caller inverse" $ do
            let point =
                    RollbackPoint
                        { rpInverses =
                            [ EmbeddedInverse
                                "parent"
                                [ Insert "a" "1"
                                , Delete "b"
                                , Insert "c" "3"
                                ]
                                [7, 8, 9]
                            ]
                        , rpMeta = Just ("hash", Just "root")
                        }
            roundTrip point `shouldBe` Just point
        it "round-trips an empty block" $ do
            let point =
                    RollbackPoint
                        { rpInverses = [EmbeddedInverse "" [] []]
                        , rpMeta = Just ("hash", Just "root")
                        }
            roundTrip point `shouldBe` Just point
        it "refuses bytes that are not a record"
            $ preview recordPrism "not a record"
            `shouldBe` Nothing
        it "names the caller's families, then the rollbacks"
            $ embeddedFamilies ["transactions", "bands"]
            `shouldBe` [ "transactions"
                       , "bands"
                       , "embedded-rollbacks"
                       , "embedded-head"
                       ]
        it "names only the rollbacks for a store without caller columns"
            $ embeddedFamilies []
            `shouldBe` ["embedded-rollbacks", "embedded-head"]

genBytes :: Gen ByteString
genBytes = BS.pack <$> (choose (0, 3) >>= flip vectorOf (choose (0, 255)))

genOperation :: Gen (Operation ByteString ByteString)
genOperation =
    oneof [Insert <$> genBytes <*> genBytes, Delete <$> genBytes]

{- | Records with every combination of part counts: none to three
inverses, each naming a parent, with none to
three operations and a caller inverse of none to three elements, with and
without metadata.
-}
genRecord :: Gen Record
genRecord = do
    count <- choose (0, 3)
    inverses <-
        vectorOf count
            $ EmbeddedInverse
                <$> genBytes
                <*> (choose (0, 3) >>= flip vectorOf genOperation)
                <*> (choose (0, 3) >>= flip vectorOf (choose (0, 9)))
    meta <-
        oneof
            [ pure Nothing
            , Just
                <$> ((,) <$> genBytes <*> oneof [pure Nothing, Just <$> genBytes])
            ]
    pure RollbackPoint{rpInverses = inverses, rpMeta = meta}

{- | Everything the decoder may answer for these bytes is either a
rejection or a record that encodes back to exactly these bytes.
-}
decodesOnlyWhatItEncodes :: ByteString -> Bool
decodesOnlyWhatItEncodes encoded =
    case preview recordPrism encoded of
        Nothing -> True
        Just record -> review recordPrism record == encoded

completenessSpec :: Spec
completenessSpec =
    describe "embedded rollback record, as a class" $ do
        it "round-trips every combination of part counts"
            $ property
            $ forAll genRecord
            $ \record -> roundTrip record === Just record
        it "refuses every proper prefix of an encoding"
            $ property
            $ forAll genRecord
            $ \record ->
                let encoded = review recordPrism record
                in  [ n
                    | n <- [0 .. BS.length encoded - 1]
                    , Just _ <- [preview recordPrism (BS.take n encoded)]
                    ]
                        === []
        it "refuses an encoding followed by anything"
            $ property
            $ forAll genRecord
            $ \record ->
                forAll (choose (0, 255)) $ \byte ->
                    preview
                        recordPrism
                        (review recordPrism record <> BS.singleton byte)
                        === Nothing
        it "never reads altered bytes as a record that lost a part"
            $ property
            $ forAll genRecord
            $ \record ->
                let encoded = review recordPrism record
                in  and
                        [ decodesOnlyWhatItEncodes
                            ( BS.take i encoded
                                <> BS.singleton b
                                <> BS.drop (i + 1) encoded
                            )
                        | i <- [0 .. BS.length encoded - 1]
                        , b <- [0 .. 255]
                        ]
        it
            "does not read a record with operations and no caller part as empty"
            $ do
                -- one inverse with an operation; its entry count cut to zero
                let record =
                        RollbackPoint
                            { rpInverses =
                                [ EmbeddedInverse
                                    "p"
                                    [Insert "k" "v"]
                                    [1]
                                ]
                            , rpMeta = Just ("h", Nothing)
                            }
                    encoded = review recordPrism record
                    cut =
                        BS.map
                            (\b -> if b == 0x81 then 0x80 else b)
                            encoded
                preview recordPrism cut `shouldBe` Nothing
