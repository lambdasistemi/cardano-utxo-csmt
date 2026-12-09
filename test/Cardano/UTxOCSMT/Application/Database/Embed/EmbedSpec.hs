{- | The rollback record of an embedded block: what is stored is what is
read back, for the restoration sentinel and for blocks that carry
several operations and an inverse of the caller.
-}
module Cardano.UTxOCSMT.Application.Database.Embed.EmbedSpec
    ( spec
    )
where

import Cardano.UTxOCSMT.Application.Database.Embed
    ( embeddedFamilies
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
import Data.ByteString.Char8 qualified as BS8
import Test.Hspec (Spec, describe, it, shouldBe)
import Text.Read (readMaybe)

bytes :: Prism' ByteString ByteString
bytes = prism' id Just

callerInverse :: Prism' ByteString [Int]
callerInverse = prism' (BS8.pack . show) (readMaybe . BS8.unpack)

recordPrism
    :: Prism'
        ByteString
        ( RollbackPoint
            ([Operation ByteString ByteString], [Int])
            (ByteString, Maybe ByteString)
        )
recordPrism = embeddedRollbackPrism bytes bytes bytes callerInverse

roundTrip
    :: RollbackPoint
        ([Operation ByteString ByteString], [Int])
        (ByteString, Maybe ByteString)
    -> Maybe
        ( RollbackPoint
            ([Operation ByteString ByteString], [Int])
            (ByteString, Maybe ByteString)
        )
roundTrip = preview recordPrism . review recordPrism

spec :: Spec
spec = describe "embedded rollback record" $ do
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
                        [
                            (
                                [ Insert "a" "1"
                                , Delete "b"
                                , Insert "c" "3"
                                ]
                            , [7, 8, 9]
                            )
                        ]
                    , rpMeta = Just ("hash", Just "root")
                    }
        roundTrip point `shouldBe` Just point
    it "round-trips an empty block" $ do
        let point =
                RollbackPoint
                    { rpInverses = [([], [])]
                    , rpMeta = Just ("hash", Just "root")
                    }
        roundTrip point `shouldBe` Just point
    it "refuses bytes that are not a record"
        $ preview recordPrism "not a record"
        `shouldBe` Nothing
    it "names the caller's families, then the rollbacks"
        $ embeddedFamilies ["transactions", "bands"]
        `shouldBe` ["transactions", "bands", "embedded-rollbacks"]
    it "names only the rollbacks for a store without caller columns"
        $ embeddedFamilies []
        `shouldBe` ["embedded-rollbacks"]
