module Tox.AV.MSISpec (spec) where

import qualified Data.ByteString as BS
import           Test.Hspec
import           Test.QuickCheck (Gen, arbitrary, arbitraryBoundedEnum, forAll,
                                  liftArbitrary)

import           Tox.AV.MSI

genMessage :: Gen Message
genMessage = Message
  <$> arbitraryBoundedEnum
  <*> liftArbitrary arbitraryBoundedEnum
  <*> liftArbitrary (Capabilities <$> arbitrary)

caps :: Capabilities
caps = sendAudio <> receiveAudio <> receiveVideo

spec :: Spec
spec = do
  it "encodes messages in the toxcore wire format" $ do
    encode (Message Init Nothing (Just caps)) `shouldBe` BS.pack [1, 1, 0, 3, 1, 0x34, 0]
    encode (Message Push Nothing (Just caps)) `shouldBe` BS.pack [1, 1, 1, 3, 1, 0x34, 0]
    encode (Message Pop Nothing Nothing) `shouldBe` BS.pack [1, 1, 2, 0]
    encode (Message Pop (Just Handle) Nothing) `shouldBe` BS.pack [1, 1, 2, 2, 1, 6, 0]

  it "round-trips encoded messages" $ forAll genMessage $ \message ->
    decode (encode message) `shouldBe` Just message

  it "keeps the last value for duplicate headers" $
    decode (BS.pack [1, 1, 0, 1, 1, 2, 0]) `shouldBe` Just (Message Pop Nothing Nothing)

  it "ignores trailing bytes after an early end byte" $
    decode (BS.pack [1, 1, 2, 0, 9, 9, 0]) `shouldBe` Just (Message Pop Nothing Nothing)

  it "rejects invalid messages" $
    mapM_ ((`shouldBe` Nothing) . decode . BS.pack)
      [ []
      , [1, 1, 2]          -- missing end byte
      , [3, 1, 0x34, 0]    -- missing request
      , [1, 2, 2, 0]       -- size other than 1
      , [4, 1, 0, 1, 1, 2, 0] -- unknown header
      , [1, 1, 3, 0]       -- unknown request
      , [1, 1, 2, 2, 1, 8, 0] -- unknown error
      , [1, 1, 2, 3, 1, 0] -- truncated header
      ]
