module ResourceSpec where

import Test.Hspec

import Program.Mighty.Resource

spec :: Spec
spec = describe "lookupGroupID" $ do
    it "finds root even if the group is called wheel" $
        lookupGroupID "root" `shouldReturn` 0
    it "fails for an unknown group" $
        lookupGroupID "no-such-group-for-mighty" `shouldThrow` anyIOException
