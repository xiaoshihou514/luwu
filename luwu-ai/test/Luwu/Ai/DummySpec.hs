module Luwu.Ai.DummySpec (spec) where

import Test.Hspec

spec :: Spec
spec = it "骨架可以构建" $ do
  1 + 1 `shouldBe` (2 :: Int)
