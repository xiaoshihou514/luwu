module Luwu.Schema.DummySpec (spec) where

import Test.Hspec

spec :: Spec
spec = it "骨架可以构建" $ do
  2 * 2 `shouldBe` (4 :: Int)
