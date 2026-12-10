module Luwu.Ai.JsonRepairSpec (spec) where

import Data.Aeson (Value (..), decodeStrictText)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.JsonRepair
import Test.Hspec

-- | 从 JSON 文本读取一个值；测试里的文本都是合法的 JSON。
json :: Text -> Value
json text = fromJust (decodeStrictText text)

-- | 解析结果里的参数对象包回值，便于比较。
parsed :: Maybe Text -> (Value, Maybe Text)
parsed text = let (arguments, argumentsError) = parseToolCallArguments text in (Object arguments, argumentsError)

spec :: Spec
spec = do
  describe "repairJson" $ do
    it "把字符串里的原始控制字符转义" $
      repairJson "{\"a\":\"x\ty\"}" `shouldBe` "{\"a\":\"x\\ty\"}"

    it "把非法转义前的反斜杠加倍，字符串之外的原样保留" $
      repairJson "{\"a\":1,\"b\":\"c:\\d\"}" `shouldBe` "{\"a\":1,\"b\":\"c:\\\\d\"}"

    it "保留合法的转义" $
      repairJson "{\"a\":\"caf\\u00e9 \\n\\\"\"}" `shouldBe` "{\"a\":\"caf\\u00e9 \\n\\\"\"}"

  describe "parseToolCallArguments" $ do
    it "解析完整的 JSON，并修复非法的转义" $
      parsed (Just "{\"kind\":\"seek\",\"note\":\"\\url\"}")
        `shouldBe` (json "{\"kind\":\"seek\",\"note\":\"\\\\url\"}", Nothing)

    it "解码合法的 \\u 转义" $
      parsed (Just "{\"text\":\"caf\\u00e9 \\url\"}")
        `shouldBe` (json "{\"text\":\"caf\\u00e9 \\\\url\"}", Nothing)

    it "空文本、纯空白与 Nothing 都得到空对象" $ do
      parsed (Just "") `shouldBe` (json "{}", Nothing)
      parsed (Just " \t\n") `shouldBe` (json "{}", Nothing)
      parsed Nothing `shouldBe` (json "{}", Nothing)

    it "残缺的 JSON 不保留合法的前缀" $ do
      let raw = "{\"action\":\"apply\",\"actions\":[{\"kind\":\"seek\",\"time\":.5}]}"
          (arguments, argumentsError) = parsed (Just raw)
      arguments `shouldBe` json "{}"
      argumentsError `shouldSatisfy` maybe False (\message -> "\n\nReceived arguments:\n" `T.isInfixOf` message)

    it "被截断的 JSON 不被补全" $ do
      let raw = "{\"kind\":\"seek\",\"clipId\":\"clip-fl"
          (arguments, argumentsError) = parsed (Just raw)
      arguments `shouldBe` json "{}"
      argumentsError `shouldSatisfy` maybe False (\message -> raw `T.isSuffixOf` message)

    it "不是对象的 JSON 被拒绝" $
      parsed (Just "[1,2]")
        `shouldBe` (json "{}", Just "Tool arguments must be a JSON object\n\nReceived arguments:\n[1,2]")
