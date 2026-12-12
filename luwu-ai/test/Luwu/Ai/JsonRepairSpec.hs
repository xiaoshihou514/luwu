module Luwu.Ai.JsonRepairSpec (spec) where

import Data.Aeson (Value (..), decodeStrictText, eitherDecodeStrictText)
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
      case eitherDecodeStrictText raw :: Either String Value of
        Left reason -> argumentsError `shouldBe` Just ("无法解析为 JSON：" <> T.pack reason <> "\n\n参数原文预览：\n" <> raw)
        Right _ -> expectationFailure "测试参数应当不是合法的 JSON"

    it "被截断的 JSON 不被补全" $ do
      let raw = "{\"kind\":\"seek\",\"clipId\":\"clip-fl"
          (arguments, argumentsError) = parsed (Just raw)
      arguments `shouldBe` json "{}"
      argumentsError `shouldSatisfy` maybe False (\message -> raw `T.isSuffixOf` message)

    it "解析长文本失败时只展示有上限的原文预览" $ do
      let raw = "{\"body\":\"" <> T.replicate 4096 "长" <> "未闭合的末尾"
          (arguments, argumentsError) = parsed (Just raw)
      arguments `shouldBe` json "{}"
      argumentsError `shouldSatisfy` maybe False (T.isSuffixOf ("参数原文预览：\n" <> T.take 256 raw <> "…"))
      argumentsError `shouldSatisfy` maybe False (not . T.isInfixOf "未闭合的末尾")

    it "合法但顶层不是对象的 JSON 被拒绝，不回显原文" $
      parsed (Just "[1,2]") `shouldBe` (json "{}", Just "工具参数必须是 JSON 对象")
