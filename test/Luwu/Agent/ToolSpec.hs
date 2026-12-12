module Luwu.Agent.ToolSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Agent.Tool
import Luwu.Ai.Abort (AbortSignal, newAbortController, signal)
import Luwu.Ai.Content (ToolCall (argumentsError), toolCall)
import Luwu.Ai.Json (JsonObject, emptyObject)
import Luwu.TestSupport (EchoParams, someTool)
import Test.Hspec

-- | 章节可以带正文，但每章都须有摘要。
lessonSchema :: Value
lessonSchema =
  object
    [ "type" .= String "object"
    , "properties"
        .= object
          [ "chapters"
              .= object
                [ "type" .= String "array"
                , "items" .= object ["type" .= String "object", "required" .= ["summary" :: Text]]
                ]
          ]
    ]

largeArguments :: JsonObject
largeArguments =
  KeyMap.singleton "chapters" (toJSON [object ["body" .= T.replicate 8192 "正文"]])

lessonTool :: SomeTool
lessonTool = someTool (agentTool "submit_lesson" "交卷" (paramsWithSchema lessonSchema Right) unexpectedExecution)

unexpectedExecution :: Text -> p -> AbortSignal -> ToolUpdate -> IO ToolResult
unexpectedExecution _ _ _ _ = throwIO (ErrorCall "参数无效时不应执行工具")

orFail :: Either Text a -> IO a
orFail = either (throwIO . ErrorCall . T.unpack) pure

failureOf :: Either Text a -> Maybe Text
failureOf = either Just (const Nothing)

spec :: Spec
spec = do
  describe "prepareSome" $ do
    it "大参数未通过校验时只报告嵌套路径和原因" $ do
      let call = toolCall "call-1" "submit_lesson" largeArguments
      fmap failureOf (prepareSome lessonTool call)
        `shouldReturn` Just "工具“submit_lesson”的参数校验失败：\n  - chapters.0.summary：缺少必填字段"

    it "解析失败先报告已有的详细原因，而不运行模式校验" $ do
      let reason = "外部解析器的说明：unexpected end of input"
          call = (toolCall "call-1" "submit_lesson" largeArguments){argumentsError = Just reason}
      fmap failureOf (prepareSome lessonTool call)
        `shouldReturn` Just ("工具“submit_lesson”的参数解析失败：" <> reason)

  describe "rewriteSomeArguments" $ do
    it "大参数改写无效时只报告嵌套路径和原因" $ do
      prepared <- prepareSome lessonTool (toolCall "call-1" "submit_lesson" emptyObject) >>= orFail
      failureOf (rewriteSomeArguments (Object largeArguments) prepared)
        `shouldBe` Just "工具“submit_lesson”的改写后参数校验失败：\n  - chapters.0.summary：缺少必填字段"

    it "参数整体类型不符时报告根值" $ do
      prepared <- prepareSome lessonTool (toolCall "call-1" "submit_lesson" emptyObject) >>= orFail
      failureOf (rewriteSomeArguments (String "错误的顶层类型") prepared)
        `shouldBe` Just "工具“submit_lesson”的改写后参数校验失败：\n  - 根值：需要对象，实际为字符串"

  describe "executeSomePrepared" $ do
    it "通过校验但无法解码时保留 Aeson 的原因，不回显参数" $ do
      let params = jsonParams @EchoParams (paramsSchema anyParams)
          tool = someTool (agentTool "echo" "回显" params unexpectedExecution)
      prepared <- prepareSome tool (toolCall "call-1" "echo" largeArguments) >>= orFail
      controller <- newAbortController
      result <- executeSomePrepared prepared controller.signal (ToolUpdate (const (pure ())))
      case params.paramsDecode (Object largeArguments) of
        Left reason ->
          result `shouldBe` errorToolResult ("工具“echo”的参数通过了模式校验，却无法解码为工具需要的类型：" <> reason)
        Right _ -> expectationFailure "测试参数应当无法解码"
