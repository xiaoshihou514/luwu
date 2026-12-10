{-# LANGUAGE DeriveAnyClass #-}

{- | 最小示例：一个带类型化工具的智能体。

模型的响应是预先写好的：第一次请求要求调用工具，第二次给出最终回答。
接真实提供方的示例是 @luwu-baize-example@。
-}
module Main (main) where

import Control.Exception (ErrorCall (..), throw)
import Control.Monad (forM_)
import Data.Aeson (FromJSON, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import GHC.Generics (Generic)
import Luwu
import Luwu.Ai.Content (AssistantContent, mkText, mkToolCall)
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Message
import Luwu.Ai.Message qualified as Message
import Luwu.Ai.Model (Api (..), ProviderId (..))
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Schema.Builders (Property (..), defaultObjectOptions, defaultStrOptions, obj, str)

-- | 工具的参数。类型决定执行函数拿到什么，解码器也从它派生。
newtype GreetParams = GreetParams {name :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

-- | 参数的 JSON Schema，交给模型的工具声明由它生成。
greetSchema :: Value
greetSchema = obj [("name", Required (str defaultStrOptions))] defaultObjectOptions

-- | 工具：名字、描述、参数模式与执行函数绑在一起。
greetTool :: AgentTool GreetParams
greetTool =
  agentTool
    "greet"
    "按名字打招呼"
    (jsonParams greetSchema)
    (\_toolCallId params _signal _onUpdate -> pure (toolResult [mkText ("你好，" <> params.name)]))

-- | 编译工具。模式是自己写的，编译失败就是编程错误。
compiled :: AgentTool p -> SomeTool
compiled tool = either (throw . ErrorCall . show) id (compileTool tool)

-- | 一条助手消息：时间戳取 0，比较起来是确定的。
assistantWith :: [AssistantContent] -> AssistantMessage
assistantWith content =
  Message.assistantMessage (Timestamp 0) (Api "openai-completions") (ProviderId "mock") "mock" content

-- | 要求调用 greet 的响应。
askForTool :: IO AssistantMessageEventStream
askForTool = do
  stream <- newAssistantMessageEventStream
  let call = Content.toolCall "call-1" "greet" (KeyMap.fromList [("name", String "小陆")])
  push stream (Done ToolUse (assistantWith [mkToolCall call]))
  pure stream

-- | 最终回答。
answer :: Text -> IO AssistantMessageEventStream
answer text = do
  stream <- newAssistantMessageEventStream
  push stream (Done Stop (assistantWith [mkText text]))
  pure stream

main :: IO ()
main = do
  -- 脚本：第 n 次请求用第 n 个回答，用完之后一直给最后一个。
  script <- newIORef [askForTool, answer "我替你跟小陆打过招呼了。"]
  let streamFn _model _context _options = do
        response <- atomicModifyIORef' script \queue -> case queue of
          [] -> ([], answer "我替你跟小陆打过招呼了。")
          (first : rest) -> (rest, first)
        response
  agent <-
    newAgent
      (defaultOptions streamFn)
        { initialState =
            emptyInitialState
              { initialSystemPrompt = Just "你是一个简洁的助手。"
              , initialTools = Just [compiled greetTool]
              }
        }
  _ <- subscribe agent (\event _ -> TIO.putStrLn ("事件：" <> eventKind event))
  prompt agent (TextPrompt "跟小陆打招呼" [])
  state <- agentState agent
  forM_ state.messages \message -> do
    TIO.putStrLn ("消息：" <> maybe "（无角色）" id (standardRole message))
