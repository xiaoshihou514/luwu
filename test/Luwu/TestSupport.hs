-- | 核心测试共用的夹具：模型、消息、按脚本回答的流函数与工具。
module Luwu.TestSupport (
  mockModel,
  assistantOf,
  assistantWith,
  userOf,
  systemOf,
  toolCallOf,
  textOf,
  toolResultsOf,
  kindsOf,
  streamOf,
  doneWith,
  failsWith,
  Scripted (..),
  scripted,
  someTool,
  EchoParams (..),
  echoParams,
  echoTool,
  runOnce,
  runOnceWith,
  defaultLoopConfig,
  requestCountOf,
  contextsOf,
  modelsOf,
  optionsOf,
  gatedResponse,
) where

import Control.Concurrent.Async (async)
import Control.Concurrent.MVar (MVar, readMVar)
import Control.Exception (ErrorCall (..), throw, throwIO)
import Data.Aeson (FromJSON (..), Key, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Loop
import Luwu.Agent.State (defaultModel)
import Luwu.Agent.Tool
import Luwu.Ai.Abort
import Luwu.Ai.Content (AssistantContent, Content (..), TextContent (..), mkText)
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Message
import Luwu.Ai.Message qualified as Message
import Luwu.Ai.Model (Api (..), Model (..), ProviderId (..), ThinkingLevel (..))
import Luwu.Ai.Options (SimpleStreamOptions)
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Transcript (TranscriptContext (messages))
import Luwu.Schema.Builders (Property (..), defaultObjectOptions, defaultStrOptions, obj, str)
import Prelude

-- | 测试用的模型。
mockModel :: Model
mockModel =
  defaultModel
    { Luwu.Ai.Model.modelId = "mock"
    , Luwu.Ai.Model.modelName = "mock"
    , Luwu.Ai.Model.api = Api "openai-responses"
    , Luwu.Ai.Model.provider = ProviderId "openai"
    , Luwu.Ai.Model.baseUrl = "https://example.invalid"
    , Luwu.Ai.Model.contextWindow = 8192
    , Luwu.Ai.Model.maxTokens = 2048
    }

-- | 正常结束的助手消息。时间戳是 0，早于任何事件流的创建时间，所以不会被计时，比较起来是确定的。
assistantOf :: [AssistantContent] -> AssistantMessage
assistantOf = assistantWith (Completed Stop)

-- | 以给定原因结束的助手消息。
assistantWith :: StopReason -> [AssistantContent] -> AssistantMessage
assistantWith stopReason content =
  (Message.assistantMessage (Timestamp 0) (Api "openai-responses") (ProviderId "openai") "mock" content)
    { Luwu.Ai.Message.stopReason = stopReason
    , Luwu.Ai.Message.thinkingLevel = Just Off
    }

-- | 文本消息。
userOf :: Text -> Message c
userOf = userMessage (Timestamp 0)

-- | 系统消息。
systemOf :: Text -> Message c
systemOf = systemMessage (Timestamp 0)

-- | 工具调用块：编号、工具名与参数。
toolCallOf :: Text -> Text -> [(Key, Value)] -> AssistantContent
toolCallOf callId name arguments = ToolCallBlock (Content.toolCall callId name (KeyMap.fromList arguments))

-- | 工具结果消息里返回给模型的文字。
textOf :: ToolResultMessage -> Text
textOf result = T.concat [block.text | TextBlock block <- result.toolResultContent]

-- | 这次运行产生的消息里的工具结果：调用编号、文字、是否出错。
toolResultsOf :: [Message c] -> [(Text, Text, Bool)]
toolResultsOf messages =
  [(result.toolCallId, textOf result, result.isError) | MToolResult result <- messages]

-- | 事件类型的名字。
kindsOf :: [AgentEvent c] -> [Text]
kindsOf = map eventKind

-- | 依次推入这些事件的流；最后一个事件应当是结束事件。
streamOf :: [AssistantMessageEvent] -> IO AssistantMessageEventStream
streamOf events = do
  stream <- newAssistantMessageEventStream
  mapM_ (push stream) events
  pure stream

-- | 直接以这条消息正常结束的流。
doneWith :: AssistantMessage -> IO AssistantMessageEventStream
doneWith message = streamOf [Done Stop message]

-- | 直接以这条消息失败结束的流。
failsWith :: ErrorReason -> AssistantMessage -> IO AssistantMessageEventStream
failsWith reason message = streamOf [Error reason message]

{- | 流式响应：先发出 @start@，等闸门放开之后才以给定的文字正常结束。

用来把运行卡在生成途中：放闸之前，运行一定还没有结束。
-}
gatedResponse :: MVar () -> Text -> IO AssistantMessageEventStream
gatedResponse gate finalText = do
  stream <- newAssistantMessageEventStream
  push stream (Start (assistantOf [mkText "par"]))
  -- 等待放在后台线程里：流函数必须先把流交出去，start 事件才会被处理。
  _ <- async (readMVar gate >> push stream (Done Stop (assistantOf [mkText finalText])))
  pure stream

-- | 按脚本回答的流函数：第 n 次请求用第 n 个回答，并记下每次收到的对话记录与选项。
data Scripted c = Scripted
  { scriptedFn :: StreamFn
  , requestsSeen :: IORef [TranscriptContext]
  , optionsSeen :: IORef [SimpleStreamOptions]
  , modelsSeen :: IORef [Model]
  }

-- | 用一串回答造一个流函数；最新的请求排在最前。
scripted :: [IO AssistantMessageEventStream] -> IO (Scripted c)
scripted answers = do
  nextAnswer <- newIORef answers
  requestsSeen <- newIORef []
  optionsSeen <- newIORef []
  modelsSeen <- newIORef []
  let scriptedFn model context options = do
        modifyIORef' requestsSeen (context :)
        modifyIORef' optionsSeen (options :)
        modifyIORef' modelsSeen (model :)
        answer <- atomicModifyIORef' nextAnswer \queue -> case queue of
          [] -> ([], throwIO (ErrorCall "流函数被调用的次数超过了脚本里的回答数"))
          (nextAnswer' : rest) -> (rest, nextAnswer')
        answer
  pure Scripted{scriptedFn, requestsSeen, optionsSeen, modelsSeen}

-- | 编译工具；模式有问题时让用例失败。
someTool :: AgentTool p -> SomeTool
someTool tool = case compileTool tool of
  Right compiled -> compiled
  Left compileError -> throw (ErrorCall (show compileError))

-- | 测试工具的参数：一个必填的字符串。
newtype EchoParams = EchoParams {value :: Text}
  deriving stock (Eq, Show, Generic)

instance FromJSON EchoParams

-- | 一个必填字符串参数的模式。
echoParams :: Params EchoParams
echoParams = jsonParams (obj [("value", Required (str defaultStrOptions))] defaultObjectOptions)

-- | 回显参数的工具：返回 @echoed: <value>@。
echoTool :: AgentTool EchoParams
echoTool =
  agentTool
    "echo"
    "Echo tool"
    echoParams
    (\_toolCallId params _signal _onUpdate -> pure (toolResult [mkText ("echoed: " <> params.value)]))

-- | 请求的次数。
requestCountOf :: Scripted c -> IO Int
requestCountOf responses = length <$> readIORef responses.requestsSeen

-- | 各次请求收到的对话记录，按先后顺序。
contextsOf :: Scripted c -> IO [[PlainMessage]]
contextsOf responses = map (\transcript -> transcript.messages) . reverse <$> readIORef responses.requestsSeen

-- | 各次请求的模型，按先后顺序。
modelsOf :: Scripted c -> IO [Model]
modelsOf responses = reverse <$> readIORef responses.modelsSeen

-- | 各次请求的选项，按先后顺序。
optionsOf :: Scripted c -> IO [SimpleStreamOptions]
optionsOf responses = reverse <$> readIORef responses.optionsSeen

-- | 跑一次循环：没有已有的对话记录，循环用自己的中止信号。返回事件与产生的消息。
runOnce :: AgentLoopConfig c -> [SomeTool] -> [Message c] -> Scripted c -> IO ([AgentEvent c], [Message c])
runOnce = runOnceWith Nothing

-- | 同 'runOnce'，可以给出中止控制器；工具与钩子通过它的信号拿得到同一个信号。
runOnceWith ::
  Maybe AbortController ->
  AgentLoopConfig c ->
  [SomeTool] ->
  [Message c] ->
  Scripted c ->
  IO ([AgentEvent c], [Message c])
runOnceWith controller config tools prompts scriptedResponses = do
  stream <-
    agentLoop prompts AgentContext{messages = [], tools = tools} config (fmap (\c -> c.signal) controller) scriptedResponses.scriptedFn
  events <- streamToList stream
  messages <- awaitResult stream
  pure (events, messages)

-- | 缺省配置：模拟模型，标准消息原样通过。
defaultLoopConfig :: AgentLoopConfig c
defaultLoopConfig = agentLoopConfig mockModel defaultConvertToLlm
