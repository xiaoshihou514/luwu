module Luwu.Agent.LoopSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON (..), Key, ToJSON (toJSON), Value (..), object, withObject, (.:), (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Loop
import Luwu.Agent.Tool
import Luwu.Ai.Abort
import Luwu.Ai.Content (Content (..), mkText)
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Json (emptyObject)
import Luwu.Ai.Message
import Luwu.Ai.Model (Model (..), ThinkingLevel (..))
import Luwu.Ai.Options (SimpleStreamOptions (..))
import Luwu.Ai.Time (Milliseconds (..), Timestamp (..))
import Luwu.Ai.Tool (Tool (..), ToolReference (..))
import Luwu.Ai.Transcript (Context (..), TranscriptContext (messages), normalizeContext)
import Luwu.Ai.Usage (Usage (..), emptyUsage)
import Luwu.Schema.Builders (Property (..), arr, defaultArrOptions, defaultObjectOptions, defaultStrOptions, obj, str)
import Luwu.TestSupport
import Test.Hspec
import Prelude

-- | 一次调用若干工具的响应：编号、工具名、参数。
callsFor :: [(Text, Text, [(Key, Value)])] -> [IO AssistantMessageEventStream]
callsFor calls =
  [ streamOf
      [ Done ToolUse (assistantWith (Completed ToolUse) [toolCallOf callId name arguments | (callId, name, arguments) <- calls])
      ]
  ]

-- | 提供方收到的对话记录里，用户消息的文字。
userTextsOf :: TranscriptContext -> [Text]
userTextsOf transcript =
  [text | MUser user <- transcript.messages, UserText text <- [user.userContent]]

-- | 一条正常的文本响应。
replies :: Text -> [IO AssistantMessageEventStream]
replies text = [doneWith (assistantOf [mkText text])]

-- | 事件里开始执行的工具调用编号。
toolStartIds :: [AgentEvent c] -> [Text]
toolStartIds events = [callId | ToolExecutionStart callId _ _ <- events]

-- | 事件里执行结束的工具调用编号，按发出的顺序。
toolEndIds :: [AgentEvent c] -> [Text]
toolEndIds events = [callId | ToolExecutionEnd callId _ _ _ _ <- events]

-- | 事件里作为消息发出的工具结果的编号，按发出的顺序。
toolResultIds :: [AgentEvent c] -> [Text]
toolResultIds events = [result.toolCallId | MessageEnd (MToolResult result) <- events]

-- | 用自定义的执行函数造一个参数为字符串的工具。
customTool :: Text -> (EchoParams -> AbortSignal -> IO ToolResult) -> SomeTool
customTool name run = someTool (agentTool name name echoParams (\_ params signal _ -> run params signal))

-- | 参数原样交给执行函数的工具，模式接受任何 JSON。
looseTool :: Text -> (Value -> AbortSignal -> IO ToolResult) -> SomeTool
looseTool name run = someTool (agentTool name name anyParams (\_ params signal _ -> run params signal))

-- | 只能顺序执行的工具。
sequentialTool :: Text -> (EchoParams -> AbortSignal -> IO ToolResult) -> SomeTool
sequentialTool name run =
  someTool ((agentTool name name echoParams (\_ params signal _ -> run params signal)){executionMode = Just Sequential})

-- | 排空一个当作队列用的引用。
drainFrom :: IORef [a] -> IO [a]
drainFrom queue = atomicModifyIORef' queue (\items -> ([], items))

-- | 记录是否有两个调用同时在执行的探测器，以及它的执行函数。
overlapDetector :: IO (IORef Bool, EchoParams -> AbortSignal -> IO ToolResult)
overlapDetector = do
  active <- newIORef (0 :: Int)
  overlapped <- newIORef False
  pure
    ( overlapped
    , \params _ -> do
        running <- atomicModifyIORef' active (\count -> (count + 1, count + 1))
        when (running > 1) (writeIORef overlapped True)
        threadDelay 20000
        modifyIORef' active (subtract 1)
        pure (toolResult [mkText params.value])
    )

roleOf :: Message c -> Text
roleOf message = fromMaybe "?" (standardRole message)

-- | 结局的文字。
textOfOutcome :: AgentToolCallOutcome -> Text
textOfOutcome outcome = case outcome.outcomeResult.content of
  [TextBlock block] -> block.text
  _ -> ""

-- | 事件里的转向消息来源：第一次轮询给出排队的消息，之后为空。
steeringSource :: IORef [Message ()] -> (Maybe (IO [Message ()]), Maybe (IO [Message ()]))
steeringSource queue = (Just (drainFrom queue), Nothing)

-- | 事件里的追加消息来源。
followUpSource :: IORef [Message ()] -> (Maybe (IO [Message ()]), Maybe (IO [Message ()]))
followUpSource queue = (Nothing, Just (drainFrom queue))

-- | 测试用的自定义消息。
newtype Note = Note Text

-- | 一次编辑。
data Edit = Edit {oldText :: Text, newText :: Text}
  deriving stock (Eq, Show)

instance FromJSON Edit where
  parseJSON = withObject "Edit" $ \fields -> Edit <$> fields .: "oldText" <*> fields .: "newText"

-- | 编辑工具的参数。
newtype EditParams = EditParams {edits :: [Edit]}
  deriving stock (Eq, Show)

instance FromJSON EditParams where
  parseJSON = withObject "EditParams" $ \fields -> EditParams <$> fields .: "edits"

-- | 字符串值的键值对。
pair :: Key -> Text -> (Key, Value)
pair key value = (key, String value)

-- | 工具声明。
declaration :: Text -> Text -> Value -> Tool
declaration name description parameters = Tool{name, description, parameters, constrainedSampling = Nothing}

spec :: Spec
spec = do
  describe "agentLoop" $ do
    it "发出带智能体消息的生命周期事件，并返回这次运行产生的消息" $ do
      responses <- scripted (replies "Hi there!")
      (events, messages) <- runOnce defaultLoopConfig [] [userOf "Hello"] responses
      kindsOf events
        `shouldBe` [ "agent_start"
                   , "turn_start"
                   , "message_start"
                   , "message_end"
                   , "request_start"
                   , "message_start"
                   , "message_end"
                   , "turn_end"
                   , "agent_end"
                   ]
      map roleOf messages `shouldBe` ["user", "assistant"]

    it "提供方收到的对话记录只由消息构成：开头的系统消息原样在前" $ do
      let initial = systemOf "Transcript prompt"
      stream <-
        agentLoop [initial, userOf "Hello"] AgentContext{messages = [], tools = []} defaultLoopConfig Nothing $
          \_model providerContext _options -> do
            providerContext
              `shouldBe` normalizeContext Context{systemPrompt = Nothing, messages = [initial, userOf "Hello"], tools = Nothing}
            doneWith (assistantOf [mkText "done"])
      _ <- streamToList stream
      pure ()

    it "自定义的消息类型经 convertToLlm 处理：通知被滤掉，只留下用户消息" $ do
      let startingContext = AgentContext{messages = [MCustom (Note "a notification")], tools = []}
          config = defaultLoopConfig{convertToLlm = \messages -> pure (mapMaybe toPlain messages)}
      responses <- scripted (replies "Response")
      stream <- agentLoop [userOf "Hello"] startingContext config Nothing responses.scriptedFn
      _ <- streamToList stream
      contextsOf responses `shouldReturn` [[userOf "Hello"]]

    it "transformContext 在 convertToLlm 之前生效" $ do
      let startingContext =
            AgentContext
              { messages =
                  [ userOf "old 1"
                  , MAssistant (assistantOf [mkText "old response 1"])
                  , userOf "old 2"
                  , MAssistant (assistantOf [mkText "old response 2"])
                  ]
              , tools = []
              }
          config =
            defaultLoopConfig
              { transformContext = Just (\messages _ -> pure (drop (length messages - 2) messages))
              , convertToLlm = \messages -> pure (mapMaybe toPlain messages)
              }
      responses <- scripted (replies "Response")
      stream <- agentLoop [userOf "new message"] startingContext config Nothing responses.scriptedFn
      _ <- streamToList stream
      contextsOf responses
        `shouldReturn` [[MAssistant (assistantOf [mkText "old response 2"]), userOf "new message"]]

    it "在第一条非系统消息之前，用一条系统消息宣告可执行工具集与对话记录声明的差异" $ do
      let initial =
            MSystem
              SystemMessage
                { systemContent = PromptText "prompt"
                , sections = Nothing
                , toolsAdded = Just [declaration "first" "first tool" (object [])]
                , toolsRemoved = Nothing
                , timestamp = Timestamp 0
                }
          startingContext = AgentContext{messages = [initial, userOf "earlier"], tools = [someTool (plainTool "second")]}
      responses <- scripted (replies "done")
      stream <- agentLoop [userOf "next"] startingContext defaultLoopConfig Nothing responses.scriptedFn
      _ <- streamToList stream
      seen <- contextsOf responses
      case seen of
        [[system, _earlier, update, _next]] -> do
          system `shouldBe` initial
          case update of
            MSystem updateMessage -> do
              (map (\tool -> tool.name) <$> updateMessage.toolsAdded) `shouldBe` Just ["second"]
              (map (\reference -> reference.name) <$> updateMessage.toolsRemoved) `shouldBe` Just ["first"]
            other -> expectationFailure ("期望系统消息，实际是 " ++ show other)
        other -> expectationFailure ("期望四次请求，实际是 " ++ show (length other))

    it "执行工具调用并发出工具结果；afterToolCall 能替换用量" $ do
      let toolUsage = emptyUsage{Luwu.Ai.Usage.totalTokens = 10, Luwu.Ai.Usage.reasoning = Just 1}
          patchedUsage = emptyUsage{Luwu.Ai.Usage.totalTokens = 26}
          tool =
            customTool
              "echo"
              ( \params _ ->
                  pure
                    ( (toolResult [mkText ("echoed: " <> params.value)])
                        { Luwu.Agent.Tool.details = Just (object ["value" .= params.value])
                        , Luwu.Agent.Tool.usage = Just toolUsage
                        }
                    )
              )
      observed <- newIORef Nothing
      let config =
            defaultLoopConfig
              { Luwu.Agent.Config.afterToolCall =
                  Just
                    ( \hookContext _ -> do
                        writeIORef observed (hookContext.result.usage)
                        pure (Just noOverrides{Luwu.Agent.Config.usage = Just patchedUsage})
                    )
              }
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "hello"])] <> replies "done")
      (events, messages) <- runOnce config [tool] [userOf "echo something"] responses
      toolStartIds events `shouldBe` ["tool-1"]
      toolEndIds events `shouldBe` ["tool-1"]
      case [result | MToolResult result <- messages] of
        [result] -> do
          result.isError `shouldBe` False
          result.details `shouldBe` Just (object [pair "value" "hello"])
          result.usage `shouldBe` Just patchedUsage
        other -> expectationFailure ("期望一个工具结果，实际是 " ++ show (length other))
      readIORef observed `shouldReturn` Just toolUsage

    it "工具结果记录的是 execute 的耗时，不含钩子" $ do
      let tool = customTool "echo" (\params _ -> threadDelay 30000 >> pure (toolResult [mkText params.value]))
          config =
            defaultLoopConfig
              { Luwu.Agent.Config.beforeToolCall =
                  Just
                    ( \hookContext _ ->
                        threadDelay 100000
                          >> pure (if hookContext.toolCall.toolCallId == "blocked" then Block Nothing False else Proceed)
                    )
              }
      responses <- scripted (callsFor [("ran", "echo", [pair "value" "a"]), ("blocked", "echo", [pair "value" "b"])] <> replies "done")
      (_, messages) <- runOnce config [tool] [userOf "go"] responses
      case [result | MToolResult result <- messages] of
        [ran, blocked] -> do
          ran.durationMs `shouldSatisfy` maybe False (\(Milliseconds duration) -> duration >= 25 && duration < 100)
          blocked.isError `shouldBe` True
          blocked.durationMs `shouldBe` Nothing
        other -> expectationFailure ("期望两个工具结果，实际是 " ++ show (length other))

    it "输出因词元上限被截断时，一个工具调用也不执行，循环继续让模型重新发出调用" $ do
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
      responses <-
        scripted
          [ streamOf [Done Length (assistantWith (Completed Length) [toolCallOf "tool-1" "echo" [pair "value" "hel"]])]
          , doneWith (assistantOf [mkText "done"])
          ]
      (events, messages) <- runOnce defaultLoopConfig [tool] [userOf "echo something"] responses
      toolEndIds events `shouldBe` ["tool-1"]
      [isErr | ToolExecutionEnd _ _ _ isErr _ <- events] `shouldBe` [True]
      toolResultsOf messages
        `shouldBe` [
                     ( "tool-1"
                     , "未执行工具“echo”：回复达到输出词元上限，参数可能已被截断。请用完整参数重新调用。"
                     , True
                     )
                   ]
      requestCountOf responses `shouldReturn` 2
      roleOf (last messages) `shouldBe` "assistant"

    it "beforeToolCall 改写的参数通过本工具的模式校验后才执行" $ do
      executed <- newIORef []
      let tool = looseTool "echo" (\value _ -> modifyIORef' executed (value :) >> pure (toolResult [mkText "ok"]))
          config = defaultLoopConfig{Luwu.Agent.Config.beforeToolCall = Just (\_ _ -> pure (RewriteArguments (Number 123)))}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "hello"])] <> replies "done")
      _ <- runOnce config [tool] [userOf "go"] responses
      readIORef executed `shouldReturn` [Number 123]

    it "钩子不能用 Haskell 解码器碰巧接受的值绕过参数模式" $ do
      executed <- newIORef False
      let schema = obj [("value", Required (str defaultStrOptions))] defaultObjectOptions
          tool = someTool (agentTool "echo" "echo" (paramsWithSchema schema Right) (\_ _ _ _ -> writeIORef executed True >> pure (toolResult [])))
          config = defaultLoopConfig{Luwu.Agent.Config.beforeToolCall = Just (\_ _ -> pure (RewriteArguments (Object emptyObject)))}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "hello"])] <> replies "done")
      (events, messages) <- runOnce config [tool] [userOf "go"] responses
      readIORef executed `shouldReturn` False
      [failed | ToolExecutionEnd _ _ _ failed _ <- events] `shouldBe` [True]
      toolResultsOf messages
        `shouldBe` [("tool-1", "工具“echo”的改写后参数校验失败：\n  - value：缺少必填字段", True)]

    it "prepareArguments 在校验之前修补模型的原始参数" $ do
      executed <- newIORef []
      let editSchema = obj [("oldText", Required (str defaultStrOptions)), ("newText", Required (str defaultStrOptions))] defaultObjectOptions
          schema = obj [("edits", Required (arr editSchema defaultArrOptions))] defaultObjectOptions
          tool =
            ( agentTool
                "edit"
                "Edit tool"
                (jsonParams schema)
                (\_ (EditParams edits) _ _ -> modifyIORef' executed (edits :) >> pure (toolResult [mkText "edited"]))
            )
              { prepareArguments =
                  Just
                    ( \arguments ->
                        pure
                          ( KeyMap.singleton
                              "edits"
                              ( toJSON
                                  [ object
                                      [ "oldText" .= (fromMaybe Null (KeyMap.lookup "oldText" arguments))
                                      , "newText" .= (fromMaybe Null (KeyMap.lookup "newText" arguments))
                                      ]
                                  ]
                              )
                          )
                    )
              }
      responses <- scripted (callsFor [("tool-1", "edit", [pair "oldText" "before", pair "newText" "after"])] <> replies "done")
      _ <- runOnce defaultLoopConfig [someTool tool] [userOf "edit something"] responses
      readIORef executed `shouldReturn` [[Edit "before" "after"]]

    it "并发执行时，结束事件按完成的顺序发出，工具结果按助手消息里的先后顺序发出" $ do
      release <- newEmptyMVar
      firstResolved <- newIORef False
      parallelObserved <- newIORef False
      let tool =
            customTool
              "echo"
              ( \params _ -> do
                  if params.value == "first"
                    then readMVar release >> writeIORef firstResolved True
                    else do
                      resolved <- readIORef firstResolved
                      unless resolved (writeIORef parallelObserved True)
                  pure (toolResult [mkText ("echoed: " <> params.value)])
              )
          firstResponse = do
            stream <- streamOf [Done ToolUse (assistantWith (Completed ToolUse) [toolCallOf "tool-1" "echo" [pair "value" "first"], toolCallOf "tool-2" "echo" [pair "value" "second"]])]
            _ <- async (threadDelay 20000 >> putMVar release ())
            pure stream
      responses <- scripted [firstResponse, doneWith (assistantOf [mkText "done"])]
      (events, _) <- runOnce defaultLoopConfig [tool] [userOf "echo both"] responses
      readIORef parallelObserved `shouldReturn` True
      toolEndIds events `shouldBe` ["tool-2", "tool-1"]
      toolResultIds events `shouldBe` ["tool-1", "tool-2"]
      take 1 [map (\result -> result.toolCallId) results | TurnEnd _ results <- events] `shouldBe` [["tool-1", "tool-2"]]

    it "工具执行期间排入的转向消息，在这一轮的工具调用全部完成之后注入" $ do
      steering <- newIORef []
      let tool =
            customTool
              "echo"
              ( \params _ ->
                  modifyIORef' steering (++ [userOf ("steer during " <> params.value)])
                    >> pure (toolResult [mkText params.value])
              )
          config = defaultLoopConfig{getSteeringMessages = Just (drainFrom steering)}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "one")
      (events, messages) <- runOnce config [tool] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 2
      map roleOf messages `shouldBe` ["system", "user", "assistant", "toolResult", "user", "assistant"]
      contexts <- contextsOf responses
      case contexts of
        [firstRequest, secondRequest] -> do
          map roleOf firstRequest `shouldBe` ["system", "user"]
          map roleOf secondRequest `shouldBe` ["system", "user", "assistant", "toolResult", "user"]
        other -> expectationFailure ("期望两次请求，实际是 " ++ show (length other))
      let steerPosition = length (takeWhile (not . isSteeringMessage) events)
          resultPosition = length (takeWhile (not . isToolResultOf "tool-1") events)
      steerPosition `shouldSatisfy` (> resultPosition)

    it "全局的顺序模式下工具逐个执行" $ do
      (overlapped, run) <- overlapDetector
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"]), ("tool-2", "echo", [pair "value" "b"])] <> replies "done")
      _ <- runOnce defaultLoopConfig{toolExecution = Sequential} [customTool "echo" run] [userOf "go"] responses
      readIORef overlapped `shouldReturn` False

    it "一个工具声明了顺序执行，整批就顺序执行" $ do
      (overlapped, run) <- overlapDetector
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"]), ("tool-2", "echo", [pair "value" "b"])] <> replies "done")
      _ <- runOnce defaultLoopConfig [sequentialTool "echo" run] [userOf "go"] responses
      readIORef overlapped `shouldReturn` False

    it "工具都声明并发时并发执行" $ do
      (overlapped, run) <- overlapDetector
      let tool = (agentTool "echo" "echo" echoParams (\_ params signal _ -> run params signal)){executionMode = Just Parallel}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"]), ("tool-2", "echo", [pair "value" "b"])] <> replies "done")
      _ <- runOnce defaultLoopConfig [someTool tool] [userOf "go"] responses
      readIORef overlapped `shouldReturn` True

    it "顺序执行的一批调用中途被中止：后面的调用都得到操作已中止，循环继续" $ do
      controller <- newAbortController
      executed <- newIORef []
      let tool =
            customTool
              "echo"
              ( \params _ -> do
                  modifyIORef' executed (params.value :)
                  abort controller
                  pure (toolResult [mkText ("echoed: " <> params.value)])
              )
      responses <-
        scripted
          ( callsFor [("tool-1", "echo", [pair "value" "first"]), ("tool-2", "echo", [pair "value" "second"]), ("tool-3", "echo", [pair "value" "third"])]
              <> [failsWith Aborted (assistantWith (Failed Aborted) [])]
          )
      (events, messages) <- runOnceWith (Just controller) defaultLoopConfig{toolExecution = Sequential} [tool] [userOf "go"] responses
      readIORef executed `shouldReturn` ["first"]
      toolResultsOf messages `shouldBe` [("tool-1", "echoed: first", False), ("tool-2", "操作已中止", True), ("tool-3", "操作已中止", True)]
      requestCountOf responses `shouldReturn` 2
      last (kindsOf events) `shouldBe` "agent_end"

    it "并发的一批调用在预检期间被中止：没有一个工具运行，每个调用都有结果" $ do
      controller <- newAbortController
      executed <- newIORef []
      let tool = customTool "echo" (\params _ -> modifyIORef' executed (params.value :) >> pure (toolResult [mkText params.value]))
          config =
            defaultLoopConfig
              { Luwu.Agent.Config.beforeToolCall =
                  Just
                    ( \hookContext _ -> do
                        when (hookContext.toolCall.toolCallId == "tool-1") (abort controller)
                        pure Proceed
                    )
              }
      responses <-
        scripted
          ( callsFor [("tool-1", "echo", [pair "value" "a"]), ("tool-2", "echo", [pair "value" "b"]), ("tool-3", "echo", [pair "value" "c"])]
              <> [failsWith Aborted (assistantWith (Failed Aborted) [])]
          )
      (_, messages) <- runOnceWith (Just controller) config [tool] [userOf "go"] responses
      readIORef executed `shouldReturn` []
      toolResultsOf messages
        `shouldBe` [ ("tool-1", "操作已中止", True)
                   , ("tool-2", "操作已中止", True)
                   , ("tool-3", "操作已中止", True)
                   ]

    it "finishTurn 在工具结果消息之后、turn_end 之前被调用" $ do
      order <- newIORef []
      let config = defaultLoopConfig{finishTurn = Just (\_ _ -> modifyIORef' order (++ ["finishTurn"]) >> pure Nothing)}
          tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          sink event = modifyIORef' order (++ [T.unpack (eventKind event)])
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "done")
      _ <- runAgentLoop [userOf "go"] AgentContext{messages = [], tools = [tool]} config sink Nothing responses.scriptedFn
      readIORef order
        `shouldReturn` [ "agent_start"
                       , "turn_start"
                       , "message_start"
                       , "message_end"
                       , "message_start"
                       , "message_end"
                       , "request_start"
                       , "message_start"
                       , "message_end"
                       , "tool_execution_start"
                       , "tool_execution_end"
                       , "message_start"
                       , "message_end"
                       , "finishTurn"
                       , "turn_end"
                       , "turn_start"
                       , "request_start"
                       , "message_start"
                       , "message_end"
                       , "finishTurn"
                       , "turn_end"
                       , "agent_end"
                       ]

    forM_ [(Errored, "出错"), (Aborted, "被中止")] \(reason, name) ->
      it (name <> "的响应也会调用 finishTurn，然后直接结束") $ do
        seen <- newIORef []
        let config =
              defaultLoopConfig
                { finishTurn = Just (\turnContext _ -> modifyIORef' seen (turnContext.message.stopReason :) >> pure (Just ContinueTurn))
                }
        responses <- scripted [failsWith reason (assistantWith (Failed reason) [mkText "boom"]), doneWith (assistantOf [mkText "never"])]
        (events, messages) <- runOnce config [] [userOf "go"] responses
        readIORef seen `shouldReturn` [Failed reason]
        requestCountOf responses `shouldReturn` 1
        drop (length (kindsOf events) - 2) (kindsOf events) `shouldBe` ["turn_end", "agent_end"]
        map roleOf messages `shouldBe` ["user", "assistant"]

    it "finishTurn 要求结束时，不再轮询队列，也不再准备下一轮" $ do
      followUpsPolled <- newIORef (0 :: Int)
      prepared <- newIORef (0 :: Int)
      let config =
            defaultLoopConfig
              { finishTurn = Just (\_ _ -> pure (Just EndTurn))
              , getFollowUpMessages = Just (modifyIORef' followUpsPolled (+ 1) >> pure [userOf "queued"])
              , prepareNextTurn = Just (\_ -> modifyIORef' prepared (+ 1) >> pure Nothing)
              }
      responses <- scripted (replies "done")
      (events, _) <- runOnce config [] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 1
      readIORef followUpsPolled `shouldReturn` 0
      readIORef prepared `shouldReturn` 0
      last (kindsOf events) `shouldBe` "agent_end"

    it "finishTurn 要求继续而没有别的请求来源时，只多发一次请求" $ do
      turns <- newIORef (0 :: Int)
      let config =
            defaultLoopConfig
              { finishTurn =
                  Just
                    ( \_ _ -> do
                        count <- readIORef turns
                        writeIORef turns (count + 1)
                        pure (if count == 0 then Just ContinueTurn else Nothing)
                    )
              }
      responses <- scripted (replies "one" <> replies "two")
      _ <- runOnce config [] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 2

    it "工具结果已经带来下一次请求时，它顶替 finishTurn 的继续要求" $ do
      let config =
            defaultLoopConfig
              { finishTurn = Just (\turnContext _ -> pure (if null turnContext.toolResults then Nothing else Just ContinueTurn))
              }
          tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "done")
      _ <- runOnce config [tool] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 2

    forM_ [("转向消息", steeringSource), ("追加消息", followUpSource)] \(name, source) ->
      it (name <> "已经带来下一次请求时，它顶替 finishTurn 的继续要求") $ do
        queue <- newIORef [userOf "queued"]
        turns <- newIORef (0 :: Int)
        let (steering, followUps) = source queue
            config =
              defaultLoopConfig
                { finishTurn =
                    Just
                      ( \_ _ -> do
                          count <- readIORef turns
                          writeIORef turns (count + 1)
                          pure (if count == 0 then Just ContinueTurn else Nothing)
                      )
                , getSteeringMessages = steering
                , getFollowUpMessages = followUps
                }
        responses <- scripted (replies "one" <> replies "two")
        _ <- runOnce config [] [userOf "go"] responses
        requestCountOf responses `shouldReturn` 2
        readIORef queue `shouldReturn` []

    it "prepareRequest 在排队的消息都进入对话之后、第一次请求之前被调用，并能替换请求的状态" $ do
      let steeringMessage = userOf "steering" :: Message ()
      steering <- newIORef [steeringMessage]
      completed <- newIORef []
      announced <- newIORef []
      let replacementModel = mockModel{Luwu.Ai.Model.modelId = "replacement", Luwu.Ai.Model.modelName = "replacement"}
          config =
            defaultLoopConfig
              { getSteeringMessages = Just (drainFrom steering)
              , prepareRequest =
                  Just
                    ( \requestContext _ -> do
                        done <- readIORef completed
                        unless (steeringMessage `elem` done) (throwIO (ErrorCall "转向消息还没有发出"))
                        unless (steeringMessage `elem` requestContext.currentContext.messages) (throwIO (ErrorCall "转向消息不在对话记录里"))
                        pure
                          ( Just
                              noRequestUpdate
                                { Luwu.Agent.Config.requestContext =
                                    Just requestContext.currentContext{Luwu.Agent.Config.messages = [userOf "canonical projection"]}
                                , Luwu.Agent.Config.requestModel = Just replacementModel
                                , Luwu.Agent.Config.requestThinkingLevel = Just High
                                }
                          )
                    )
              }
          sink event = case event of
            MessageEnd message -> modifyIORef' completed (message :)
            RequestStart provider identifier -> modifyIORef' announced ((provider, identifier) :)
            _ -> pure ()
      responses <- scripted (replies "done")
      produced <-
        runAgentLoop [userOf "prompt"] AgentContext{messages = [], tools = []} config sink Nothing $ \model transcript options -> do
          readIORef announced `shouldReturn` [(replacementModel.provider, "replacement")]
          responses.scriptedFn model transcript options
      map roleOf produced `shouldBe` ["user", "user", "assistant"]
      models <- modelsOf responses
      map (\model -> model.modelId) models `shouldBe` ["replacement"]
      contextsOf responses `shouldReturn` [[userOf "canonical projection"]]
      map (\options -> options.reasoning) <$> optionsOf responses `shouldReturn` [Just High]

    it "prepareRequest 之后不再轮询转向消息" $ do
      queued <- newIORef []
      includedLateSteering <- newIORef []
      preparations <- newIORef (0 :: Int)
      polls <- newIORef (0 :: Int)
      let lateSteering = userOf "late steering" :: Message ()
          config =
            defaultLoopConfig
              { getSteeringMessages =
                  Just
                    ( do
                        modifyIORef' polls (+ 1)
                        drainFrom queued
                    )
              , prepareRequest =
                  Just
                    ( \_ _ -> do
                        count <- readIORef preparations
                        writeIORef preparations (count + 1)
                        when (count == 0) (writeIORef queued [lateSteering])
                        pure Nothing
                    )
              }
          streamFn _model providerContext _options = do
            modifyIORef' includedLateSteering (("late steering" `elem` userTextsOf providerContext) :)
            doneWith (assistantOf [mkText "done"])
      stream <- agentLoop [userOf "run"] AgentContext{messages = [], tools = []} config Nothing streamFn
      _ <- streamToList stream
      reverse <$> readIORef includedLateSteering `shouldReturn` [False, True]
      readIORef preparations `shouldReturn` 2
      -- 启动时、这一轮结束后、以及自然停下之前的最后一次检查。
      readIORef polls `shouldReturn` 3

    it "prepareNextTurn 的返回值在下一轮开始前替换状态；准备期间排入的转向消息被拾起" $ do
      steering <- newIORef []
      prepared <- newIORef (0 :: Int)
      let replaced = AgentContext{messages = [userOf "replacement"], tools = []}
          otherModel = mockModel{Luwu.Ai.Model.modelId = "other"}
          tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          config =
            defaultLoopConfig
              { getSteeringMessages = Just (drainFrom steering)
              , prepareNextTurn =
                  Just
                    ( \_ -> do
                        count <- readIORef prepared
                        writeIORef prepared (count + 1)
                        case count of
                          0 -> do
                            writeIORef steering [userOf "queued during preparation"]
                            pure
                              ( Just
                                  noTurnUpdate
                                    { Luwu.Agent.Config.turnContext = Just replaced
                                    , Luwu.Agent.Config.turnMessages = Just [userOf "extra"]
                                    , Luwu.Agent.Config.turnModel = Just otherModel
                                    , Luwu.Agent.Config.turnThinkingLevel = Just High
                                    }
                              )
                          _ -> pure Nothing
                    )
              }
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "two")
      (events, messages) <- runOnce config [tool] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 2
      map (\model -> model.modelId) <$> modelsOf responses `shouldReturn` ["mock", "other"]
      contexts <- contextsOf responses
      case contexts of
        [firstRequest, secondRequest] -> do
          map roleOf firstRequest `shouldBe` ["system", "user"]
          map roleOf secondRequest `shouldBe` ["user", "user", "user"]
        other -> expectationFailure ("期望两次请求，实际是 " ++ show (length other))
      map roleOf messages `shouldBe` ["system", "user", "assistant", "toolResult", "user", "user", "assistant"]
      filter (== "turn_start") (kindsOf events) `shouldBe` ["turn_start", "turn_start"]

    it "finishTurn 收到已定稿的一轮：助手消息、工具结果，以及追加了它们之后的上下文" $ do
      seen <- newIORef Nothing
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          config = defaultLoopConfig{finishTurn = Just (\turnContext _ -> writeIORef seen (Just turnContext) >> pure (Just EndTurn))}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])])
      _ <- runOnce config [tool] [userOf "go"] responses
      seenTurn <- readIORef seen
      case seenTurn of
        Just turnContext -> do
          roleOf (MAssistant turnContext.message) `shouldBe` "assistant"
          map (\result -> result.toolCallId) turnContext.toolResults `shouldBe` ["tool-1"]
          map roleOf turnContext.context.messages `shouldBe` ["system", "user", "assistant", "toolResult"]
          map roleOf turnContext.newMessages `shouldBe` ["system", "user", "assistant", "toolResult"]
        Nothing -> expectationFailure "finishTurn 没有被调用"

    it "terminating 只改终止标记，保留工具结果的其他字段" $ do
      let result =
            (errorToolResult "not ready")
              { Luwu.Agent.Tool.details = Just (object ["reason" .= ("missing" :: Text)])
              , Luwu.Agent.Tool.structuredContent = Just (object ["retry" .= True])
              , Luwu.Agent.Tool.usage = Just emptyUsage
              }
          marked = Luwu.terminating result
      marked `shouldBe` result{Luwu.Agent.Tool.terminate = True}
      Luwu.terminating marked `shouldBe` marked

    it "一批工具的结果都要求停下时，循环在本批之后停下" $ do
      let tool = customTool "echo" (\params _ -> pure (Luwu.terminating (toolResult [mkText params.value])))
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"]), ("tool-2", "echo", [pair "value" "b"])] <> replies "never")
      (_, messages) <- runOnce defaultLoopConfig [tool] [userOf "go"] responses
      toolResultsOf messages `shouldBe` [("tool-1", "a", False), ("tool-2", "b", False)]
      requestCountOf responses `shouldReturn` 1

    it "被拦截的调用都要求停下时，循环停下" $ do
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          config = defaultLoopConfig{Luwu.Agent.Config.beforeToolCall = Just (\_ _ -> pure (Block (Just "Blocked by policy") True))}
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "never")
      (_, messages) <- runOnce config [tool] [userOf "go"] responses
      toolResultsOf messages `shouldBe` [("tool-1", "Blocked by policy", True)]
      requestCountOf responses `shouldReturn` 1

    it "一批里只有一部分要求停下时，循环照常继续" $ do
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          config =
            defaultLoopConfig
              { Luwu.Agent.Config.beforeToolCall =
                  Just
                    ( \hookContext _ ->
                        pure (if hookContext.toolCall.toolCallId == "first" then Block (Just "Blocked first") True else Proceed)
                    )
              }
      responses <- scripted (callsFor [("first", "echo", [pair "value" "a"]), ("second", "echo", [pair "value" "b"])] <> replies "done")
      (_, messages) <- runOnce config [tool] [userOf "go"] responses
      toolResultsOf messages `shouldBe` [("first", "Blocked first", True), ("second", "b", False)]
      requestCountOf responses `shouldReturn` 2

    it "并发的一批里只有一部分要求停下时，循环照常继续" $ do
      let tool =
            customTool
              "echo"
              ( \params _ -> do
                  let result = toolResult [mkText params.value]
                  pure (if params.value == "first" then Luwu.terminating result else result)
              )
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "first"]), ("tool-2", "echo", [pair "value" "second"])] <> replies "done")
      _ <- runOnce defaultLoopConfig [tool] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 2

    it "afterToolCall 能把一批标记为要求停下" $ do
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          config =
            defaultLoopConfig
              { Luwu.Agent.Config.afterToolCall = Just (\_ _ -> pure (Just (AfterToolCallResult Nothing Nothing Nothing Nothing Nothing (Just True))))
              }
      responses <- scripted (callsFor [("tool-1", "echo", [pair "value" "a"])] <> replies "never")
      _ <- runOnce config [tool] [userOf "go"] responses
      requestCountOf responses `shouldReturn` 1

  describe "agentLoopContinue" $ do
    it "对话记录为空时抛出异常" $ do
      responses <- scripted []
      agentLoopContinue AgentContext{messages = [], tools = []} defaultLoopConfig Nothing responses.scriptedFn
        `shouldThrow` \exception -> exception == ErrorCall "无法续跑：对话记录中没有消息"

    it "最后一条消息是助手消息时抛出异常" $ do
      responses <- scripted []
      agentLoopContinue
        AgentContext{messages = [userOf "go", MAssistant (assistantOf [])], tools = []}
        defaultLoopConfig
        Nothing
        responses.scriptedFn
        `shouldThrow` \exception -> exception == ErrorCall "无法续跑：对话记录以助手消息结束"

    it "从已有的对话记录续跑：不为已有的消息发出事件" $ do
      responses <- scripted (replies "done")
      stream <- agentLoopContinue AgentContext{messages = [userOf "go" :: Message ()], tools = []} defaultLoopConfig Nothing responses.scriptedFn
      events <- streamToList stream
      kindsOf events `shouldBe` ["agent_start", "turn_start", "request_start", "message_start", "message_end", "turn_end", "agent_end"]
      awaitResult stream `shouldReturn` [MAssistant (assistantOf [mkText "done"])]

    it "最后一条是自定义消息时也能续跑，由调用方负责它能转换成模型消息" $ do
      responses <- scripted (replies "done")
      let config = defaultLoopConfig{convertToLlm = \_ -> pure [userOf "converted"]}
      stream <-
        agentLoopContinue AgentContext{Luwu.Agent.Config.messages = [MCustom (Note "custom")], Luwu.Agent.Config.tools = []} config Nothing responses.scriptedFn
      _ <- streamToList stream
      contextsOf responses `shouldReturn` [[userOf "converted"]]

  describe "runToolCall" $ do
    let call name = Content.toolCall ("call-" <> name) name
        withValue value = KeyMap.fromList [("value", String value)]
        optionsWith tools =
          RunToolCallOptions
            { tools = tools
            , Luwu.Agent.Loop.assistantMessage = assistantOf []
            , Luwu.Agent.Loop.context = AgentContext{messages = [], tools = tools}
            , Luwu.Agent.Loop.signal = Nothing
            , onUpdate = Nothing
            , Luwu.Agent.Loop.beforeToolCall = Nothing
            , Luwu.Agent.Loop.afterToolCall = Nothing
            }
        noArguments = emptyObject

    it "校验参数、调用钩子，并把失败报告为出错的结果" $ do
      let tool = customTool "echo" (\params _ -> pure (toolResult [mkText params.value]))
          callOptions =
            (optionsWith [tool])
              { Luwu.Agent.Loop.beforeToolCall =
                  Just (\hookContext _ -> pure (if hookContext.args == object [pair "value" "blocked"] then Block (Just "nope") False else Proceed))
              }
      notFound <- runToolCall (call "missing" noArguments) callOptions
      (notFound.outcomeIsError, textOfOutcome notFound) `shouldBe` (True, "找不到工具“missing”")
      invalid <- runToolCall (call "echo" noArguments) callOptions
      (invalid.outcomeIsError, textOfOutcome invalid)
        `shouldBe` (True, "工具“echo”的参数校验失败：\n  - value：缺少必填字段")
      blockedOutcome <- runToolCall (call "echo" (withValue "blocked")) callOptions
      (blockedOutcome.outcomeIsError, textOfOutcome blockedOutcome) `shouldBe` (True, "nope")
      success <- runToolCall (call "echo" (withValue "fine")) callOptions
      (success.outcomeIsError, textOfOutcome success) `shouldBe` (False, "fine")

    it "信号先于钩子被检查" $ do
      controller <- newAbortController
      abort controller
      hookCalled <- newIORef False
      let callOptions =
            (optionsWith [someTool echoTool])
              { Luwu.Agent.Loop.signal = Just controller.signal
              , Luwu.Agent.Loop.beforeToolCall = Just (\_ _ -> writeIORef hookCalled True >> pure Proceed)
              }
      outcome <- runToolCall (call "echo" (withValue "a")) callOptions
      textOfOutcome outcome `shouldBe` "操作已中止"
      readIORef hookCalled `shouldReturn` False

    it "只用选项里的工具表查找；钩子仍看到原来的上下文" $ do
      let runTool = customTool "echo" (\_ _ -> pure (toolResult [mkText "selected"]))
          callOptions =
            (optionsWith [runTool])
              { Luwu.Agent.Loop.context = AgentContext{messages = [], tools = []}
              , Luwu.Agent.Loop.beforeToolCall = Just \invocation _ -> do
                  map someToolName invocation.context.tools `shouldBe` []
                  pure Proceed
              }
      outcome <- runToolCall (call "echo" (withValue "a")) callOptions
      textOfOutcome outcome `shouldBe` "selected"
      missing <- runToolCall (call "echo" (withValue "a")) (callOptions{Luwu.Agent.Loop.tools = [], Luwu.Agent.Loop.context = AgentContext{messages = [], tools = [runTool]}})
      (missing.outcomeIsError, textOfOutcome missing) `shouldBe` (True, "找不到工具“echo”")

    it "在工具执行期间交付部分结果，返回后忽略晚到的更新" $ do
      updates <- newIORef []
      saved <- newIORef Nothing
      let partial = toolResult [mkText "partial"]
          tool = someTool $ agentTool "echo" "echo" echoParams \_ _ _ update -> do
            writeIORef saved (Just update)
            update.sendUpdate partial
            seen <- readIORef updates
            pure (toolResult [mkText (if seen == [partial] then "delivered" else "buffered")])
          callOptions = (optionsWith [tool]){onUpdate = Just (\result -> modifyIORef' updates (result :))}
      outcome <- runToolCall (call "echo" (withValue "a")) callOptions
      textOfOutcome outcome `shouldBe` "delivered"
      afterReturn <- readIORef saved
      forM_ afterReturn (\update -> update.sendUpdate (toolResult [mkText "late"]))
      readIORef updates `shouldReturn` [partial]

    it "afterToolCall 覆盖出错标记时，结局与结果的标记一致" $ do
      let markError = AfterToolCallResult Nothing Nothing Nothing (Just True) Nothing Nothing
          callOptions =
            (optionsWith [someTool echoTool])
              { Luwu.Agent.Loop.afterToolCall = Just (\_ _ -> pure (Just markError))
              }
      outcome <- runToolCall (call "echo" (withValue "a")) callOptions
      (outcome.outcomeIsError, outcome.outcomeResult.isError) `shouldBe` (True, True)

    it "工具抛出的异常成为出错的结果" $ do
      let tool = customTool "echo" (\_ _ -> throwIO (ErrorCall "boom"))
      outcome <- runToolCall (call "echo" (withValue "a")) (optionsWith [tool])
      (outcome.outcomeIsError, textOfOutcome outcome) `shouldBe` (True, "boom")

    it "afterToolCall 能替换结构化内容；只换了内容时结构化内容被丢弃" $ do
      let structured =
            customTool "echo" (\_ _ -> pure (toolResult [mkText "raw"]){Luwu.Agent.Tool.structuredContent = Just (object ["kept" .= True])})
          replaceWith patch = (optionsWith [structured]){Luwu.Agent.Loop.afterToolCall = Just (\_ _ -> pure (Just patch))}
      dropped <-
        runToolCall
          (call "echo" (withValue "a"))
          (replaceWith (AfterToolCallResult (Just [mkText "rewritten"]) Nothing Nothing Nothing Nothing Nothing))
      (dropped.outcomeResult.details, dropped.outcomeResult.structuredContent) `shouldBe` (Nothing, Nothing)
      replaced <-
        runToolCall
          (call "echo" (withValue "a"))
          (replaceWith (AfterToolCallResult (Just [mkText "rewritten"]) Nothing (Just (object ["new" .= True])) Nothing Nothing Nothing))
      replaced.outcomeResult.structuredContent `shouldBe` Just (object ["new" .= True])

-- | 事件是转向消息的开始：内容是工具执行期间排入的那条用户消息。
isSteeringMessage :: AgentEvent c -> Bool
isSteeringMessage (MessageStart message) = case message of
  MUser user -> user.userContent == UserText "steer during a"
  _ -> False
isSteeringMessage _ = False

-- | 事件是某个工具调用的结果消息的结束。
isToolResultOf :: Text -> AgentEvent c -> Bool
isToolResultOf callId (MessageEnd (MToolResult result)) = result.toolCallId == callId
isToolResultOf _ _ = False

-- | 一个最简单的工具：接受任何参数，返回固定文字。
plainTool :: Text -> AgentTool Value
plainTool name = agentTool name name anyParams (\_ _ _ _ -> pure (toolResult [mkText name]))
