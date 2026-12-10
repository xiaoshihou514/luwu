module Luwu.Agent.AgentSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, poll, wait)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forM_, void)
import Data.Aeson (Value)
import Data.IORef
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Agent
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Loop (defaultAgentIdentity)
import Luwu.Agent.State
import Luwu.Agent.Tool
import Luwu.Ai.Abort qualified as Signal
import Luwu.Ai.Content (Content (..), mkText, mkToolCall)
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Identity (Attribution (..), ClientIdentity (..), UserAgentMode (..))
import Luwu.Ai.Json (emptyObject)
import Luwu.Ai.Message
import Luwu.Ai.Model (ThinkingLevel (..))
import Luwu.Ai.Options (SimpleStreamOptions (..))
import Luwu.Ai.Tool (Tool (..), ToolReference (..))
import Luwu.TestSupport
import Test.Hspec
import Prelude

-- | 用脚本回答新建一个智能体。
newAgentWith :: [IO AssistantMessageEventStream] -> IO (Agent (), Scripted ())
newAgentWith answers = do
  responses <- scripted answers
  agent <- newAgent ((defaultOptions unusedStream){settings = defaultSettings responses.scriptedFn})
  pure (agent, responses)

-- | 订阅事件，按先后顺序记录事件类型。
recordKinds :: Agent c -> IO (IORef [Text])
recordKinds agent = do
  seen <- newIORef []
  _ <- subscribe agent (\event _ -> modifyIORef' seen (eventKind event :))
  pure seen

-- | 到目前为止记录的事件类型，按先后顺序。
kindsSeen :: IORef [Text] -> IO [Text]
kindsSeen seen = reverse <$> readIORef seen

-- | 智能体状态里消息的角色。
rolesInState :: Agent c -> IO [Text]
rolesInState agent = map roleOfMessage . (.messages) <$> agentState agent

-- | 提供方收到的对话记录里的消息角色。
rolesOf :: [PlainMessage] -> [Text]
rolesOf = map roleOfMessage

roleOfMessage :: Message c -> Text
roleOfMessage message = maybe "?" id (standardRole message)

-- | 用户消息的文字。
userTextOf :: PlainMessage -> Text
userTextOf (MUser user) = case user.userContent of
  UserText text -> text
  UserBlocks blocks -> T.intercalate "" [block.text | TextBlock block <- blocks]
userTextOf _ = ""

-- | 助手消息里的文字。
textsOf :: AssistantMessage -> [Text]
textsOf message = [block.text | TextBlock block <- message.assistantContent]

-- | 流式响应：先发出 start 与一个部分消息，再在 @delay@ 微秒后以给定的文字结束。
slowResponse :: Int -> Text -> IO AssistantMessageEventStream
slowResponse delay finalText = do
  stream <- newAssistantMessageEventStream
  push stream (Start (assistantOf [mkText "par"]))
  _ <- async (threadDelay delay >> push stream (Done Stop (assistantOf [mkText finalText])))
  pure stream

-- | 从不调用的流函数。
unusedStream :: StreamFn
unusedStream _model _context _options = throwIO (ErrorCall "Unexpected stream call")

-- | 一个最简单的工具：接受任何参数，返回固定文字。
plainTool :: Text -> AgentTool Value
plainTool name = agentTool name name anyParams (\_ _ _ _ -> pure (toolResult [mkText name]))

spec :: Spec
spec = do
  describe "状态" $ do
    it "新建的智能体是缺省状态" $ do
      agent <- newAgent (defaultOptions unusedStream) :: IO (Agent ())
      state <- agentState agent
      state.model `shouldBe` defaultModel
      state.thinkingLevel `shouldBe` Off
      null state.tools `shouldBe` True
      null state.messages `shouldBe` True
      state.isStreaming `shouldBe` False
      state.streamingMessage `shouldBe` Nothing
      Set.null state.pendingToolCalls `shouldBe` True
      state.errorMessage `shouldBe` Nothing
      agentSystemPrompt agent `shouldReturn` ""

    it "初始状态里的系统提示词与工具成为开头的系统消息" $ do
      let initial =
            emptyInitialState
              { initialSystemPrompt = Just "You are helpful."
              , initialModel = Just mockModel
              , initialThinkingLevel = Just High
              , initialTools = Just [someTool echoTool]
              , initialMessages = Just [userOf "earlier" :: Message ()]
              }
      agent <- newAgent ((defaultOptions unusedStream){initialState = initial}) :: IO (Agent ())
      state <- agentState agent
      state.model `shouldBe` mockModel
      state.thinkingLevel `shouldBe` High
      case state.messages of
        [MSystem system, MUser _] -> do
          system.systemContent `shouldBe` PromptText "You are helpful."
          (map (\tool -> tool.name) <$> system.toolsAdded) `shouldBe` Just ["echo"]
        other -> expectationFailure ("期望系统消息在前，实际是 " ++ show (length other))
      agentSystemPrompt agent `shouldReturn` "You are helpful."

    it "对话记录已经以系统消息开头时，不再另加一条" $ do
      let initial =
            emptyInitialState
              { initialSystemPrompt = Just "ignored"
              , initialMessages = Just [systemOf "existing" :: Message ()]
              }
      agent <- newAgent ((defaultOptions unusedStream){initialState = initial}) :: IO (Agent ())
      rolesInState agent `shouldReturn` ["system"]
      agentSystemPrompt agent `shouldReturn` "existing"

    it "可以替换模型、思考强度、工具与对话记录，也可以追加消息" $ do
      agent <- newAgent (defaultOptions unusedStream) :: IO (Agent ())
      setModel agent mockModel
      setThinkingLevel agent Medium
      setTools agent [someTool echoTool]
      setMessages agent [userOf "a"]
      appendMessages agent [userOf "b"]
      state <- agentState agent
      state.model `shouldBe` mockModel
      state.thinkingLevel `shouldBe` Medium
      (someToolName <$> state.tools) `shouldBe` ["echo"]
      map roleOfMessage state.messages `shouldBe` ["user", "user"]

  describe "事件" $ do
    it "prompt 发出完整的事件序列，并把消息写进状态" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "Hi there!"])]
      seen <- recordKinds agent
      prompt agent (TextPrompt "Hello" [])
      kindsSeen seen
        `shouldReturn` [ "agent_start"
                       , "turn_start"
                       , "message_start"
                       , "message_end"
                       , "message_start"
                       , "message_end"
                       , "turn_end"
                       , "agent_end"
                       ]
      state <- agentState agent
      map roleOfMessage state.messages `shouldBe` ["user", "assistant"]
      state.isStreaming `shouldBe` False
      [text | MAssistant message <- state.messages, text <- textsOf message] `shouldBe` ["Hi there!"]

    it "流式生成期间，状态标记为正在处理并带有部分消息" $ do
      (agent, _) <- newAgentWith [slowResponse 50000 "final"]
      started <- newEmptyMVar
      snapshots <- newIORef []
      _ <- subscribe agent \event _ -> case event of
        MessageStart (MAssistant _) -> do
          putMVar started ()
          snapshot <- agentState agent
          modifyIORef' snapshots ((snapshot.isStreaming, snapshot.streamingMessage) :)
        _ -> pure ()
      run <- async (prompt agent (TextPrompt "Hello" []))
      readMVar started
      threadDelay 10000
      observed <- reverse <$> readIORef snapshots
      case observed of
        ((streaming, partial) : _) -> do
          streaming `shouldBe` True
          [text | Just (MAssistant message) <- [partial], text <- textsOf message] `shouldBe` ["par"]
        [] -> expectationFailure "没有收到 message_start"
      wait run
      final <- agentState agent
      final.isStreaming `shouldBe` False
      final.streamingMessage `shouldBe` Nothing

    it "运行以异常终止时，发出出错的助手消息与完整的事件序列" $ do
      (agent, _) <- newAgentWith [throwIO (ErrorCall "boom")]
      seen <- recordKinds agent
      prompt agent (TextPrompt "Hello" [])
      kindsSeen seen
        `shouldReturn` [ "agent_start"
                       , "turn_start"
                       , "message_start"
                       , "message_end"
                       , "message_start"
                       , "message_end"
                       , "turn_end"
                       , "agent_end"
                       ]
      state <- agentState agent
      case reverse state.messages of
        (MAssistant failure : _) -> do
          failure.stopReason `shouldBe` Failed Errored
          failure.errorMessage `shouldBe` Just "boom"
        other -> expectationFailure ("期望最后是出错的助手消息，实际是 " ++ show (length other))
      state.errorMessage `shouldBe` Just "boom"
      state.isStreaming `shouldBe` False

    it "prompt 等到 agent_end 的异步监听器完成才返回" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      started <- newEmptyMVar
      release <- newEmptyMVar
      _ <- subscribe agent \event _ -> case event of
        AgentEnd _ -> putMVar started () >> readMVar release
        _ -> pure ()
      run <- async (prompt agent (TextPrompt "Hello" []))
      readMVar started
      settled <- poll run
      settled `shouldSatisfy` isNothing
      putMVar release ()
      wait run

    it "waitForIdle 等当前运行连同它的监听器一起结束" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      started <- newEmptyMVar
      release <- newEmptyMVar
      _ <- subscribe agent \event _ -> case event of
        AgentEnd _ -> putMVar started () >> readMVar release
        _ -> pure ()
      run <- async (prompt agent (TextPrompt "Hello" []))
      readMVar started
      idle <- async (waitForIdle agent)
      idleSettled <- poll idle
      idleSettled `shouldSatisfy` isNothing
      putMVar release ()
      wait idle
      wait run
      -- 没有运行时立即返回。
      waitForIdle agent `shouldReturn` ()

    it "中止当前运行：流函数收到中止信号后以失败结束，之后还能继续运行" $ do
      calls <- newIORef (0 :: Int)
      let respond _model _context options = do
            count <- atomicModifyIORef' calls (\call -> (call + 1, call))
            case count of
              0 -> do
                stream <- newAssistantMessageEventStream
                push stream (Start (assistantOf []))
                forM_ options.signal \signal ->
                  void
                    ( Signal.onAbort
                        signal
                        ( push
                            stream
                            ( Error
                                Aborted
                                (assistantWith (Failed Aborted) [mkText "stopped"])
                                  { Luwu.Ai.Message.errorMessage = Just "aborted by user"
                                  }
                            )
                        )
                    )
                pure stream
              _ -> doneWith (assistantOf [mkText "next"])
      agent <- newAgent (defaultOptions respond) :: IO (Agent ())
      seen <- recordKinds agent
      run <- async (prompt agent (TextPrompt "Hello" []))
      threadDelay 20000
      abort agent
      wait run
      kindsSeen seen
        `shouldReturn` [ "agent_start"
                       , "turn_start"
                       , "message_start"
                       , "message_end"
                       , "message_start"
                       , "message_end"
                       , "turn_end"
                       , "agent_end"
                       ]
      state <- agentState agent
      state.errorMessage `shouldBe` Just "aborted by user"
      prompt agent (TextPrompt "again" [])
      rolesInState agent `shouldReturn` ["user", "assistant", "user", "assistant"]
      readIORef calls `shouldReturn` 2

    it "传给监听器的是当前运行的中止信号；没有运行时没有信号" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      signals <- newIORef []
      _ <- subscribe agent (\_ signal -> modifyIORef' signals (signal :))
      prompt agent (TextPrompt "Hello" [])
      recorded <- reverse <$> readIORef signals
      case recorded of
        (firstSignal : _) -> Signal.isAborted firstSignal `shouldReturn` False
        [] -> expectationFailure "没有收到事件"
      (isNothing <$> agentSignal agent) `shouldReturn` True

  describe "正忙时" $ do
    it "再次提示、续跑或重置都会被拒绝，运行照常完成" $ do
      (agent, _) <- newAgentWith [slowResponse 50000 "done"]
      run <- async (prompt agent (TextPrompt "Hello" []))
      threadDelay 10000
      second <- try (prompt agent (TextPrompt "again" []))
      continueAttempt <- try (continueRun agent)
      resetAttempt <- try (reset agent)
      let busy expected = \exception -> exception == AgentBusy expected
      (second :: Either AgentError ())
        `shouldSatisfy` either
          (busy "Agent is already processing a prompt. Use steer() or followUp() to queue messages, or wait for completion.")
          (const False)
      (continueAttempt :: Either AgentError ())
        `shouldSatisfy` either (busy "Agent is already processing. Wait for completion before continuing.") (const False)
      (resetAttempt :: Either AgentError ())
        `shouldSatisfy` either (busy "Agent is already processing. Wait for completion before resetting.") (const False)
      wait run
      rolesInState agent `shouldReturn` ["user", "assistant"]
      state <- agentState agent
      state.isStreaming `shouldBe` False
      (isNothing <$> agentSignal agent) `shouldReturn` True

  describe "续跑" $ do
    it "对话记录为空时无从续跑" $ do
      agent <- newAgent (defaultOptions unusedStream) :: IO (Agent ())
      continueRun agent `shouldThrow` \exception -> exception == NoMessagesToContinueFrom

    it "最后一条是助手消息且没有排队的消息时，不能续跑" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      prompt agent (TextPrompt "Hello" [])
      continueRun agent `shouldThrow` \exception -> exception == CannotContinueFromAssistant

    it "最后一条是助手消息时，用排队的追加消息代替，并且只请求一次" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"]), doneWith (assistantOf [mkText "followed up"])]
      prompt agent (TextPrompt "Hello" [])
      followUp agent (userOf "queued follow-up")
      setFollowUpMode agent DrainAll
      continueRun agent
      rolesInState agent `shouldReturn` ["user", "assistant", "user", "assistant"]
      requestCountOf responses `shouldReturn` 2

    it "最后一条是用户消息时直接续跑，不为已有的消息发出事件" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      prompt agent (TextPrompt "Hello" [])
      setMessages agent [userOf "pending question"]
      seen <- recordKinds agent
      continueRun agent
      kindsSeen seen
        `shouldReturn` ["agent_start", "turn_start", "message_start", "message_end", "turn_end", "agent_end"]
      contexts <- contextsOf responses
      case contexts of
        [_firstRequest, continuationRequest] -> continuationRequest `shouldBe` [userOf "pending question"]
        other -> expectationFailure ("期望两次请求，实际是 " ++ show (length other))

  describe "转向消息与追加消息" $ do
    it "排入、预览、清除，以及一次一条的模式" $ do
      agent <- newAgent (defaultOptions unusedStream) :: IO (Agent ())
      hasQueuedMessages agent `shouldReturn` False
      steer agent (userOf "s1")
      steer agent (userOf "s2")
      followUp agent (userOf "f1")
      hasQueuedMessages agent `shouldReturn` True
      peekQueuedMessages agent `shouldReturn` [userOf "s1"]
      setSteeringMode agent DrainAll
      peekQueuedMessages agent `shouldReturn` [userOf "s1", userOf "s2"]
      clearSteeringQueue agent
      peekQueuedMessages agent `shouldReturn` [userOf "f1"]
      clearAllQueues agent
      hasQueuedMessages agent `shouldReturn` False
      getSteeringMode agent `shouldReturn` DrainAll
      getFollowUpMode agent `shouldReturn` OneAtATime

    it "运行开始前排入的转向消息，在第一次请求之前注入对话" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "one"])]
      steer agent (userOf "steered")
      prompt agent (TextPrompt "Hello" [])
      rolesInState agent `shouldReturn` ["user", "user", "assistant"]
      contexts <- contextsOf responses
      case contexts of
        [request] -> map userTextOf request `shouldBe` ["Hello", "steered"]
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

  describe "reset" $ do
    it "保留重放后的提示词与工具声明，清掉其余消息与队列" $ do
      let initial =
            emptyInitialState
              { initialSystemPrompt = Just "You are helpful."
              , initialTools = Just [someTool echoTool]
              }
      agent <- newAgent ((defaultOptions unusedStream){initialState = initial}) :: IO (Agent ())
      appendMessages agent [userOf "a", MAssistant (assistantOf [mkText "b"])]
      steer agent (userOf "s")
      reset agent
      state <- agentState agent
      case state.messages of
        [MSystem system] -> do
          agentSystemPrompt agent `shouldReturn` "You are helpful."
          (map (\tool -> tool.name) <$> system.toolsAdded) `shouldBe` Just ["echo"]
        other -> expectationFailure ("期望只剩系统消息，实际是 " ++ show (length other))
      hasQueuedMessages agent `shouldReturn` False

  describe "请求" $ do
    it "把流选项转给流函数：缺省身份、会话标识、思考强度与当前运行的中止信号" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      setSessionId agent (Just "session-1")
      setThinkingLevel agent Medium
      prompt agent (TextPrompt "Hello" [])
      optionsList <- optionsOf responses
      case optionsList of
        [options] -> do
          options.identity `shouldBe` Just defaultAgentIdentity
          options.sessionId `shouldBe` Just "session-1"
          options.reasoning `shouldBe` Just Medium
          case options.signal of
            Just signal -> Signal.isAborted signal `shouldReturn` False
            Nothing -> expectationFailure "没有收到中止信号"
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "设置里的身份逐字段覆盖缺省身份" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      setIdentity agent (Just ClientIdentity{userAgent = Just Short, attribution = Just NoAttribution, version = Nothing})
      prompt agent (TextPrompt "Hello" [])
      optionsList <- optionsOf responses
      case optionsList of
        [options] ->
          options.identity
            `shouldBe` Just ClientIdentity{userAgent = Just Short, attribution = Just NoAttribution, version = Nothing}
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "可执行的工具集变了，下一次请求之前向模型宣告差异" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "one"]), doneWith (assistantOf [mkText "two"])]
      setTools agent [someTool echoTool]
      prompt agent (TextPrompt "Hello" [])
      setTools agent [someTool (plainTool "second")]
      prompt agent (TextPrompt "again" [])
      contexts <- contextsOf responses
      case contexts of
        [firstRequest, secondRequest] -> do
          rolesOf firstRequest `shouldBe` ["system", "user"]
          rolesOf secondRequest `shouldBe` ["system", "user", "assistant", "system", "user"]
          case secondRequest of
            [_, _, _, MSystem update, _] -> do
              (map (\tool -> tool.name) <$> update.toolsAdded) `shouldBe` Just ["second"]
              (map (\reference -> reference.name) <$> update.toolsRemoved) `shouldBe` Just ["echo"]
            other -> expectationFailure ("期望五条消息，实际是 " ++ show (length other))
        other -> expectationFailure ("期望两次请求，实际是 " ++ show (length other))

    it "工具结算之后的进度报告被忽略" $ do
      lateReport <- newIORef Nothing
      let tool =
            someTool
              ( agentTool
                  "echo"
                  "echo"
                  anyParams
                  (\_ _ _ (ToolUpdate report) -> writeIORef lateReport (Just report) >> pure (toolResult [mkText "done"]))
              )
          echoCall = mkToolCall (Content.toolCall "tool-1" "echo" emptyObject)
      (agent, _) <- newAgentWith [doneWith (assistantWith (Completed ToolUse) [echoCall]), doneWith (assistantOf [mkText "two"])]
      setTools agent [tool]
      setAfterToolCall
        agent
        ( Just
            ( \_ _ -> do
                report <- readIORef lateReport
                forM_ report (\notify -> notify (toolResult [mkText "late"]))
                pure Nothing
            )
        )
      seen <- recordKinds agent
      prompt agent (TextPrompt "Hello" [])
      kinds <- kindsSeen seen
      kinds `shouldSatisfy` elem "tool_execution_end"
      kinds `shouldSatisfy` not . elem "tool_execution_update"
      -- 工具自己报告的进度在结算之前发出，照常交付。
      rolesInState agent `shouldReturn` ["system", "user", "assistant", "toolResult", "assistant"]
