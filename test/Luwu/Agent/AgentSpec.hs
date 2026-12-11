module Luwu.Agent.AgentSpec (spec) where

import Control.Concurrent.Async (AsyncCancelled (..), async, cancel, poll, wait, withAsync)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forM_, void, when)
import Data.Aeson (Value, object, (.=))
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
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Tool (Tool (..), ToolReference (..))
import Luwu.Ai.Transcript (TranscriptContext (messages), getCurrentSystemMessage)
import Luwu.TestSupport
import System.Timeout (timeout)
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

-- | 从不调用的流函数。
unusedStream :: StreamFn
unusedStream _model _context _options = throwIO (ErrorCall "Unexpected stream call")

-- | 一个最简单的工具：接受任何参数，返回固定文字。
plainTool :: Text -> AgentTool Value
plainTool name = agentTool name name anyParams (\_ _ _ _ -> pure (toolResult [mkText name]))

isSystemMessage :: Message c -> Bool
isSystemMessage MSystem{} = True
isSystemMessage _ = False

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
      gate <- newEmptyMVar
      (agent, _) <- newAgentWith [gatedResponse gate "final"]
      started <- newEmptyMVar
      _ <- subscribe agent \event _ -> case event of
        MessageStart (MAssistant _) -> void (tryPutMVar started ())
        _ -> pure ()
      run <- async (prompt agent (TextPrompt "Hello" []))
      readMVar started
      -- 流停在闸门上，完成之前状态不会变。
      snapshot <- agentState agent
      snapshot.isStreaming `shouldBe` True
      [text | Just (MAssistant message) <- [snapshot.streamingMessage], text <- textsOf message] `shouldBe` ["par"]
      putMVar gate ()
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

    it "取消卡在 agent_end 监听器上的运行后，清掉运行状态并可以再次提示" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "first"]), doneWith (assistantOf [mkText "second"])]
      listenerStarted <- newEmptyMVar
      releaseListener <- newEmptyMVar
      unsubscribe <- subscribe agent \event _ -> case event of
        AgentEnd _ -> putMVar listenerStarted () >> takeMVar releaseListener
        _ -> pure ()
      withAsync (prompt agent (TextPrompt "first" [])) \run -> do
        timeout 5_000_000 (readMVar listenerStarted) `shouldReturn` Just ()
        ((.isStreaming) <$> agentState agent) `shouldReturn` True
        cancel run
        wait run `shouldThrow` \AsyncCancelled -> True
      timeout 5_000_000 (waitForIdle agent) `shouldReturn` Just ()
      (isNothing <$> agentSignal agent) `shouldReturn` True
      state <- agentState agent
      state.isStreaming `shouldBe` False
      state.streamingMessage `shouldBe` Nothing
      state.pendingToolCalls `shouldBe` Set.empty
      unsubscribe
      prompt agent (TextPrompt "second" [])
      rolesInState agent `shouldReturn` ["user", "assistant", "user", "assistant"]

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
      setRequestOptions agent defaultAgentRequestOptions{requestTimeoutMs = Just 5000}
      seen <- recordKinds agent
      started <- newEmptyMVar
      _ <- subscribe agent \event _ -> when (eventKind event == "message_start") (void (tryPutMVar started ()))
      run <- async (prompt agent (TextPrompt "Hello" []))
      -- 流函数已经登记了中止回调，流停在那里等着被中止。
      readMVar started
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
      gate <- newEmptyMVar
      (agent, _) <- newAgentWith [gatedResponse gate "done"]
      started <- newEmptyMVar
      _ <- subscribe agent \event _ -> when (eventKind event == "message_start") (void (tryPutMVar started ()))
      run <- async (prompt agent (TextPrompt "Hello" []))
      -- 流函数卡在闸门上，运行一定还在进行。
      readMVar started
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
      putMVar gate ()
      wait run
      rolesInState agent `shouldReturn` ["user", "assistant"]
      state <- agentState agent
      state.isStreaming `shouldBe` False
      (isNothing <$> agentSignal agent) `shouldReturn` True

  describe "续跑" $ do
    it "对话记录为空时无从续跑" $ do
      agent <- newAgent (defaultOptions unusedStream) :: IO (Agent ())
      continueRun agent `shouldThrow` \exception -> exception == NoMessagesToContinueFrom

    it "两次续跑争用同一个运行权，被拒绝的一次不拿走排队消息" $ do
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "first"]), doneWith (assistantOf [mkText "second"])]
      setMessages agent [userOf "previous", MAssistant (assistantOf [mkText "done"])]
      steer agent (userOf "first steering")
      steer agent (userOf "second steering")
      launch <- newEmptyMVar
      started <- newEmptyMVar
      release <- newEmptyMVar
      rejected <- newEmptyMVar
      _ <- subscribe agent \event _ -> case event of
        AgentStart -> void (tryPutMVar started ()) >> readMVar release
        _ -> pure ()
      let attempt = do
            readMVar launch
            try @AgentError (continueRun agent) >>= either (putMVar rejected) pure
      withAsync attempt \first -> withAsync attempt \second -> do
        putMVar launch ()
        timeout 5_000_000 (readMVar started) `shouldReturn` Just ()
        timeout 5_000_000 (readMVar rejected)
          `shouldReturn` Just (AgentBusy "Agent is already processing. Wait for completion before continuing.")
        peekQueuedMessages agent `shouldReturn` [userOf "second steering"]
        putMVar release ()
        wait first
        wait second
      requests <- contextsOf responses
      [[userTextOf message | message@MUser{} <- request] | request <- requests]
        `shouldBe` [["previous", "first steering"], ["previous", "first steering", "second steering"]]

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
      agentRequestOptions agent `shouldReturn` defaultAgentRequestOptions
      setSessionId agent (Just "session-1")
      setThinkingLevel agent Medium
      prompt agent (TextPrompt "Hello" [])
      optionsList <- optionsOf responses
      case optionsList of
        [options] -> do
          options.identity `shouldBe` Just defaultAgentIdentity
          options.sessionId `shouldBe` Just "session-1"
          options.reasoning `shouldBe` Just Medium
          (options.maxTokens, options.temperature, options.timeoutMs, options.maxRetries)
            `shouldBe` (Nothing, Nothing, Nothing, Nothing)
          case options.signal of
            Just signal -> Signal.isAborted signal `shouldReturn` False
            Nothing -> expectationFailure "没有收到中止信号"
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "初始请求选项用于同一次运行的每轮，替换和清除只影响之后的运行" $ do
      let initial = AgentRequestOptions (Just 900) (Just 0.25) (Just 7000) (Just 0)
          later = defaultAgentRequestOptions{requestMaxRetries = Just 2}
          toolCall = doneWith (assistantWith (Completed ToolUse) [toolCallOf "tool-1" "noop" []])
          reply = doneWith (assistantOf [mkText "done"])
      responses <- scripted [toolCall, reply, reply, reply]
      agent <- newAgentWithRequestOptions initial (defaultOptions responses.scriptedFn) :: IO (Agent ())
      agentRequestOptions agent `shouldReturn` initial
      setTools agent [someTool (plainTool "noop")]
      setMaxRetryDelayMs agent (Just 1200)
      keys <- newIORef [Just "key-1", Just "key-2", Nothing, Just "key-4"]
      setGetApiKey agent $ Just \_ -> atomicModifyIORef' keys \case
        [] -> ([], Nothing)
        key : rest -> (rest, key)
      setFinishTurn agent (Just (\_ _ -> setRequestOptions agent later >> pure Nothing))
      prompt agent (TextPrompt "first run" [])
      agentRequestOptions agent `shouldReturn` later
      reset agent
      agentRequestOptions agent `shouldReturn` later
      prompt agent (TextPrompt "after reset" [])
      setRequestOptions agent defaultAgentRequestOptions
      prompt agent (TextPrompt "after clearing" [])
      optionsList <- optionsOf responses
      [ (opts.maxTokens, opts.temperature, opts.timeoutMs, opts.maxRetries, opts.maxRetryDelayMs, opts.apiKey)
        | opts <- optionsList
        ]
        `shouldBe` [ (Just 900, Just 0.25, Just 7000, Just 0, Just 1200, Just "key-1")
                   , (Just 900, Just 0.25, Just 7000, Just 0, Just 1200, Just "key-2")
                   , (Nothing, Nothing, Nothing, Just 2, Just 1200, Nothing)
                   , (Nothing, Nothing, Nothing, Nothing, Just 1200, Just "key-4")
                   ]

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

    it "工具变化并入待发的系统消息，而不是另插一条" $ do
      let pendingSystem =
            MSystem
              SystemMessage
                { systemContent = PromptText ""
                , sections = Just (SectionUpdates [("skills", Just "<skills>x</skills>")])
                , toolsAdded = Nothing
                , toolsRemoved = Nothing
                , timestamp = Timestamp 1
                }
      responses <- scripted [doneWith (assistantOf [mkText "done"])]
      agent <-
        newAgent
          ((defaultOptions responses.scriptedFn){initialState = emptyInitialState{initialSystemPrompt = Just "You are helpful."}}) ::
          IO (Agent ())
      setTools agent [someTool (plainTool "echo")]
      prompt agent (MessageBatch [pendingSystem :: Message (), userOf "hi"])
      state <- agentState agent
      case state.messages of
        [_initial, MSystem merged, MUser _, MAssistant _] -> do
          merged.sections `shouldBe` Just (SectionUpdates [("skills", Just "<skills>x</skills>")])
          (map (\declaration -> declaration.name) <$> merged.toolsAdded) `shouldBe` Just ["echo"]
          merged.toolsRemoved `shouldBe` Nothing
        other -> expectationFailure ("期望四条消息，实际是 " ++ show (length other))
      contexts <- contextsOf responses
      case contexts of
        [request] -> length (filter isSystemMessage request) `shouldBe` 2
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "待发的工具声明被改写成与可执行工具集一致" $ do
      -- 待发的消息声称加上 second、去掉 first，但可执行的工具集仍然是 first：以可执行的工具集为准。
      let pendingSystem =
            MSystem
              SystemMessage
                { systemContent = PromptText ""
                , sections = Just (SectionUpdates [("note", Just "<note>x</note>")])
                , toolsAdded = Just [someToolDeclaration (someTool (plainTool "second"))]
                , toolsRemoved = Just [ToolReference "first"]
                , timestamp = Timestamp 1
                }
      responses <- scripted [doneWith (assistantOf [mkText "done"])]
      agent <-
        newAgent
          ( (defaultOptions responses.scriptedFn)
              { initialState =
                  emptyInitialState
                    { initialSystemPrompt = Just "You are helpful."
                    , initialTools = Just [someTool (plainTool "first")]
                    }
              }
          ) ::
          IO (Agent ())
      prompt agent (MessageBatch [pendingSystem :: Message (), userOf "hi"])
      state <- agentState agent
      case state.messages of
        [_initial, MSystem rewritten, _user, _assistant] -> do
          rewritten.toolsAdded `shouldBe` Nothing
          rewritten.toolsRemoved `shouldBe` Nothing
          rewritten.sections `shouldBe` Just (SectionUpdates [("note", Just "<note>x</note>")])
        other -> expectationFailure ("期望四条消息，实际是 " ++ show (length other))
      case getCurrentSystemMessage state.messages of
        Just current -> (map (\declaration -> declaration.name) <$> current.toolsAdded) `shouldBe` Just ["first"]
        Nothing -> expectationFailure "对话记录里没有系统消息"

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

  describe "每次运行的轮数上限" $ do
    it "只计实际模型轮，达到上限仍执行工具；续跑重新计数" $ do
      let toolTurn callId = doneWith (assistantWith (Completed ToolUse) [toolCallOf callId "noop" []])
          oldAssistant = MAssistant (assistantOf [mkText "old reply"])
          injected = MAssistant (assistantOf [mkText "injected reply"])
      (agent, responses) <- newAgentWith (map toolTurn ["1", "2", "3", "4"])
      setMessages agent [userOf "old question", oldAssistant]
      setTools agent [someTool (plainTool "noop")]
      setTurnLimit agent (Just 2)
      prompt agent (MessageBatch [userOf "injected question", injected, userOf "new question"])
      requestCountOf responses `shouldReturn` 2
      first <- agentState agent
      toolResultsOf first.messages `shouldBe` [("1", "noop", False), ("2", "noop", False)]
      first.errorMessage `shouldBe` Nothing
      continueRun agent
      requestCountOf responses `shouldReturn` 4
      second <- agentState agent
      toolResultsOf second.messages
        `shouldBe` [("1", "noop", False), ("2", "noop", False), ("3", "noop", False), ("4", "noop", False)]
      second.errorMessage `shouldBe` Nothing

    forM_ [minBound, 0, 1] \limit ->
      it ("上限 " <> show (limit :: Int) <> " 按一轮处理，仍执行收尾钩子且不消费队列") $ do
        (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
        setTurnLimit agent (Just limit)
        setFinishTurn agent $ Just \_ _ -> do
          steer agent (userOf "steering")
          followUp agent (userOf "follow-up")
          pure (Just ContinueTurn)
        prompt agent (TextPrompt "start" [])
        requestCountOf responses `shouldReturn` 1
        peekQueuedMessages agent `shouldReturn` [userOf "steering"]
        clearSteeringQueue agent
        peekQueuedMessages agent `shouldReturn` [userOf "follow-up"]

    it "运行期间的改动留给下一次运行，重置不清除上限，Nothing 关闭上限" $ do
      let reply text = doneWith (assistantOf [mkText text])
      (agent, responses) <- newAgentWith (map reply ["change", "continue", "continue", "continue", "stop"])
      setTurnLimit agent (Just 2)
      setFinishTurn agent $ Just \turn _ -> case textsOf turn.message of
        ["change"] -> setTurnLimit agent (Just 1) >> pure (Just ContinueTurn)
        ["continue"] -> pure (Just ContinueTurn)
        _ -> pure Nothing
      prompt agent (TextPrompt "keep original limit" [])
      requestCountOf responses `shouldReturn` 2
      reset agent
      prompt agent (TextPrompt "after reset" [])
      requestCountOf responses `shouldReturn` 3
      setTurnLimit agent Nothing
      prompt agent (TextPrompt "after disabling limit" [])
      requestCountOf responses `shouldReturn` 5
      ((.errorMessage) <$> agentState agent) `shouldReturn` Nothing

    it "未达上限时，收尾钩子可以提前结束，模型自然收尾也不会被迫继续" $ do
      let toolCall = doneWith (assistantWith (Completed ToolUse) [toolCallOf "tool-1" "noop" []])
      (agent, responses) <- newAgentWith [doneWith (assistantOf [mkText "done"]), toolCall]
      setTools agent [someTool (plainTool "noop")]
      setTurnLimit agent (Just 3)
      prompt agent (TextPrompt "natural stop" [])
      requestCountOf responses `shouldReturn` 1
      setFinishTurn agent (Just (\_ _ -> pure (Just EndTurn)))
      prompt agent (TextPrompt "early stop" [])
      requestCountOf responses `shouldReturn` 2
      ((.errorMessage) <$> agentState agent) `shouldReturn` Nothing

  describe "钩子与选项的转发" $ do
    it "finishTurn 经 Agent 的设置转发时，带着当前运行的中止信号与这一轮的上下文" $ do
      seen <- newIORef Nothing
      let noopCall = mkToolCall (Content.toolCall "tool-1" "noop" emptyObject)
      responses <-
        scripted
          [doneWith (assistantWith (Completed ToolUse) [noopCall]), doneWith (assistantOf [mkText "should not run"])]
      agent <-
        newAgent
          ( (defaultOptions responses.scriptedFn)
              { initialState = emptyInitialState{initialTools = Just [someTool (plainTool "noop")]}
              }
          ) ::
          IO (Agent ())
      setFinishTurn
        agent
        ( Just
            ( \turnContext signal -> do
                aborted <- Signal.isAborted signal
                writeIORef seen (Just (aborted, map roleOfMessage turnContext.context.messages))
                pure (Just EndTurn)
            )
        )
      prompt agent (TextPrompt "start" [])
      observed <- readIORef seen
      case observed of
        Just (aborted, roles) -> do
          aborted `shouldBe` False
          roles `shouldBe` ["system", "user", "assistant", "toolResult"]
        Nothing -> expectationFailure "finishTurn 没有被调用"
      requestCountOf responses `shouldReturn` 1

    it "旧式的 prepareNextTurn 回调收到当前运行的中止信号" $ do
      signals <- newIORef []
      let noopCall = mkToolCall (Content.toolCall "tool-1" "noop" emptyObject)
      responses <-
        scripted
          [doneWith (assistantWith (Completed ToolUse) [noopCall]), doneWith (assistantOf [mkText "done"])]
      agent <-
        newAgent
          ( (defaultOptions responses.scriptedFn)
              { initialState = emptyInitialState{initialTools = Just [someTool (plainTool "noop")]}
              }
          ) ::
          IO (Agent ())
      setPrepareNextTurn
        agent
        (Just (\signal -> modifyIORef' signals (maybe False (const True) signal :) >> pure Nothing))
      prompt agent (TextPrompt "start" [])
      -- 回调收到的是一个中止信号，而不是 Nothing。
      readIORef signals `shouldReturn` [True]
      requestCountOf responses `shouldReturn` 2

    it "把提供方事件的观察者经流选项转给流函数" $ do
      providerEvents <- newIORef []
      let streamFn model _context options = do
            forM_ options.onProviderStreamEvent \notify ->
              notify (object ["request_cost" .= (0.01 :: Double)]) model
            doneWith (assistantOf [mkText "ok"])
      agent <- newAgent (defaultOptions streamFn) :: IO (Agent ())
      setOnProviderStreamEvent agent (Just (\value _model -> modifyIORef' providerEvents (value :)))
      prompt agent (TextPrompt "hello" [])
      readIORef providerEvents `shouldReturn` [object ["request_cost" .= (0.01 :: Double)]]

  describe "运行结束时的队列" $ do
    it "从非助手消息的末尾续跑时，转向消息先于追加消息注入" $ do
      requests <- newIORef []
      let streamFn _model providerContext _options = do
            modifyIORef' requests (userTextsOf providerContext :)
            doneWith (assistantOf [mkText "done"])
      agent <-
        newAgent
          ( (defaultOptions streamFn)
              { initialState = emptyInitialState{initialMessages = Just [userOf "existing" :: Message ()]}
              }
          ) ::
          IO (Agent ())
      steer agent (userOf "steering")
      followUp agent (userOf "follow-up")
      continueRun agent
      seen <- reverse <$> readIORef requests
      case seen of
        [firstRequest, secondRequest] -> do
          firstRequest `shouldSatisfy` elem "steering"
          firstRequest `shouldSatisfy` not . elem "follow-up"
          secondRequest `shouldSatisfy` elem "follow-up"
        other -> expectationFailure ("期望两次请求，实际是 " ++ show (length other))

    it "finishTurn 结束运行时，运行期间排入的队列原样保留" $ do
      (agent, _) <- newAgentWith [doneWith (assistantOf [mkText "done"])]
      setFinishTurn agent (Just (\_ _ -> pure (Just EndTurn)))
      followUp agent (userOf "follow-up")
      _ <- steerWhenAssistantEnds agent (userOf "steering")
      prompt agent (TextPrompt "start" [])
      peekQueuedMessages agent `shouldReturn` [userOf "steering"]
      clearSteeringQueue agent
      peekQueuedMessages agent `shouldReturn` [userOf "follow-up"]

    forM_ [(Errored, "出错"), (Aborted, "被中止")] \(reason, name) ->
      it (name <> "的响应让运行结束时，队列原样保留，即使 finishTurn 要求继续") $ do
        (agent, responses) <- newAgentWith [failsWith reason (assistantWith (Failed reason) [mkText "boom"])]
        setFinishTurn agent (Just (\_ _ -> pure (Just ContinueTurn)))
        followUp agent (userOf "follow-up")
        _ <- steerWhenAssistantEnds agent (userOf "steering")
        prompt agent (TextPrompt "start" [])
        requestCountOf responses `shouldReturn` 1
        peekQueuedMessages agent `shouldReturn` [userOf "steering"]
        clearSteeringQueue agent
        peekQueuedMessages agent `shouldReturn` [userOf "follow-up"]

-- | 订阅事件：助手消息发出之后排入一条转向消息。返回撤销订阅的动作。
steerWhenAssistantEnds :: Agent c -> Message c -> IO (IO ())
steerWhenAssistantEnds agent message =
  subscribe agent \event _ -> case event of
    MessageEnd (MAssistant _) -> steer agent message
    _ -> pure ()

-- | 提供方收到的对话记录里，用户消息的文字。
userTextsOf :: TranscriptContext -> [Text]
userTextsOf transcript =
  [text | MUser user <- transcript.messages, UserText text <- [user.userContent]]
