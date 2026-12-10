{- | 智能体循环：从提示出发，向模型请求、执行工具、注入排队的消息，直到没有更多事情可做。

循环全程使用带自定义消息类型的 'Message'，只在调用模型之前经 @convertToLlm@ 转成模型能理解的消息。
对应上游的 agent-loop.ts。
-}
module Luwu.Agent.Loop (
  -- * 流式接口
  agentLoop,
  agentLoopContinue,

  -- * 直接运行
  runAgentLoop,
  runAgentLoopContinue,

  -- * 单独运行一次工具调用
  RunToolCallOptions (..),
  runToolCall,
  AgentToolCallOutcome (..),

  -- * 请求标识
  defaultAgentIdentity,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (async, mapConcurrently)
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..))
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, findIndex)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Runtime
import Luwu.Agent.State (defaultModel)
import Luwu.Agent.Tool
import Luwu.Ai.Abort
import Luwu.Ai.Content (Content (..), ToolCall (..))
import Luwu.Ai.Event (AssistantMessageEvent (..), eventMessage)
import Luwu.Ai.EventStream
import Luwu.Ai.Identity (Attribution (..), ClientIdentity (..), mergeClientIdentity, piAttribution)
import Luwu.Ai.Message
import Luwu.Ai.Model (Model (..), ThinkingLevel (..))
import Luwu.Ai.Options (SimpleStreamOptions (..))
import Luwu.Ai.Time (Milliseconds, currentTimestamp, monotonicMilliseconds)
import Luwu.Ai.Transcript (Context (..), ToolStateChanges (..), getCurrentTools, getToolStateChanges, normalizeContext)
import Prelude

--------------------------------------------------------------------------------
-- 请求标识
--------------------------------------------------------------------------------

{- | 智能体循环请求的标识：归属到 pi 的提供方标头。'AgentLoopConfig' 的 @identity@ 逐字段覆盖它；
传 @Just NoAttribution@ 则不发归属标头。
-}
defaultAgentIdentity :: ClientIdentity
defaultAgentIdentity =
  ClientIdentity{userAgent = Nothing, attribution = Just (Attribution piAttribution), version = Nothing}

--------------------------------------------------------------------------------
-- 流式接口
--------------------------------------------------------------------------------

-- | 智能体事件流的结束规则：@agent_end@ 是结束事件，它携带这次运行产生的消息。
agentEventSpec :: EventSpec (AgentEvent c) [Message c]
agentEventSpec =
  EventSpec
    { isComplete = \case
        AgentEnd _ -> True
        _ -> False
    , -- 只在 isComplete 为 True 时调用。
      extractResult = \case
        AgentEnd messages -> messages
        _ -> []
    , onPush = pure
    , onClose = pure
    }

{- | 启动智能体循环并在后台运行，立即返回它的事件流；@awaitResult@ 等到这次运行产生的消息。

这个流只供观察：保持事件的顺序，但不会等你的事件处理完成，后面的阶段就继续推进。
需要消息处理成为工具预检之前的屏障时，用 "Luwu.Agent" 的 Agent。
循环以异常终止时，事件取完后由 'next' 与 'awaitResult' 把异常抛给消费者。
-}
agentLoop ::
  [Message c] ->
  AgentContext c ->
  AgentLoopConfig c ->
  Maybe AbortSignal ->
  StreamFn ->
  IO (EventStream (AgentEvent c) [Message c])
agentLoop prompts context config signal streamFn = do
  stream <- newEventStream agentEventSpec
  launch stream (runAgentLoop prompts context config (push stream) signal streamFn)
  pure stream

{- | 从当前的上下文继续智能体循环，不加入新的消息；用于重试。

上下文为空、或最后一条消息是助手消息时抛出异常：助手消息不能直接发给模型。
-}
agentLoopContinue ::
  AgentContext c ->
  AgentLoopConfig c ->
  Maybe AbortSignal ->
  StreamFn ->
  IO (EventStream (AgentEvent c) [Message c])
agentLoopContinue context config signal streamFn = do
  ensureContinuable context
  stream <- newEventStream agentEventSpec
  launch stream (runAgentLoopContinue context config (push stream) signal streamFn)
  pure stream

-- | 在后台线程里运行循环：正常结束时用产生的消息了结流，异常终止时把异常交给消费者。
launch :: EventStream (AgentEvent c) [Message c] -> IO [Message c] -> IO ()
launch stream action = do
  _worker <-
    async $ do
      outcome <- try action
      either (failWith stream) (close stream . Just) outcome
  pure ()

--------------------------------------------------------------------------------
-- 直接运行
--------------------------------------------------------------------------------

{- | 启动智能体循环，处理一条新的提示消息。
提示加入上下文，并为它发出事件；返回这次运行产生的消息。

没有给出中止信号时循环自己建一个（永远不会触发），工具与钩子总是拿得到信号。
-}
runAgentLoop ::
  [Message c] ->
  AgentContext c ->
  AgentLoopConfig c ->
  AgentEventSink c ->
  Maybe AbortSignal ->
  StreamFn ->
  IO [Message c]
runAgentLoop prompts context config emit externalSignal streamFn = do
  controller <- newAbortController
  -- 提示之前可能需要向模型宣告工具的变化。
  initialMessages <- declareToolChanges context prompts
  let signal = fromMaybe controller.signal externalSignal
      startContext = appendToContext initialMessages context
      env = LoopEnv config signal emit
  emit AgentStart
  emit TurnStart
  forM_ initialMessages \message -> do
    emit (MessageStart message)
    emit (MessageEnd message)
  runLoop env startContext (reverse initialMessages) streamFn

-- | 从当前的上下文继续智能体循环。上下文为空、或最后一条消息是助手消息时抛出异常。
runAgentLoopContinue ::
  AgentContext c ->
  AgentLoopConfig c ->
  AgentEventSink c ->
  Maybe AbortSignal ->
  StreamFn ->
  IO [Message c]
runAgentLoopContinue context config emit externalSignal streamFn = do
  ensureContinuable context
  controller <- newAbortController
  let env = LoopEnv config (fromMaybe controller.signal externalSignal) emit
  emit AgentStart
  emit TurnStart
  runLoop env context [] streamFn

-- | 续跑的前提：有消息，且最后一条不是助手消息。
ensureContinuable :: AgentContext c -> IO ()
ensureContinuable context
  | null context.messages = throwIO (ErrorCall "Cannot continue: no messages in context")
  | endsWithAssistant context.messages = throwIO (ErrorCall "Cannot continue from message role: assistant")
  | otherwise = pure ()
 where
  endsWithAssistant messages = case reverse messages of
    (MAssistant _ : _) -> True
    _ -> False

-- | 给上下文追加消息。
appendToContext :: [Message c] -> AgentContext c -> AgentContext c
appendToContext extra context = context{Luwu.Agent.Config.messages = context.messages ++ extra}

-- | 循环的运行环境：不随轮次变化的部分。
data LoopEnv c = LoopEnv
  { envConfig :: AgentLoopConfig c
  -- ^ 开始时的配置；钩子从这里取。
  , envSignal :: AbortSignal
  , envEmit :: AgentEventSink c
  }

-- | 循环状态：随轮次变化的部分。
data LoopState c = LoopState
  { stContext :: AgentContext c
  -- ^ 当前上下文。
  , stConfig :: AgentLoopConfig c
  -- ^ 当前配置；模型与思考强度会被钩子替换。
  , stNew :: [Message c]
  -- ^ 这次运行产生的消息，倒序。
  , stLastTurn :: Maybe (AgentTurnContext c)
  -- ^ 最近完成的一轮。
  , stExplicit :: Bool
  -- ^ @finishTurn@ 要求再发一次请求，而它尚未被别的排程满足。
  , stPending :: [Message c]
  -- ^ 下一次请求之前要注入的消息。
  }

-- | 主循环：外层处理追加消息，内层处理工具调用与转向消息。
runLoop :: forall c. LoopEnv c -> AgentContext c -> [Message c] -> StreamFn -> IO [Message c]
runLoop env startContext startNew streamFn = do
  -- 一开始就看有没有转向消息：用户可能在前一次等待期间已经输入。
  pending <- drainQueue env.envConfig.getSteeringMessages
  outerLoop
    LoopState
      { stContext = startContext
      , stConfig = env.envConfig
      , stNew = startNew
      , stLastTurn = Nothing
      , stExplicit = False
      , stPending = pending
      }
 where
  -- 智能体本来要停下了：看有没有追加消息，或者是否要兑现"再请求一次"的决定。
  outerLoop :: LoopState c -> IO [Message c]
  outerLoop state = do
    step <- innerLoop env streamFn state True
    case step of
      Exited current -> pure (reverse current.stNew)
      Continue current -> do
        followUps <- drainQueue current.stConfig.getFollowUpMessages
        if not (null followUps)
          then outerLoop current{stExplicit = False, stPending = followUps}
          else
            if current.stExplicit
              then outerLoop current{stExplicit = False}
              else do
                env.envEmit (AgentEnd (reverse current.stNew))
                pure (reverse current.stNew)

-- | 内层循环的一次退出方式。
data Step c
  = -- | 已发出 @agent_end@：出错、被中止，或 @finishTurn@ 要求结束。
    Exited (LoopState c)
  | -- | 没有更多工具调用，也没有待处理的消息。
    Continue (LoopState c)

-- | 内层循环：还有工具调用要响应，或有待处理的消息时，再请求一次模型。
innerLoop :: LoopEnv c -> StreamFn -> LoopState c -> Bool -> IO (Step c)
innerLoop env streamFn state hasMoreToolCalls
  | hasMoreToolCalls || not (null state.stPending) = do
      (state', prepared) <- prepareTurn env state
      injected <- declareToolChanges state'.stContext (prepared ++ state'.stPending)
      forM_ injected \message -> do
        env.envEmit (MessageStart message)
        env.envEmit (MessageEnd message)
      let state'' =
            state'
              { stContext = appendToContext injected state'.stContext
              , stNew = reverse injected ++ state'.stNew
              , stPending = []
              }
      state3 <- applyPrepareRequest env state''
      (message, state4) <- streamAssistantResponse env streamFn state3
      let state5 = state4{stNew = MAssistant message : state4.stNew}
      if isFailure message.stopReason
        then do
          -- 出错与被中止的响应是硬退出：不再轮询队列，也不再准备下一轮。
          let turn = completedTurn state5 message []
          _ <- runFinishTurn env turn
          env.envEmit (TurnEnd message [])
          env.envEmit (AgentEnd (reverse state5.stNew))
          pure (Exited state5{stLastTurn = Just turn})
        else do
          (toolResults, terminate) <- executeCalls env state5.stContext message
          -- 工具结果本身就要带来下一次请求；没有工具调用、或整批都要求停下时才不再请求。
          let moreToolCalls = not (null [() | ToolCallBlock _ <- message.assistantContent]) && not terminate
          let state6 =
                state5
                  { stContext = appendToContext (map MToolResult toolResults) state5.stContext
                  , stNew = reverse (map MToolResult toolResults) ++ state5.stNew
                  }
              turn = completedTurn state6 message toolResults
          decision <- runFinishTurn env turn
          env.envEmit (TurnEnd message toolResults)
          if decision == Just EndTurn
            then do
              env.envEmit (AgentEnd (reverse state6.stNew))
              pure (Exited state6{stLastTurn = Just turn})
            else do
              pending <- drainQueue state6.stConfig.getSteeringMessages
              -- 工具结果或转向消息已经带来下一次请求时，@finishTurn@ 的"继续"算被满足。
              let explicit = decision == Just ContinueTurn && not moreToolCalls && null pending
              innerLoop
                env
                streamFn
                state6{stLastTurn = Just turn, stExplicit = explicit, stPending = pending}
                moreToolCalls
  | otherwise = pure (Continue state)

-- | 一轮开始之前：用 @prepareNextTurn@ 的返回值替换状态，并拾取等待中的转向消息。
prepareTurn :: LoopEnv c -> LoopState c -> IO (LoopState c, [Message c])
prepareTurn env state = case state.stLastTurn of
  Nothing -> pure (state, [])
  Just lastTurn -> do
    (state', prepared) <- case state.stConfig.prepareNextTurn of
      Nothing -> pure (state, [])
      Just hook -> do
        update <- hook lastTurn
        pure case update of
          Nothing -> (state, [])
          Just replacement -> (applyUpdate replacement state, fromMaybe [] replacement.turnMessages)
    -- 准备可能很久（例如压缩上下文）。它运行期间排入的转向消息要拾起来；
    -- 只有之前的轮询一无所获时才再轮询一次，否则"一次一条"模式下这一轮会送进两条消息。
    pending <-
      if null state'.stPending
        then drainQueue state'.stConfig.getSteeringMessages
        else pure state'.stPending
    env.envEmit TurnStart
    pure (state'{stPending = pending}, prepared)

-- | 用钩子的返回值替换上下文、模型与思考强度；缺省的字段保持不变。
applyUpdate :: AgentLoopTurnUpdate c -> LoopState c -> LoopState c
applyUpdate update state =
  state
    { stContext = fromMaybe state.stContext update.turnContext
    , stConfig = applyThinking update.turnThinkingLevel (applyModel update.turnModel state.stConfig)
    }

-- | 请求之前立即调用 @prepareRequest@：待处理的消息已经追加，它不轮询队列。
applyPrepareRequest :: LoopEnv c -> LoopState c -> IO (LoopState c)
applyPrepareRequest env state = case state.stConfig.prepareRequest of
  Nothing -> pure state
  Just hook -> do
    update <-
      hook
        PrepareRequestContext
          { currentContext = state.stContext
          , currentModel = state.stConfig.model
          , currentThinkingLevel = fromMaybe Off state.stConfig.options.reasoning
          }
        env.envSignal
    pure case update of
      Nothing -> state
      Just replacement ->
        state
          { stContext = fromMaybe state.stContext replacement.requestContext
          , stConfig =
              applyThinking replacement.requestThinkingLevel (applyModel replacement.requestModel state.stConfig)
          }

-- | 替换模型；缺省保持不变。
applyModel :: Maybe Model -> AgentLoopConfig c -> AgentLoopConfig c
applyModel Nothing config = config
applyModel (Just model) config = withModel model config

-- | 替换配置里的模型。
withModel :: Model -> AgentLoopConfig c -> AgentLoopConfig c
withModel model config = config{Luwu.Agent.Config.model = model}

-- | 替换思考强度；'Off' 表示不思考。
applyThinking :: Maybe ThinkingLevel -> AgentLoopConfig c -> AgentLoopConfig c
applyThinking Nothing config = config
applyThinking (Just level) config = config{options = withReasoning requested config.options}
 where
  requested = case level of
    Off -> Nothing
    _ -> Just level

-- | 替换请求选项里的思考强度。
withReasoning :: Maybe ThinkingLevel -> SimpleStreamOptions -> SimpleStreamOptions
withReasoning requested options = options{Luwu.Ai.Options.reasoning = requested}

-- | 这次请求的选项：解析出的密钥、合并后的身份、循环的中止信号。
requestOptions :: AbortSignal -> Maybe Text -> Maybe ClientIdentity -> SimpleStreamOptions -> SimpleStreamOptions
requestOptions signal resolvedApiKey identity options =
  options
    { apiKey = resolvedApiKey <|> options.apiKey
    , identity = identity
    , signal = Just signal
    }

-- | 调用 @finishTurn@；没有这个钩子时视为不作决定。
runFinishTurn :: LoopEnv c -> AgentTurnContext c -> IO (Maybe AgentTurnDecision)
runFinishTurn env turn = case env.envConfig.finishTurn of
  Nothing -> pure Nothing
  Just hook -> hook turn env.envSignal

-- | 一轮的上下文快照：助手消息与工具结果都已追加之后。
completedTurn :: LoopState c -> AssistantMessage -> [ToolResultMessage] -> AgentTurnContext c
completedTurn state message toolResults =
  AgentTurnContext
    { message = message
    , toolResults = toolResults
    , context = state.stContext
    , newMessages = reverse state.stNew
    }

-- | 轮询队列的来源；没有来源时为空。
drainQueue :: Maybe (IO [Message c]) -> IO [Message c]
drainQueue = maybe (pure []) id

--------------------------------------------------------------------------------
-- 向模型宣告工具的变化
--------------------------------------------------------------------------------

{- | 在待处理的消息之前，向模型宣告可执行工具集的变化。

@context.tools@ 是运行时能执行的工具；对话记录的系统消息声明模型可以调用哪些工具。
每次请求之前把两者的差异写成一条系统消息的 @toolsAdded@ 与 @toolsRemoved@。
待处理的消息里已有系统消息时，它的工具字段视为意图，改写成已提交的对话记录与可执行工具集之间的差异，
这样重放的结果恰好是 @context.tools@。否则在第一条非系统消息之前插入一条新的系统消息。
-}
declareToolChanges :: AgentContext c -> [Message c] -> IO [Message c]
declareToolChanges context pendingMessages = case systemIndex of
  Nothing -> insertUpdate
  Just index -> pure (rewriteSystem index)
 where
  -- 待处理消息里的最后一条系统消息。
  systemIndex = case [index | (index, MSystem _) <- zip [0 :: Int ..] pendingMessages] of
    [] -> Nothing
    indices -> Just (last indices)

  changesFrom baseline =
    getToolStateChanges
      (getCurrentTools (context.messages ++ baseline))
      (map someToolDeclaration context.tools)
  isUnchanged changes = null changes.toolsAdded && null changes.toolsRemoved

  -- 没有待处理的系统消息：有变化时在第一条非系统消息之前插入一条。
  insertUpdate = case changesFrom pendingMessages of
    changes
      | isUnchanged changes -> pure pendingMessages
      | otherwise -> do
          now <- currentTimestamp
          let message =
                SystemMessage
                  { systemContent = PromptText ""
                  , sections = Nothing
                  , toolsAdded = Nothing
                  , toolsRemoved = Nothing
                  , timestamp = now
                  }
              index = fromMaybe (length pendingMessages) (findIndex (not . isSystem) pendingMessages)
          pure
            ( take index pendingMessages
                ++ [MSystem (withToolChanges message changes)]
                ++ drop index pendingMessages
            )

  -- 待处理的系统消息的原始意图不参与比较，所以先清掉它的工具字段再求差异。
  rewriteSystem index = case pendingMessages !! index of
    MSystem pending ->
      let baseline =
            [ if k == index then MSystem (withToolChanges pending noToolChanges) else message
            | (k, message) <- zip [0 ..] pendingMessages
            ]
          changes = changesFrom baseline
       in if isUnchanged changes && isNothing pending.toolsAdded && isNothing pending.toolsRemoved
            then -- 调用者的消息已经声明没有工具变化：保留它原来的对象。
              pendingMessages
            else
              [ if k == index then MSystem (withToolChanges pending changes) else message
              | (k, message) <- zip [0 ..] pendingMessages
              ]
    _ -> pendingMessages

  isSystem (MSystem _) = True
  isSystem _ = False

-- | 没有任何工具变化。
noToolChanges :: ToolStateChanges
noToolChanges = ToolStateChanges{toolsAdded = [], toolsRemoved = []}

-- | 复制系统消息，把它的工具字段换成给定的变化；空的列表不写该字段。
withToolChanges :: SystemMessage -> ToolStateChanges -> SystemMessage
withToolChanges message changes =
  message
    { Luwu.Ai.Message.toolsAdded = if null changes.toolsAdded then Nothing else Just changes.toolsAdded
    , Luwu.Ai.Message.toolsRemoved = if null changes.toolsRemoved then Nothing else Just changes.toolsRemoved
    }

--------------------------------------------------------------------------------
-- 向模型请求
--------------------------------------------------------------------------------

-- | 在助手消息上记录循环请求的思考强度。
recordRequestedLevel :: ThinkingLevel -> AssistantMessage -> AssistantMessage
recordRequestedLevel level message = message{Luwu.Ai.Message.thinkingLevel = Just level}

-- | 向模型请求一次助手响应。这是带自定义消息的对话记录被转成模型消息的唯一位置。
streamAssistantResponse ::
  LoopEnv c -> StreamFn -> LoopState c -> IO (AssistantMessage, LoopState c)
streamAssistantResponse env streamFn state = do
  -- 先按 AgentMessage 变换上下文（裁剪、压缩），再转换成模型能理解的消息。
  transformed <- case config.transformContext of
    Nothing -> pure state.stContext.messages
    Just transform -> transform state.stContext.messages env.envSignal
  llmMessages <- config.convertToLlm transformed
  -- 密钥在每次请求时解析：长期的工具执行期间短期令牌可能过期。
  resolvedApiKey <- case config.getApiKey of
    Nothing -> pure Nothing
    Just getApiKey -> getApiKey config.model.provider
  response <-
    streamFn
      config.model
      (normalizeContext Context{systemPrompt = Nothing, messages = llmMessages, tools = Nothing})
      ( requestOptions
          env.envSignal
          resolvedApiKey
          (mergeClientIdentity [Just defaultAgentIdentity, config.options.identity])
          config.options
      )
  let
    -- 记录请求的思考强度，不管是哪个流函数回答的。
    finalize = recordRequestedLevel (fromMaybe Off config.options.reasoning)
    -- 流直接以 done 或 error 结束、没有发出过 start 时，补发 message_start。
    finish seenStart final = do
      unless seenStart (env.envEmit (MessageStart (MAssistant final)))
      env.envEmit (MessageEnd (MAssistant final))
      let context' = appendToContext [MAssistant final] state.stContext
      pure (final, state{stContext = context'})
    go seenStart = do
      nextEvent <- next response
      case nextEvent of
        Just event -> case event of
          Done _ message -> finish seenStart (finalize message)
          Error _ message -> finish seenStart (finalize message)
          Start partial -> do
            env.envEmit (MessageStart (MAssistant partial))
            go True
          _ ->
            -- start 之前的更新不符合协议，忽略。
            if seenStart
              then do
                env.envEmit (MessageUpdate (eventMessage event) event)
                go True
              else go False
        -- 流没有发出结束事件就结束：结果由流了结。
        Nothing -> finalize <$> awaitResult response >>= finish seenStart
  go False
 where
  config = state.stConfig

--------------------------------------------------------------------------------
-- 执行工具调用
--------------------------------------------------------------------------------

-- | 工具执行过一次的结果，尚未经 @afterToolCall@ 覆盖。
data Executed = Executed
  { executedResult :: ToolResult
  , executedIsError :: Bool
  , executedDuration :: Maybe Milliseconds
  }

-- | 收尾之后的工具调用：钩子已经跑过，事件要用的字段都在这里。
data Finalized = Finalized
  { finalizedCall :: ToolCall
  , finalizedResult :: ToolResult
  , finalizedIsError :: Bool
  , finalizedDuration :: Maybe Milliseconds
  }

-- | 准备阶段的结论：可以直接定案（没有运行工具），或者已校验、可以执行。
data Preparation
  = Immediate ToolCall ToolResult
  | Ready SomePrepared

{- | 执行一条助手消息里的全部工具调用，返回工具结果消息，以及这一批是否要求停下。

输出因词元上限被截断时，消息里的每个工具调用的参数都可能是残缺的：一个也不执行，全部报错。
有一条调用指向执行模式为 sequential 的工具时，整批按顺序执行。
-}
executeCalls :: LoopEnv c -> AgentContext c -> AssistantMessage -> IO ([ToolResultMessage], Bool)
executeCalls env context message
  | message.stopReason == Completed Length = failTruncated env toolCalls
  | sequential = executeSequentially env context message toolCalls
  | otherwise = executeConcurrently env context message toolCalls
 where
  toolCalls = [call | ToolCallBlock call <- message.assistantContent]
  toolFor call = find ((== call.toolCallName) . someToolName) context.tools
  sequential =
    env.envConfig.toolExecution == Sequential
      || any (\call -> (toolFor call >>= someToolExecutionMode) == Just Sequential) toolCalls

-- | 输出被截断的消息里的工具调用一个也不执行：报告每个调用出错，让模型重新发出完整的调用。
failTruncated :: LoopEnv c -> [ToolCall] -> IO ([ToolResultMessage], Bool)
failTruncated env toolCalls = do
  outcomes <- forM toolCalls \call -> do
    emitToolStart env call
    let notExecuted =
          errorToolResult
            ( "Tool call \""
                <> call.toolCallName
                <> "\" was not executed: the response hit the output token limit, so its arguments may be truncated. Re-issue the tool call with complete arguments."
            )
        outcome =
          Finalized
            { finalizedCall = call
            , finalizedResult = notExecuted
            , finalizedIsError = True
            , finalizedDuration = Nothing
            }
    emitToolEnd env outcome
    outcome <$ emitToolResult env outcome
  finishBatch outcomes

-- | 逐个准备、执行、收尾。每个调用的结束事件与工具结果消息在下一个调用开始之前发出。
executeSequentially ::
  LoopEnv c -> AgentContext c -> AssistantMessage -> [ToolCall] -> IO ([ToolResultMessage], Bool)
executeSequentially env context message toolCalls = do
  outcomes <- forM toolCalls \call -> do
    emitToolStart env call
    outcome <- runOne env context message call
    emitToolEnd env outcome
    outcome <$ emitToolResult env outcome
  finishBatch outcomes

{- | 依次预检，然后并发执行允许并发的调用。
结束事件按完成的顺序发出；工具结果消息稍后按助手消息里的先后顺序发出。
-}
executeConcurrently ::
  LoopEnv c -> AgentContext c -> AssistantMessage -> [ToolCall] -> IO ([ToolResultMessage], Bool)
executeConcurrently env context message toolCalls = do
  tasks <- forM toolCalls \call -> do
    emitToolStart env call
    preparation <- prepareToolCall env context message call
    case preparation of
      Immediate blockedCall result -> do
        let outcome = immediateOutcome blockedCall result
        emitToolEnd env outcome
        pure (pure outcome)
      Ready prepared ->
        pure $ do
          -- 预检期间被中止的调用仍然要有结果，不留下一个没有结果的调用。
          aborted <- isAborted env.envSignal
          if aborted
            then do
              let outcome = immediateOutcome call (errorToolResult "Operation aborted")
              emitToolEnd env outcome
              pure outcome
            else do
              executed <- executeTimed env.envSignal (emitToolUpdate env call) prepared
              outcome <- finalizeToolCall env context message prepared executed
              emitToolEnd env outcome
              pure outcome
  outcomes <- mapConcurrently id tasks
  mapM_ (emitToolResult env) outcomes
  finishBatch outcomes

-- | 准备、执行、收尾一次调用。
runOne :: LoopEnv c -> AgentContext c -> AssistantMessage -> ToolCall -> IO Finalized
runOne env context message call = do
  preparation <- prepareToolCall env context message call
  case preparation of
    Immediate blockedCall result -> pure (immediateOutcome blockedCall result)
    Ready prepared -> do
      executed <- executeTimed env.envSignal (emitToolUpdate env call) prepared
      finalizeToolCall env context message prepared executed

-- | 准备阶段直接定案的调用：按出错报告，没有耗时。
immediateOutcome :: ToolCall -> ToolResult -> Finalized
immediateOutcome call result =
  Finalized
    { finalizedCall = call
    , finalizedResult = result
    , finalizedIsError = True
    , finalizedDuration = Nothing
    }

-- | 发出工具结果消息，并给出这一批是否要求停下。
finishBatch :: [Finalized] -> IO ([ToolResultMessage], Bool)
finishBatch outcomes = do
  results <- mapM toolResultMessageOf outcomes
  -- 只有这一批的每个结果都要求停下时才停下。
  pure (results, not (null outcomes) && all finalizedTerminate outcomes)
 where
  finalizedTerminate outcome = outcome.finalizedResult.terminate

{- | 准备一次调用：找工具，修补并校验参数，调用 @beforeToolCall@。

任何一步失败都直接定案为出错的结果：被中止、找不到工具、参数无效、被钩子拦截，或钩子抛出异常。
-}
prepareToolCall :: LoopEnv c -> AgentContext c -> AssistantMessage -> ToolCall -> IO Preparation
prepareToolCall env context requesting toolCall = do
  aborted <- isAborted env.envSignal
  if aborted
    then pure (Immediate toolCall (errorToolResult "Operation aborted"))
    else case find ((== toolCall.toolCallName) . someToolName) context.tools of
      Nothing -> pure (Immediate toolCall (errorToolResult ("Tool " <> toolCall.toolCallName <> " not found")))
      Just tool -> do
        prepared <- try (prepareSome tool toolCall)
        case prepared of
          Left exception ->
            rethrowIfAsync exception (pure (Immediate toolCall (errorToolResult (exceptionMessage exception))))
          Right (Left message) -> pure (Immediate toolCall (errorToolResult message))
          Right (Right somePrepared) -> runBeforeHook somePrepared
 where
  runBeforeHook somePrepared = case env.envConfig.beforeToolCall of
    Nothing -> pure (Ready somePrepared)
    Just hook -> do
      decision <-
        try
          ( hook
              ( BeforeToolCallContext
                  requesting
                  toolCall
                  (somePreparedArguments somePrepared)
                  context
              )
              env.envSignal
          )
      case decision of
        Left exception ->
          rethrowIfAsync exception (pure (Immediate toolCall (errorToolResult (exceptionMessage exception))))
        Right before -> do
          abortedAgain <- isAborted env.envSignal
          if abortedAgain
            then pure (Immediate toolCall (errorToolResult "Operation aborted"))
            else pure case before of
              Proceed -> Ready somePrepared
              RewriteArguments arguments -> Ready (rewriteSomeArguments arguments somePrepared)
              Block reason terminate -> Immediate toolCall (blocked reason terminate)

  -- 被拦截的调用按出错报告；它可以要求在本批工具之后停下。
  blocked reason terminate =
    withTerminate terminate (errorToolResult (fromMaybe blockedReason reason))

{- | 执行一次已校验的调用并计时。

@execute@ 期间报告的部分结果在它结束之后才逐个交给 @deliver@，之后的报告被忽略；
耗时只量 @execute@ 本身。工具抛出的异常成为出错的结果；异步异常原样放行。
-}
executeTimed :: AbortSignal -> (ToolResult -> IO ()) -> SomePrepared -> IO Executed
executeTimed signal deliver somePrepared = do
  started <- monotonicMilliseconds
  partials <- newIORef []
  accepting <- newIORef True
  let collect partial = do
        stillAccepting <- readIORef accepting
        when stillAccepting (modifyIORef' partials (partial :))
  outcome <- try (executeSomePrepared somePrepared signal (ToolUpdate collect))
  ended <- monotonicMilliseconds
  writeIORef accepting False
  collected <- reverse <$> readIORef partials
  forM_ collected deliver
  let duration = Just (max 0 (ended - started))
  case outcome of
    Right result -> pure (Executed result result.isError duration)
    Left exception ->
      rethrowIfAsync exception (pure (Executed (errorToolResult (exceptionMessage exception)) True duration))

-- | 设置或清除"本批工具之后停下"的提示。
withTerminate :: Bool -> ToolResult -> ToolResult
withTerminate terminate result = result{Luwu.Agent.Tool.terminate = terminate}

{- | 调用 @afterToolCall@，用它返回的字段覆盖结果。没有钩子时结果不变。

只换了 @content@ 而没一并给出 @structuredContent@ 时，原有的结构化内容被丢弃，因为它可能不再匹配内容。
钩子抛出异常时，结果换成出错的结果。
-}
finalizeToolCall ::
  LoopEnv c -> AgentContext c -> AssistantMessage -> SomePrepared -> Executed -> IO Finalized
finalizeToolCall env context requesting somePrepared executed = case env.envConfig.afterToolCall of
  Nothing -> pure (fromExecuted executed)
  Just hook -> do
    overrides <-
      try
        ( hook
            AfterToolCallContext
              { Luwu.Agent.Config.assistantMessage = requesting
              , toolCall = somePreparedCall somePrepared
              , args = somePreparedArguments somePrepared
              , result = executed.executedResult
              , isError = executed.executedIsError
              , context = context
              }
            env.envSignal
        )
    case overrides of
      Left exception ->
        rethrowIfAsync
          exception
          ( pure
              ( fromExecuted
                  executed{executedResult = errorToolResult (exceptionMessage exception), executedIsError = True}
              )
          )
      Right Nothing -> pure (fromExecuted executed)
      Right (Just after) ->
        pure
          ( fromExecuted
              executed
                { executedResult = applyOverrides after executed.executedResult
                , executedIsError = fromMaybe executed.executedIsError after.isError
                }
          )
 where
  fromExecuted current =
    Finalized
      { finalizedCall = somePreparedCall somePrepared
      , finalizedResult = current.executedResult
      , finalizedIsError = current.executedIsError
      , finalizedDuration = current.executedDuration
      }

-- | 用 @afterToolCall@ 返回的字段逐个覆盖结果；没有给出的字段保持原值，没有深合并。
applyOverrides :: AfterToolCallResult -> ToolResult -> ToolResult
applyOverrides after result =
  result
    { Luwu.Agent.Tool.content = fromMaybe result.content after.content
    , Luwu.Agent.Tool.details = after.details <|> result.details
    , Luwu.Agent.Tool.structuredContent = case (after.structuredContent, after.content) of
        (Just structured, _) -> Just structured
        (Nothing, Just _) -> Nothing
        (Nothing, Nothing) -> result.structuredContent
    , Luwu.Agent.Tool.usage = after.usage <|> result.usage
    , Luwu.Agent.Tool.terminate = fromMaybe result.terminate after.terminate
    }

-- | 由收尾后的调用生成工具结果消息。
toolResultMessageOf :: Finalized -> IO ToolResultMessage
toolResultMessageOf outcome = do
  now <- currentTimestamp
  pure
    ToolResultMessage
      { toolCallId = outcome.finalizedCall.toolCallId
      , toolName = outcome.finalizedCall.toolCallName
      , toolResultContent = outcome.finalizedResult.content
      , details = outcome.finalizedResult.details
      , usage = outcome.finalizedResult.usage
      , nestedCalls = Nothing
      , isError = outcome.finalizedIsError
      , timestamp = now
      , durationMs = outcome.finalizedDuration
      }

emitToolStart :: LoopEnv c -> ToolCall -> IO ()
emitToolStart env call =
  env.envEmit (ToolExecutionStart call.toolCallId call.toolCallName (Object call.toolCallArguments))

emitToolUpdate :: LoopEnv c -> ToolCall -> ToolResult -> IO ()
emitToolUpdate env call partial =
  env.envEmit (ToolExecutionUpdate call.toolCallId call.toolCallName (Object call.toolCallArguments) partial)

emitToolEnd :: LoopEnv c -> Finalized -> IO ()
emitToolEnd env outcome =
  env.envEmit
    ( ToolExecutionEnd
        outcome.finalizedCall.toolCallId
        outcome.finalizedCall.toolCallName
        outcome.finalizedResult
        outcome.finalizedIsError
        outcome.finalizedDuration
    )

emitToolResult :: LoopEnv c -> Finalized -> IO ()
emitToolResult env outcome = do
  message <- toolResultMessageOf outcome
  env.envEmit (MessageStart (MToolResult message))
  env.envEmit (MessageEnd (MToolResult message))

--------------------------------------------------------------------------------
-- 单独运行一次工具调用
--------------------------------------------------------------------------------

-- | 'runToolCall' 的选项。
data RunToolCallOptions c = RunToolCallOptions
  { tools :: [SomeTool]
  -- ^ 解析这次调用所用的工具。
  , assistantMessage :: AssistantMessage
  -- ^ 传给钩子的、发出这次调用的助手消息。
  , context :: AgentContext c
  -- ^ 传给钩子的当前智能体上下文。
  , signal :: Maybe AbortSignal
  , onUpdate :: Maybe (ToolResult -> IO ())
  -- ^ 工具执行期间的部分结果回调。
  , beforeToolCall :: Maybe (BeforeToolCall c)
  , afterToolCall :: Maybe (AfterToolCall c)
  }

-- | 一次工具调用的最终结局。
data AgentToolCallOutcome = AgentToolCallOutcome
  { outcomeCall :: ToolCall
  , outcomeResult :: ToolResult
  , outcomeIsError :: Bool
  , outcomeDuration :: Maybe Milliseconds
  -- ^ @execute@ 的毫秒耗时；工具没有运行时没有。
  }

-- | 只带钩子的配置：'runToolCall' 不向模型请求，其余字段无关紧要。
hooksConfig ::
  Maybe (BeforeToolCall c) -> Maybe (AfterToolCall c) -> AgentLoopConfig c -> AgentLoopConfig c
hooksConfig before after config = config{Luwu.Agent.Config.beforeToolCall = before, Luwu.Agent.Config.afterToolCall = after}

{- | 用与模型发出的调用相同的步骤运行一次工具调用：修补参数、按模式校验、@beforeToolCall@、执行、
@afterToolCall@。不发出事件，也不加入消息。工具调用其他工具时用它，钩子（例如权限检查）对那些调用同样生效。

工具失败从不抛出异常：被中止的信号、未知的工具、校验失败、被拦截的调用与抛出的异常都成为出错的结果。
信号先于钩子被检查。
-}
runToolCall :: ToolCall -> RunToolCallOptions c -> IO AgentToolCallOutcome
runToolCall toolCall options = do
  controller <- newAbortController
  let env =
        LoopEnv
          { envConfig = hooksConfig options.beforeToolCall options.afterToolCall (agentLoopConfig defaultModel (\_ -> pure []))
          , envSignal = fromMaybe controller.signal options.signal
          , envEmit = \_ -> pure ()
          }
  preparation <- prepareToolCall env options.context options.assistantMessage toolCall
  outcome <- case preparation of
    Immediate blockedCall result -> pure (immediateOutcome blockedCall result)
    Ready prepared -> do
      executed <- executeTimed env.envSignal (fromMaybe (\_ -> pure ()) options.onUpdate) prepared
      finalizeToolCall env options.context options.assistantMessage prepared executed
  pure
    AgentToolCallOutcome
      { outcomeCall = outcome.finalizedCall
      , outcomeResult = outcome.finalizedResult
      , outcomeIsError = outcome.finalizedIsError
      , outcomeDuration = outcome.finalizedDuration
      }
