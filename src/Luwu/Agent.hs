{- | 有状态的智能体：拥有当前对话记录，发出生命周期事件，执行工具，并提供转向消息与追加消息的队列。

它是低层循环（"Luwu.Agent.Loop"）之上的包装：把循环的事件归并进状态，在交付下一个事件之前等待监听器，
所以助手消息的 @message_end@ 处理是工具预检之前的屏障。对应上游的 agent.ts。
-}
module Luwu.Agent (
  -- * 创建
  Agent,
  AgentOptions (..),
  defaultOptions,
  AgentSettings (..),
  defaultSettings,
  newAgent,
  newAgentWithRequestOptions,

  -- * 状态
  agentState,
  agentSystemPrompt,
  setModel,
  setThinkingLevel,
  setTools,
  setMessages,
  appendMessages,

  -- * 设置
  agentSettings,
  AgentRequestOptions (..),
  defaultAgentRequestOptions,
  agentRequestOptions,
  setRequestOptions,
  setStreamFunction,
  setConvertToLlm,
  setTransformContext,
  setGetApiKey,
  setBeforeToolCall,
  setAfterToolCall,
  setFinishTurn,
  setTurnLimit,
  setPrepareRequest,
  setPrepareNextTurn,
  setPrepareNextTurnWithContext,
  setSessionId,
  setThinkingBudgets,
  setTransport,
  setMaxRetryDelayMs,
  setToolExecution,
  setIdentity,
  setOnPayload,
  setOnResponse,
  setOnProviderStreamEvent,

  -- * 事件
  AgentListener,
  subscribe,

  -- * 提示与续跑
  Prompt (..),
  prompt,
  continueRun,
  reset,

  -- * 控制
  agentSignal,
  abort,
  waitForIdle,

  -- * 转向消息与追加消息
  getSteeringMode,
  setSteeringMode,
  getFollowUpMode,
  setFollowUpMode,
  steer,
  followUp,
  clearSteeringQueue,
  clearFollowUpQueue,
  clearAllQueues,
  hasQueuedMessages,
  peekQueuedMessages,

  -- * 错误
  AgentError (..),
) where

import Control.Concurrent.STM
import Control.Exception (Exception, SomeAsyncException, SomeException, displayException, finally, fromException, mask, throwIO, try)
import Control.Monad (forM_, void)
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.IntMap (IntMap)
import Data.IntMap qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Loop (runAgentLoop, runAgentLoopContinue)
import Luwu.Agent.Runtime
import Luwu.Agent.State
import Luwu.Agent.Tool (SomeTool, ToolExecutionMode (..))
import Luwu.Ai.Abort (AbortController, AbortSignal, newAbortController)
import Luwu.Ai.Abort qualified as Signal
import Luwu.Ai.Content (Content (..), ImageContent (..), TextContent (..))
import Luwu.Ai.Identity (ClientIdentity)
import Luwu.Ai.Json (JsonValue)
import Luwu.Ai.Message
import Luwu.Ai.Message qualified as Message
import Luwu.Ai.Model (Model (..), ProviderId, ThinkingLevel (..))
import Luwu.Ai.Options (ProviderResponse, SimpleStreamOptions (..), ThinkingBudgets, Transport, defaultSimpleStreamOptions)
import Luwu.Ai.Time (Timestamp, currentTimestamp)
import Luwu.Ai.Transcript (getCurrentSystemMessage, getCurrentSystemPrompt)
import Prelude

--------------------------------------------------------------------------------
-- 错误
--------------------------------------------------------------------------------

-- | 调用方式有误时抛出的异常。
data AgentError
  = -- | 智能体正在处理，不能执行这个操作；文本说明是哪个操作、该怎么办。
    AgentBusy Text
  | -- | 对话记录为空或只有系统消息，无从续跑。
    NoMessagesToContinueFrom
  | -- | 最后一条消息是助手消息，也没有排队的消息可用；它不能直接发给模型。
    CannotContinueFromAssistant
  deriving stock (Eq, Show)

instance Exception AgentError where
  displayException = \case
    AgentBusy operation -> T.unpack operation
    NoMessagesToContinueFrom -> "No messages to continue from"
    CannotContinueFromAssistant -> "Cannot continue from message role: assistant"

--------------------------------------------------------------------------------
-- 设置与选项
--------------------------------------------------------------------------------

-- | 智能体的可变设置。除 'streamFunction' 外都有缺省值，见 'defaultSettings'。
data AgentSettings c = AgentSettings
  { streamFunction :: StreamFn
  -- ^ 请求模型的流函数。
  , convertToLlm :: [Message c] -> IO [PlainMessage]
  -- ^ 每次请求之前把智能体消息转换成模型能理解的消息；缺省丢弃自定义消息。
  , transformContext :: Maybe ([Message c] -> AbortSignal -> IO [Message c])
  -- ^ 在转换之前对上下文做的变换：裁剪旧消息、注入外部上下文。
  , getApiKey :: Maybe (ProviderId -> IO (Maybe Text))
  -- ^ 每次请求动态解析接口密钥，适用于会过期的短期令牌。
  , onPayload :: Maybe (JsonValue -> Model -> IO (Maybe JsonValue))
  -- ^ 发送前检查或替换请求体。
  , onResponse :: Maybe (ProviderResponse -> Model -> IO ())
  -- ^ 每次收到 HTTP 响应后调用。
  , onProviderStreamEvent :: Maybe (JsonValue -> Model -> IO ())
  -- ^ 每个解析后的提供方流事件。
  , beforeToolCall :: Maybe (BeforeToolCall c)
  , afterToolCall :: Maybe (AfterToolCall c)
  , finishTurn :: Maybe (FinishTurn c)
  , prepareRequest :: Maybe (PrepareRequest c)
  , prepareNextTurn :: Maybe (Maybe AbortSignal -> IO (Maybe (AgentLoopTurnUpdate c)))
  -- ^ @turn_end@ 之后、下一轮开始之前的准备；收到当前运行的中止信号。
  , prepareNextTurnWithContext :: Maybe (AgentTurnContext c -> Maybe AbortSignal -> IO (Maybe (AgentLoopTurnUpdate c)))
  -- ^ 同上，并收到刚完成的那一轮的上下文；设置了它时 'prepareNextTurn' 不生效。
  , sessionId :: Maybe Text
  -- ^ 供提供方缓存使用的会话标识。
  , thinkingBudgets :: Maybe ThinkingBudgets
  , transport :: Maybe Transport
  , maxRetryDelayMs :: Maybe Int
  , toolExecution :: ToolExecutionMode
  -- ^ 工具执行模式，缺省并行。
  , identity :: Maybe ClientIdentity
  -- ^ 请求如何标识调用方，逐字段覆盖 'defaultAgentIdentity'。
  }

-- | 缺省设置：只有流函数是必需的，其余取缺省值。
defaultSettings :: StreamFn -> AgentSettings c
defaultSettings streamFunction =
  AgentSettings
    { streamFunction
    , convertToLlm = defaultConvertToLlm
    , transformContext = Nothing
    , getApiKey = Nothing
    , onPayload = Nothing
    , onResponse = Nothing
    , onProviderStreamEvent = Nothing
    , beforeToolCall = Nothing
    , afterToolCall = Nothing
    , finishTurn = Nothing
    , prepareRequest = Nothing
    , prepareNextTurn = Nothing
    , prepareNextTurnWithContext = Nothing
    , sessionId = Nothing
    , thinkingBudgets = Nothing
    , transport = Nothing
    , maxRetryDelayMs = Nothing
    , toolExecution = Parallel
    , identity = Nothing
    }

-- | 构造智能体的选项。
data AgentOptions c = AgentOptions
  { initialState :: AgentInitialState c
  -- ^ 初始状态；系统提示词与工具成为开头的一条系统消息，除非消息已经以系统消息开头。
  , steeringMode :: QueueMode
  -- ^ 转向队列一次注入多少，缺省一次一条。
  , followUpMode :: QueueMode
  -- ^ 追加队列一次注入多少，缺省一次一条。
  , settings :: AgentSettings c
  }

-- | 给定流函数的缺省选项。
defaultOptions :: StreamFn -> AgentOptions c
defaultOptions streamFunction =
  AgentOptions
    { initialState = emptyInitialState
    , steeringMode = OneAtATime
    , followUpMode = OneAtATime
    , settings = defaultSettings streamFunction
    }

{- | 智能体转交给流函数的采样与请求控制选项。

各字段的 @Nothing@ 保留流函数及其提供方的缺省行为，不由智能体补上统一缺省值。
认证、中止信号、思考强度等仍由原有接口管理。
-}
data AgentRequestOptions = AgentRequestOptions
  { requestMaxTokens :: Maybe Int
  -- ^ 输出词元上限。
  , requestTemperature :: Maybe Double
  -- ^ 采样温度。
  , requestTimeoutMs :: Maybe Int
  -- ^ HTTP 请求超时（毫秒），不是整次智能体运行的时限。
  , requestMaxRetries :: Maybe Int
  -- ^ 提供方客户端的重试次数上限；@Just 0@ 明确关闭此项重试。
  }
  deriving stock (Eq, Show)

-- | 不覆盖任何提供方缺省值。
defaultAgentRequestOptions :: AgentRequestOptions
defaultAgentRequestOptions =
  AgentRequestOptions
    { requestMaxTokens = Nothing
    , requestTemperature = Nothing
    , requestTimeoutMs = Nothing
    , requestMaxRetries = Nothing
    }

--------------------------------------------------------------------------------
-- 智能体
--------------------------------------------------------------------------------

-- | 事件监听器：收到事件与当前运行的中止信号。
type AgentListener c = AgentEvent c -> AbortSignal -> IO ()

data ListenerRegistry c = ListenerRegistry
  { nextListenerId :: !Int
  , listeners :: !(IntMap (AgentListener c))
  }

-- | 一次运行：它的中止控制器，以及了结本次运行的信号量。
data ActiveRun = ActiveRun
  { runController :: AbortController
  , runDone :: TMVar ()
  }

-- | 排队消息的队列：先进先出，按模式一次排空一条或全部。
data PendingQueue c = PendingQueue
  { queueMode :: QueueMode
  , queueItems :: Seq (Message c)
  }

emptyQueue :: QueueMode -> PendingQueue c
emptyQueue queueMode = PendingQueue queueMode Seq.empty

enqueue :: Message c -> PendingQueue c -> PendingQueue c
enqueue message queue = queue{queueItems = queue.queueItems |> message}

-- | 预览下一次排空会取出的消息，不消耗它们。
peekQueue :: PendingQueue c -> [Message c]
peekQueue = fst . drainQueue

drainQueue :: PendingQueue c -> ([Message c], PendingQueue c)
drainQueue queue =
  (toList taken, queue{queueItems = remaining})
 where
  (taken, remaining) = case queue.queueMode of
    DrainAll -> (queue.queueItems, Seq.empty)
    OneAtATime -> Seq.splitAt 1 queue.queueItems

-- | 智能体的可变内部状态。
data AgentInternal c = AgentInternal
  { aiState :: AgentState c
  , aiActiveRun :: Maybe ActiveRun
  , aiSteering :: PendingQueue c
  , aiFollowUp :: PendingQueue c
  , aiSettings :: AgentSettings c
  , aiRequestOptions :: AgentRequestOptions
  , aiTurnLimit :: Maybe Int
  }

-- | 智能体。所有操作线程安全；一次只能有一个运行。
data Agent c = Agent
  { agentInternal :: TVar (AgentInternal c)
  , agentListeners :: TVar (ListenerRegistry c)
  }

-- | 以 'defaultAgentRequestOptions' 创建智能体。
newAgent :: AgentOptions c -> IO (Agent c)
newAgent = newAgentWithRequestOptions defaultAgentRequestOptions

-- | 创建智能体并设置初始请求选项。
newAgentWithRequestOptions :: AgentRequestOptions -> AgentOptions c -> IO (Agent c)
newAgentWithRequestOptions requestOptions options = do
  internal <-
    newTVarIO
      AgentInternal
        { aiState = initialAgentState options.initialState
        , aiActiveRun = Nothing
        , aiSteering = emptyQueue options.steeringMode
        , aiFollowUp = emptyQueue options.followUpMode
        , aiSettings = options.settings
        , aiRequestOptions = requestOptions
        , aiTurnLimit = Nothing
        }
  registry <- newTVarIO ListenerRegistry{nextListenerId = 0, listeners = IntMap.empty}
  pure Agent{agentInternal = internal, agentListeners = registry}

modifyInternal :: Agent c -> (AgentInternal c -> AgentInternal c) -> IO ()
modifyInternal agent update = atomically (modifyTVar' agent.agentInternal update)

readInternal :: Agent c -> IO (AgentInternal c)
readInternal agent = readTVarIO agent.agentInternal

--------------------------------------------------------------------------------
-- 状态
--------------------------------------------------------------------------------

-- | 当前状态的快照。
agentState :: Agent c -> IO (AgentState c)
agentState agent = aiState <$> readInternal agent

-- | 当前的系统提示词：重放对话记录里的系统消息得到的文本。
agentSystemPrompt :: Agent c -> IO Text
agentSystemPrompt agent = do
  internal <- readInternal agent
  pure (getCurrentSystemPrompt internal.aiState.messages)

-- | 替换之后各轮使用的模型。
setModel :: Agent c -> Model -> IO ()
setModel agent model = modifyState agent (\state -> state{Luwu.Agent.State.model = model})

-- | 替换之后各轮请求的思考强度。
setThinkingLevel :: Agent c -> ThinkingLevel -> IO ()
setThinkingLevel agent thinkingLevel =
  modifyState agent (\state -> state{Luwu.Agent.State.thinkingLevel = thinkingLevel})

-- | 替换可执行的工具。与对话记录声明的工具不同时，下一次请求之前向模型宣告差异。
setTools :: Agent c -> [SomeTool] -> IO ()
setTools agent tools = modifyState agent (\state -> state{Luwu.Agent.State.tools = tools})

-- | 替换对话记录。
setMessages :: Agent c -> [Message c] -> IO ()
setMessages agent messages = modifyState agent (\state -> state{Luwu.Agent.State.messages = messages})

-- | 在对话记录末尾追加消息。
appendMessages :: Agent c -> [Message c] -> IO ()
appendMessages agent messages =
  modifyState agent (\state -> state{Luwu.Agent.State.messages = state.messages ++ messages})

{- | 更新状态里由调用方掌握的部分：模型、思考强度、工具与对话记录。
运行期字段（是否在流式生成、正在执行的工具、错误信息）由智能体维护，这里改了也会被下一次事件覆盖。
-}
modifyState :: Agent c -> (AgentState c -> AgentState c) -> IO ()
modifyState agent f = modifyInternal agent (\internal -> internal{aiState = f internal.aiState})

--------------------------------------------------------------------------------
-- 设置
--------------------------------------------------------------------------------

-- | 当前设置的快照。
agentSettings :: Agent c -> IO (AgentSettings c)
agentSettings agent = aiSettings <$> readInternal agent

-- | 当前请求选项的快照。
agentRequestOptions :: Agent c -> IO AgentRequestOptions
agentRequestOptions agent = aiRequestOptions <$> readInternal agent

{- | 整体替换请求选项。一次运行中的各轮沿用其开始时的选项；替换只影响之后发起的运行。
'reset' 不清除这些选项。
-}
setRequestOptions :: Agent c -> AgentRequestOptions -> IO ()
setRequestOptions agent value = modifyInternal agent (\internal -> internal{aiRequestOptions = value})

-- | 替换设置。
modifySettings :: Agent c -> (AgentSettings c -> AgentSettings c) -> IO ()
modifySettings agent f = modifyInternal agent (\internal -> internal{aiSettings = f internal.aiSettings})

setStreamFunction :: Agent c -> StreamFn -> IO ()
setStreamFunction agent value = modifySettings agent (\s -> s{Luwu.Agent.streamFunction = value})

setConvertToLlm :: Agent c -> ([Message c] -> IO [PlainMessage]) -> IO ()
setConvertToLlm agent value = modifySettings agent (\s -> s{Luwu.Agent.convertToLlm = value})

setTransformContext :: Agent c -> Maybe ([Message c] -> AbortSignal -> IO [Message c]) -> IO ()
setTransformContext agent value = modifySettings agent (\s -> s{Luwu.Agent.transformContext = value})

setGetApiKey :: Agent c -> Maybe (ProviderId -> IO (Maybe Text)) -> IO ()
setGetApiKey agent value = modifySettings agent (\s -> s{Luwu.Agent.getApiKey = value})

setBeforeToolCall :: Agent c -> Maybe (BeforeToolCall c) -> IO ()
setBeforeToolCall agent value = modifySettings agent (\s -> s{Luwu.Agent.beforeToolCall = value})

setAfterToolCall :: Agent c -> Maybe (AfterToolCall c) -> IO ()
setAfterToolCall agent value = modifySettings agent (\s -> s{Luwu.Agent.afterToolCall = value})

setFinishTurn :: Agent c -> Maybe (FinishTurn c) -> IO ()
setFinishTurn agent value = modifySettings agent (\s -> s{Luwu.Agent.finishTurn = value})

{- | 限制每次运行的模型轮数。@Nothing@ 关闭上限（缺省）；非正数按一轮处理。

提示和续跑分别从第一轮计数，不计入对话记录里的历史或注入的消息。替换只影响以后开始的运行；
'reset' 不清除上限。达到上限时，当前一轮的工具和 'setFinishTurn' 安装的钩子照常执行，
然后结束运行，不再轮询队列；即使钩子要求继续也一样。上限不会强制未到上限的运行继续。
-}
setTurnLimit :: Agent c -> Maybe Int -> IO ()
setTurnLimit agent value = modifyInternal agent (\internal -> internal{aiTurnLimit = value})

setPrepareRequest :: Agent c -> Maybe (PrepareRequest c) -> IO ()
setPrepareRequest agent value = modifySettings agent (\s -> s{Luwu.Agent.prepareRequest = value})

setPrepareNextTurn :: Agent c -> Maybe (Maybe AbortSignal -> IO (Maybe (AgentLoopTurnUpdate c))) -> IO ()
setPrepareNextTurn agent value = modifySettings agent (\s -> s{Luwu.Agent.prepareNextTurn = value})

setPrepareNextTurnWithContext ::
  Agent c -> Maybe (AgentTurnContext c -> Maybe AbortSignal -> IO (Maybe (AgentLoopTurnUpdate c))) -> IO ()
setPrepareNextTurnWithContext agent value =
  modifySettings agent (\s -> s{Luwu.Agent.prepareNextTurnWithContext = value})

setSessionId :: Agent c -> Maybe Text -> IO ()
setSessionId agent value = modifySettings agent (\s -> s{Luwu.Agent.sessionId = value})

setThinkingBudgets :: Agent c -> Maybe ThinkingBudgets -> IO ()
setThinkingBudgets agent value = modifySettings agent (\s -> s{Luwu.Agent.thinkingBudgets = value})

setTransport :: Agent c -> Maybe Transport -> IO ()
setTransport agent value = modifySettings agent (\s -> s{Luwu.Agent.transport = value})

setMaxRetryDelayMs :: Agent c -> Maybe Int -> IO ()
setMaxRetryDelayMs agent value = modifySettings agent (\s -> s{Luwu.Agent.maxRetryDelayMs = value})

setToolExecution :: Agent c -> ToolExecutionMode -> IO ()
setToolExecution agent value = modifySettings agent (\s -> s{Luwu.Agent.toolExecution = value})

setIdentity :: Agent c -> Maybe ClientIdentity -> IO ()
setIdentity agent value = modifySettings agent (\s -> s{Luwu.Agent.identity = value})

setOnPayload :: Agent c -> Maybe (JsonValue -> Model -> IO (Maybe JsonValue)) -> IO ()
setOnPayload agent value = modifySettings agent (\s -> s{Luwu.Agent.onPayload = value})

setOnResponse :: Agent c -> Maybe (ProviderResponse -> Model -> IO ()) -> IO ()
setOnResponse agent value = modifySettings agent (\s -> s{Luwu.Agent.onResponse = value})

setOnProviderStreamEvent :: Agent c -> Maybe (JsonValue -> Model -> IO ()) -> IO ()
setOnProviderStreamEvent agent value = modifySettings agent (\s -> s{Luwu.Agent.onProviderStreamEvent = value})

--------------------------------------------------------------------------------
-- 事件
--------------------------------------------------------------------------------

{- | 订阅生命周期事件，返回退订动作。

每个事件按订阅顺序依次交给监听器，下一个事件要等它们全部返回才交付；
监听器的等待计入当前运行的结算：'waitForIdle' 与 'prompt' 在 @agent_end@ 的监听器完成之后才返回。
-}
subscribe :: Agent c -> AgentListener c -> IO (IO ())
subscribe agent listener = do
  identifier <- atomically do
    registry <- readTVar agent.agentListeners
    let identifier = registry.nextListenerId
    writeTVar agent.agentListeners $!
      ListenerRegistry
        { nextListenerId = identifier + 1
        , listeners = IntMap.insert identifier listener registry.listeners
        }
    pure identifier
  pure . atomically $
    modifyTVar' agent.agentListeners \registry ->
      registry{listeners = IntMap.delete identifier registry.listeners}

-- | 归并一个事件，然后依次等待监听器。
deliver :: Agent c -> AbortSignal -> AgentEvent c -> IO ()
deliver agent signal event = do
  entries <- atomically do
    modifyTVar' agent.agentInternal (\internal -> internal{aiState = reduce event internal.aiState})
    IntMap.elems . listeners <$> readTVar agent.agentListeners
  forM_ entries \listener -> listener event signal

-- | 一个事件对状态的影响。
reduce :: AgentEvent c -> AgentState c -> AgentState c
reduce event state = case event of
  MessageStart message -> withStreaming (Just message)
  MessageUpdate message _ -> withStreaming (Just (MAssistant message))
  MessageEnd message ->
    state
      { Luwu.Agent.State.streamingMessage = Nothing
      , Luwu.Agent.State.messages = state.messages ++ [message]
      }
  ToolExecutionStart toolCallId _ _ ->
    state{Luwu.Agent.State.pendingToolCalls = Set.insert toolCallId state.pendingToolCalls}
  ToolExecutionEnd toolCallId _ _ _ _ ->
    state{Luwu.Agent.State.pendingToolCalls = Set.delete toolCallId state.pendingToolCalls}
  TurnEnd message _ -> case message.errorMessage of
    Just errorMessage -> state{Luwu.Agent.State.errorMessage = Just errorMessage}
    Nothing -> state
  AgentEnd _ -> withStreaming Nothing
  _ -> state
 where
  withStreaming message = state{Luwu.Agent.State.streamingMessage = message}

--------------------------------------------------------------------------------
-- 提示与续跑
--------------------------------------------------------------------------------

-- | 一次提示的输入：文本加可选的图片、一条消息，或一批消息。
data Prompt c
  = -- | 一段文本，可带图片。
    TextPrompt Text [ImageContent]
  | -- | 一条消息。
    SingleMessage (Message c)
  | -- | 一批消息。
    MessageBatch [Message c]

{- | 从新的提示出发运行：提示加入对话记录，循环跑到没有更多事情可做。

循环以同步异常终止时，会尝试发出一条出错的助手消息与完整的事件序列；异步异常在清理后原样抛出。
智能体正忙时抛出 'AgentBusy'。要等这次运行连同它的 @agent_end@ 监听器一起结束，就等这个动作返回。
-}
prompt :: Agent c -> Prompt c -> IO ()
prompt agent input = do
  now <- currentTimestamp
  runWithLifecycle agent busyPrompt \internal ->
    Right (PromptMessages (normalizePromptInput now input), internal)
 where
  busyPrompt =
    AgentBusy
      "Agent is already processing a prompt. Use steer() or followUp() to queue messages, or wait for completion."

-- | 文本提示成为一条用户消息：文字在前，图片在后。
normalizePromptInput :: Timestamp -> Prompt c -> [Message c]
normalizePromptInput now = \case
  MessageBatch messages -> messages
  SingleMessage message -> [message]
  TextPrompt text images ->
    [ MUser
        UserMessage
          { userContent = case images of
              [] -> UserText text
              _ -> UserBlocks (TextBlock (TextContent text Nothing) : map ImageBlock images)
          , timestamp = now
          }
    ]

{- | 从当前的对话记录续跑，不加入新的消息。

最后一条消息是助手消息时它不能直接发给模型：依次取一批排队的转向消息、一批排队的追加消息来代替；
都没有时抛出 'CannotContinueFromAssistant'。对话记录为空或只有系统消息时抛出 'NoMessagesToContinueFrom'。
-}
continueRun :: Agent c -> IO ()
continueRun agent = runWithLifecycle agent busyContinue selectContinuation
 where
  busyContinue = AgentBusy "Agent is already processing. Wait for completion before continuing."

-- | 从取得运行权时的那一份状态选择输入；只有成功取得运行权才会消耗排队消息。
selectContinuation :: AgentInternal c -> Either AgentError (RunInput c, AgentInternal c)
selectContinuation internal = case reverse internal.aiState.messages of
  MAssistant _ : _ -> case drainQueue internal.aiSteering of
    ([], _) -> case drainQueue internal.aiFollowUp of
      ([], _) -> Left CannotContinueFromAssistant
      (messages, queue) -> Right (PromptMessages messages, internal{aiFollowUp = queue})
    (messages, queue) -> Right (QueuedSteering messages, internal{aiSteering = queue})
  messages
    | all isSystem messages -> Left NoMessagesToContinueFrom
    | otherwise -> Right (ContinueTranscript, internal)
 where
  isSystem (MSystem _) = True
  isSystem _ = False

-- | 清空对话记录与队列，保留重放后的提示词与工具声明（作为开头的系统消息）。智能体正忙时抛出 'AgentBusy'。
reset :: Agent c -> IO ()
reset agent = atomically do
  internal <- readTVar agent.agentInternal
  ensureIdle busyReset internal
  let baseline = getCurrentSystemMessage internal.aiState.messages
      state =
        internal.aiState
          { Luwu.Agent.State.messages = maybe [] (\message -> [MSystem message]) baseline
          , Luwu.Agent.State.isStreaming = False
          , Luwu.Agent.State.streamingMessage = Nothing
          , Luwu.Agent.State.pendingToolCalls = Set.empty
          , Luwu.Agent.State.errorMessage = Nothing
          }
  writeTVar agent.agentInternal $! clearQueues internal{aiState = state}
 where
  busyReset = AgentBusy "Agent is already processing. Wait for completion before resetting."

--------------------------------------------------------------------------------
-- 运行的生命周期
--------------------------------------------------------------------------------

-- | 智能体正忙时抛出给定的错误。
ensureIdle :: AgentError -> AgentInternal c -> STM ()
ensureIdle busy internal = case internal.aiActiveRun of
  Just _ -> throwSTM busy
  Nothing -> pure ()

-- | 已选定的运行输入。用首批转向消息续跑时，循环要跳过第一次转向队列轮询。
data RunInput c
  = PromptMessages [Message c]
  | QueuedSteering [Message c]
  | ContinueTranscript

-- | 一次运行的始末：登记这次运行，执行，失败时发出完整的事件序列，最后清理。
runWithLifecycle ::
  Agent c ->
  AgentError ->
  (AgentInternal c -> Either AgentError (RunInput c, AgentInternal c)) ->
  IO ()
runWithLifecycle agent busy selectInput = mask \restore -> do
  run <- ActiveRun <$> newAbortController <*> newEmptyTMVarIO
  -- 取运行权、选输入和标记正在运行是同一次事务。释放前，只有下面的执行部分可以被取消。
  (input, initial) <- atomically do
    internal <- readTVar agent.agentInternal
    ensureIdle busy internal
    (input, next) <- either throwSTM pure (selectInput internal)
    let state =
          next.aiState
            { Luwu.Agent.State.isStreaming = True
            , Luwu.Agent.State.streamingMessage = Nothing
            , Luwu.Agent.State.errorMessage = Nothing
            }
        started = next{aiState = state, aiActiveRun = Just run}
    writeTVar agent.agentInternal $! started
    pure (input, started)
  let execute = do
        outcome <- try (runInput agent run.runController.signal initial input)
        case outcome of
          Right () -> pure ()
          Left exception -> case fromException exception of
            Just (_ :: SomeAsyncException) -> throwIO exception
            Nothing -> handleRunFailure agent run exception
  restore execute `finally` finishRun agent run

runInput :: Agent c -> AbortSignal -> AgentInternal c -> RunInput c -> IO ()
runInput agent signal initial input = do
  (context, config, streamFn) <- snapshotForLoop agent initial skipInitialSteeringPoll
  let emit = deliver agent signal
      promptWith messages = runAgentLoop messages context config emit (Just signal) streamFn
  void $ case input of
    PromptMessages messages -> promptWith messages
    QueuedSteering messages -> promptWith messages
    ContinueTranscript -> runAgentLoopContinue context config emit (Just signal) streamFn
 where
  skipInitialSteeringPoll = case input of
    QueuedSteering _ -> True
    _ -> False

-- | 循环以异常终止时：发出一条出错的助手消息与完整的事件序列，让界面看到这次运行已经结束。
handleRunFailure :: Agent c -> ActiveRun -> SomeException -> IO ()
handleRunFailure agent run exception = do
  aborted <- Signal.isAborted run.runController.signal
  now <- currentTimestamp
  state <- agentState agent
  let failureMessage =
        (Message.assistantMessage now state.model.api state.model.provider state.model.modelId [TextBlock (TextContent "" Nothing)])
          { stopReason = Failed (if aborted then Aborted else Errored)
          , Luwu.Ai.Message.errorMessage = Just (exceptionMessage exception)
          }
      signal = run.runController.signal
  deliver agent signal (MessageStart (MAssistant failureMessage))
  deliver agent signal (MessageEnd (MAssistant failureMessage))
  deliver agent signal (TurnEnd failureMessage [])
  deliver agent signal (AgentEnd [MAssistant failureMessage])

-- | 清理运行期状态并了结这次运行。
finishRun :: Agent c -> ActiveRun -> IO ()
finishRun agent run = atomically do
  modifyTVar' agent.agentInternal \internal ->
    internal
      { aiActiveRun = Nothing
      , aiState =
          internal.aiState
            { Luwu.Agent.State.isStreaming = False
            , Luwu.Agent.State.streamingMessage = Nothing
            , Luwu.Agent.State.pendingToolCalls = Set.empty
            }
      }
  putTMVar run.runDone ()

-- | 取运行循环要用的快照：上下文、配置与流函数。
snapshotForLoop :: Agent c -> AgentInternal c -> Bool -> IO (AgentContext c, AgentLoopConfig c, StreamFn)
snapshotForLoop agent internal skipInitialSteeringPoll = do
  skip <- newIORef skipInitialSteeringPoll
  let state = internal.aiState
      settings = internal.aiSettings
      request = internal.aiRequestOptions
  finish <- withTurnLimit internal.aiTurnLimit settings.finishTurn
  pure
    ( AgentContext{messages = state.messages, tools = state.tools}
    , AgentLoopConfig
        { model = state.model
        , convertToLlm = settings.convertToLlm
        , transformContext = settings.transformContext
        , getApiKey = settings.getApiKey
        , finishTurn = finish
        , prepareRequest = settings.prepareRequest
        , prepareNextTurn = case (settings.prepareNextTurnWithContext, settings.prepareNextTurn) of
            (Nothing, Nothing) -> Nothing
            (withContext, legacy) -> Just \turn -> do
              signal <- agentSignal agent
              case withContext of
                Just hook -> hook turn signal
                Nothing -> fromMaybe (pure Nothing) (legacy <*> pure signal)
        , getSteeringMessages = Just $ do
            -- 刚取过一批转向消息来代替助手尾部的续跑时，跳过循环开始时的第一次轮询，
            -- 否则"一次一条"模式下同一批消息会被送进两轮。
            skipNow <- atomicModifyIORef' skip (\previous -> (False, previous))
            if skipNow
              then pure []
              else drainSteering agent
        , getFollowUpMessages = Just (drainFollowUp agent)
        , toolExecution = settings.toolExecution
        , beforeToolCall = settings.beforeToolCall
        , afterToolCall = settings.afterToolCall
        , options =
            defaultSimpleStreamOptions
              { Luwu.Ai.Options.reasoning = case state.thinkingLevel of
                  Off -> Nothing
                  level -> Just level
              , Luwu.Ai.Options.sessionId = settings.sessionId
              , Luwu.Ai.Options.thinkingBudgets = settings.thinkingBudgets
              , Luwu.Ai.Options.transport = settings.transport
              , Luwu.Ai.Options.maxTokens = request.requestMaxTokens
              , Luwu.Ai.Options.temperature = request.requestTemperature
              , Luwu.Ai.Options.timeoutMs = request.requestTimeoutMs
              , Luwu.Ai.Options.maxRetries = request.requestMaxRetries
              , Luwu.Ai.Options.maxRetryDelayMs = settings.maxRetryDelayMs
              , Luwu.Ai.Options.identity = settings.identity
              , Luwu.Ai.Options.onPayload = settings.onPayload
              , Luwu.Ai.Options.onResponse = settings.onResponse
              , Luwu.Ai.Options.onProviderStreamEvent = settings.onProviderStreamEvent
              }
        }
    , settings.streamFunction
    )

-- | 用本次运行独享的余量计数；底层循环对每个结束的模型轮只调用一次此钩子。
withTurnLimit :: Maybe Int -> Maybe (FinishTurn c) -> IO (Maybe (FinishTurn c))
withTurnLimit Nothing hook = pure hook
withTurnLimit (Just limit) hook = do
  remaining <- newIORef (max 1 limit)
  pure $ Just \turn signal -> do
    decision <- maybe (pure Nothing) (\finish -> finish turn signal) hook
    atLimit <- atomicModifyIORef' remaining (\left -> (max 0 (left - 1), left <= 1))
    pure (if atLimit then Just EndTurn else decision)

--------------------------------------------------------------------------------
-- 控制
--------------------------------------------------------------------------------

-- | 当前运行的中止信号；没有运行时为 @Nothing@。
agentSignal :: Agent c -> IO (Maybe AbortSignal)
agentSignal agent = do
  active <- aiActiveRun <$> readInternal agent
  pure ((\run -> run.runController.signal) <$> active)

-- | 中止当前运行（若有）。
abort :: Agent c -> IO ()
abort agent = do
  active <- aiActiveRun <$> readInternal agent
  forM_ active (Signal.abort . runController)

-- | 等当前运行连同它的 @agent_end@ 监听器一起结束。没有运行时立即返回。
waitForIdle :: Agent c -> IO ()
waitForIdle agent = do
  -- 先记下当前运行；不能在同一事务里等待，否则事务重试时可能读到后续运行。
  active <- aiActiveRun <$> readInternal agent
  forM_ active (atomically . readTMVar . runDone)

--------------------------------------------------------------------------------
-- 转向消息与追加消息
--------------------------------------------------------------------------------

getSteeringMode :: Agent c -> IO QueueMode
getSteeringMode agent = do
  internal <- readInternal agent
  pure internal.aiSteering.queueMode

setSteeringMode :: Agent c -> QueueMode -> IO ()
setSteeringMode agent mode = modifyInternal agent (\internal -> internal{aiSteering = (internal.aiSteering){queueMode = mode}})

getFollowUpMode :: Agent c -> IO QueueMode
getFollowUpMode agent = do
  internal <- readInternal agent
  pure internal.aiFollowUp.queueMode

setFollowUpMode :: Agent c -> QueueMode -> IO ()
setFollowUpMode agent mode = modifyInternal agent (\internal -> internal{aiFollowUp = (internal.aiFollowUp){queueMode = mode}})

-- | 排入一条转向消息：当前这轮的工具调用执行完之后注入对话。
steer :: Agent c -> Message c -> IO ()
steer agent message = modifyInternal agent (\internal -> internal{aiSteering = enqueue message internal.aiSteering})

-- | 排入一条追加消息：智能体本来要停下之后才处理。
followUp :: Agent c -> Message c -> IO ()
followUp agent message = modifyInternal agent (\internal -> internal{aiFollowUp = enqueue message internal.aiFollowUp})

clearSteeringQueue :: Agent c -> IO ()
clearSteeringQueue agent = modifyInternal agent (\internal -> internal{aiSteering = (internal.aiSteering){queueItems = Seq.empty}})

clearFollowUpQueue :: Agent c -> IO ()
clearFollowUpQueue agent = modifyInternal agent (\internal -> internal{aiFollowUp = (internal.aiFollowUp){queueItems = Seq.empty}})

-- | 清空两个队列。
clearAllQueues :: Agent c -> IO ()
clearAllQueues agent = modifyInternal agent clearQueues

clearQueues :: AgentInternal c -> AgentInternal c
clearQueues internal =
  internal
    { aiSteering = (internal.aiSteering){queueItems = Seq.empty}
    , aiFollowUp = (internal.aiFollowUp){queueItems = Seq.empty}
    }

-- | 任一队列里是否还有消息。
hasQueuedMessages :: Agent c -> IO Bool
hasQueuedMessages agent = do
  internal <- readInternal agent
  pure (not (Seq.null internal.aiSteering.queueItems) || not (Seq.null internal.aiFollowUp.queueItems))

-- | 预览下一次会选中的排队消息（先转向、后追加），不消耗它们。
peekQueuedMessages :: Agent c -> IO [Message c]
peekQueuedMessages agent = do
  internal <- readInternal agent
  pure $ case peekQueue internal.aiSteering of
    [] -> peekQueue internal.aiFollowUp
    steering -> steering

-- | 原子地排空转向队列。
drainSteering :: Agent c -> IO [Message c]
drainSteering agent =
  atomically $ stateTVar agent.agentInternal \internal ->
    let (taken, queue) = drainQueue internal.aiSteering
     in (taken, internal{aiSteering = queue})

-- | 原子地排空追加队列。
drainFollowUp :: Agent c -> IO [Message c]
drainFollowUp agent =
  atomically $ stateTVar agent.agentInternal \internal ->
    let (taken, queue) = drainQueue internal.aiFollowUp
     in (taken, internal{aiFollowUp = queue})
