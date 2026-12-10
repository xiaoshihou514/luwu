{- | 低层智能体循环的配置：模型、消息转换、各种钩子与队列的来源。

上游把这些写在 @AgentLoopConfig@ 里，并通过 @extends SimpleStreamOptions@ 把请求选项混在同一个对象中；
这里把请求选项收进 @options@ 一个字段。
-}
module Luwu.Agent.Config (
  -- * 模式
  QueueMode (..),

  -- * 流函数
  StreamFn,

  -- * 上下文
  AgentContext (..),

  -- * 钩子
  BeforeToolCallContext (..),
  BeforeToolCallDecision (..),
  BeforeToolCall,
  blockedReason,
  AfterToolCallContext (..),
  AfterToolCallResult (..),
  noOverrides,
  AfterToolCall,

  -- * 轮次
  AgentTurnContext (..),
  AgentTurnDecision (..),
  FinishTurn,
  AgentLoopTurnUpdate (..),
  noTurnUpdate,
  AgentRequestUpdate (..),
  noRequestUpdate,
  PrepareRequestContext (..),
  PrepareRequest,
  PrepareNextTurn,

  -- * 配置
  AgentLoopConfig (..),
  agentLoopConfig,
  defaultConvertToLlm,
) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Luwu.Agent.Tool (SomeTool, ToolExecutionMode (..), ToolResult)
import Luwu.Ai.Abort (AbortSignal)
import Luwu.Ai.Content (ToolCall, ToolResultContent)
import Luwu.Ai.EventStream (AssistantMessageEventStream)
import Luwu.Ai.Json (JsonValue)
import Luwu.Ai.Message (AssistantMessage, Message, PlainMessage, ToolResultMessage, toPlain)
import Luwu.Ai.Model (Model, ProviderId, ThinkingLevel)
import Luwu.Ai.Options (SimpleStreamOptions, defaultSimpleStreamOptions)
import Luwu.Ai.Transcript (TranscriptContext)
import Luwu.Ai.Usage (Usage)
import Prelude

--------------------------------------------------------------------------------
-- 模式
--------------------------------------------------------------------------------

-- | 排队消息在一次排空点注入多少。
data QueueMode
  = -- | 全部注入。
    DrainAll
  | -- | 只注入最早的一条，其余留给之后的排空点。
    OneAtATime
  deriving stock (Eq, Ord, Show, Enum, Bounded)

--------------------------------------------------------------------------------
-- 流函数
--------------------------------------------------------------------------------

{- | 循环使用的流函数。@Models.streamSimple@ 满足这个形状。

它收到的是规范化的对话记录：系统提示词与工具声明由对话记录里的系统消息携带，
不经 @context@ 的其他字段传递。

契约：

- 请求、模型、运行时的失败不得以异常抛出；
- 返回一个助手消息事件流，失败通过协议事件编码：以 @stopReason@ 为失败的最终助手消息结束，
  并带有 @errorMessage@。
-}
type StreamFn = Model -> TranscriptContext -> SimpleStreamOptions -> IO AssistantMessageEventStream

--------------------------------------------------------------------------------
-- 上下文
--------------------------------------------------------------------------------

-- | 传给低层循环的上下文快照。
data AgentContext c = AgentContext
  { messages :: [Message c]
  -- ^ 模型可见的对话记录。
  , tools :: [SomeTool]
  -- ^ 这次运行可以执行的工具。
  }

--------------------------------------------------------------------------------
-- 钩子
--------------------------------------------------------------------------------

-- | 传给 @beforeToolCall@ 的上下文。
data BeforeToolCallContext c = BeforeToolCallContext
  { assistantMessage :: AssistantMessage
  -- ^ 发出这次工具调用的助手消息。
  , toolCall :: ToolCall
  -- ^ 助手消息里的原始调用块。
  , args :: JsonValue
  -- ^ 已按目标工具的模式校验的参数。
  , context :: AgentContext c
  -- ^ 准备这次调用时的智能体上下文。
  }

-- | @beforeToolCall@ 的决定。
data BeforeToolCallDecision
  = -- | 照常执行。
    Proceed
  | {- | 照常执行，但换用给出的参数：不再按模式校验，只经工具的解码器转换。
    上游靠原地修改 @args@ 做到这一点，这里改为显式返回。
    -}
    RewriteArguments !JsonValue
  | {- | 拦截这次调用：出错的结果里显示的说明（缺省见 'blockedReason'），
    以及被拦下的这次调用是否建议在本批工具之后停下。
    -}
    Block (Maybe Text) Bool

-- | 拦截时没有给出说明所用的默认文本。
blockedReason :: Text
blockedReason = "Tool execution was blocked"

{- | 在参数校验之后、工具执行之前调用。拦截后的结果可以带上 @terminate@，参与"整批都要求停下才停下"的规则。
钩子收到中止信号，并自行负责尊重它。
-}
type BeforeToolCall c = BeforeToolCallContext c -> AbortSignal -> IO BeforeToolCallDecision

-- | 传给 @afterToolCall@ 的上下文。
data AfterToolCallContext c = AfterToolCallContext
  { assistantMessage :: AssistantMessage
  -- ^ 发出这次工具调用的助手消息。
  , toolCall :: ToolCall
  -- ^ 交给 @execute@ 的那个调用（垫片修补之后的）。
  , args :: JsonValue
  -- ^ 通过模式校验的参数。
  , result :: ToolResult
  -- ^ 执行得到的、尚未被任何覆盖改写的结果。
  , isError :: Bool
  -- ^ 这个结果目前是否被当作出错。
  , context :: AgentContext c
  -- ^ 收尾这次调用时的智能体上下文。
  }

-- | @afterToolCall@ 返回的字段级覆盖。@Nothing@ 保持原值；没有深合并。
data AfterToolCallResult = AfterToolCallResult
  { content :: Maybe [ToolResultContent]
  -- ^ 提供即整体替换返回给模型的内容。
  , details :: Maybe JsonValue
  -- ^ 提供即整体替换细节。
  , structuredContent :: Maybe JsonValue
  {- ^ 提供即替换。只换了 @content@ 而没一并给出它时，原有的结构化内容被丢弃，因为它可能不再匹配内容；
  要保留就把它一并返回。
  -}
  , isError :: Maybe Bool
  -- ^ 提供即替换出错标记。
  , usage :: Maybe Usage
  -- ^ 提供即替换工具结果的用量。
  , terminate :: Maybe Bool
  -- ^ 提供即替换"本批之后停下"的提示。
  }
  deriving stock (Eq, Show)

-- | 什么都不覆盖。
noOverrides :: AfterToolCallResult
noOverrides = AfterToolCallResult Nothing Nothing Nothing Nothing Nothing Nothing

{- | 在工具执行结束之后、@tool_execution_end@ 与工具结果消息事件之前调用。
钩子收到中止信号，并自行负责尊重它。
-}
type AfterToolCall c = AfterToolCallContext c -> AbortSignal -> IO (Maybe AfterToolCallResult)

--------------------------------------------------------------------------------
-- 轮次
--------------------------------------------------------------------------------

-- | 一轮完成时的上下文，传给 @finishTurn@ 与 @prepareNextTurn@。
data AgentTurnContext c = AgentTurnContext
  { message :: AssistantMessage
  -- ^ 结束这一轮的助手消息。
  , toolResults :: [ToolResultMessage]
  -- ^ 这一轮产生的工具结果消息。
  , context :: AgentContext c
  -- ^ 助手消息与工具结果都追加之后的智能体上下文。
  , newMessages :: [Message c]
  -- ^ 循环在此刻退出时这次调用将返回的消息。提示词运行包含最初的提示消息；续跑不包含原有的上下文消息。
  }

-- | @finishTurn@ 的决定。
data AgentTurnDecision
  = {- | 保证再发一次模型请求：工具结果、转向消息或追加消息的排程已经带来的请求可以顶替它，
    否则循环用当前上下文多发一次。
    -}
    ContinueTurn
  | -- | 立刻结束这次运行：不再轮询队列，也不再准备下一轮。
    EndTurn
  deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | 一轮的助手消息与全部工具结果都已发出之后、@turn_end@ 之前调用。对正常的、出错的、被中止的响应都会调用；
出错与被中止的响应仍然是硬退出，它们的决定被忽略。
-}
type FinishTurn c = AgentTurnContext c -> AbortSignal -> IO (Maybe AgentTurnDecision)

-- | 进入下一轮之前用来替换运行时状态的值。@Nothing@ 表示保持不变。
data AgentLoopTurnUpdate c = AgentLoopTurnUpdate
  { turnContext :: Maybe (AgentContext c)
  -- ^ 下一次模型请求使用的上下文。
  , turnMessages :: Maybe [Message c]
  -- ^ 在下一次请求之前追加的消息，带正常的生命周期事件。
  , turnModel :: Maybe Model
  -- ^ 下一次请求使用的模型。
  , turnThinkingLevel :: Maybe ThinkingLevel
  -- ^ 下一次请求的思考强度；'Off' 表示不思考。
  }

-- | 什么都不替换。
noTurnUpdate :: AgentLoopTurnUpdate c
noTurnUpdate = AgentLoopTurnUpdate Nothing Nothing Nothing Nothing

-- | 发出请求之前用来替换运行时状态的值（与 @AgentLoopTurnUpdate@ 相同，只是没有要追加的消息）。
data AgentRequestUpdate c = AgentRequestUpdate
  { requestContext :: Maybe (AgentContext c)
  -- ^ 这次请求使用的上下文。
  , requestModel :: Maybe Model
  -- ^ 这次请求使用的模型。
  , requestThinkingLevel :: Maybe ThinkingLevel
  -- ^ 这次请求的思考强度；'Off' 表示不思考。
  }

-- | 什么都不替换。
noRequestUpdate :: AgentRequestUpdate c
noRequestUpdate = AgentRequestUpdate Nothing Nothing Nothing

-- | 即将发出模型请求时的运行时状态。
data PrepareRequestContext c = PrepareRequestContext
  { currentContext :: AgentContext c
  -- ^ 即将用于这次请求的上下文。
  , currentModel :: Model
  -- ^ 即将用于这次请求的模型。
  , currentThinkingLevel :: ThinkingLevel
  -- ^ 即将用于这次请求的思考强度。
  }

{- | 每一次模型请求之前立即调用，包括第一次。待处理的消息此时已经追加并发出。
返回的上下文、模型与思考强度替换这次以及之后请求的运行时取值。这个钩子不轮询队列。
-}
type PrepareRequest c = PrepareRequestContext c -> AbortSignal -> IO (Maybe (AgentRequestUpdate c))

-- | @turn_end@ 之后、循环还要继续时，下一轮开始之前调用。
type PrepareNextTurn c = AgentTurnContext c -> IO (Maybe (AgentLoopTurnUpdate c))

--------------------------------------------------------------------------------
-- 配置
--------------------------------------------------------------------------------

-- | 低层循环的配置。
data AgentLoopConfig c = AgentLoopConfig
  { model :: Model
  , convertToLlm :: [Message c] -> IO [PlainMessage]
  {- ^ 每次模型请求之前，把智能体消息转换成模型能理解的消息。无法转换的消息（例如只供界面用的通知、
  状态消息）应当滤掉。契约：不得抛出，返回安全的回退值；抛出会中断低层循环，事件序列不完整。
  -}
  , transformContext :: Maybe ([Message c] -> AbortSignal -> IO [Message c])
  {- ^ 在 @convertToLlm@ 之前对上下文做的变换：管理上下文窗口（裁剪旧消息）、注入外部上下文。
  契约：不得抛出。
  -}
  , getApiKey :: Maybe (ProviderId -> IO (Maybe Text))
  -- ^ 每次请求动态解析接口密钥，适用于长任务中途会过期的短期令牌。没有可用密钥时返回 @Nothing@。
  , finishTurn :: Maybe (FinishTurn c)
  -- ^ 一轮完成时调用。'EndTurn' 在 @turn_end@ 之后立刻结束运行；'ContinueTurn' 保证再一次请求。
  , prepareRequest :: Maybe (PrepareRequest c)
  , prepareNextTurn :: Maybe (PrepareNextTurn c)
  , getSteeringMessages :: Maybe (IO [Message c])
  -- ^ 返回运行中途要注入对话的转向消息。没有时返回空列表。
  , getFollowUpMessages :: Maybe (IO [Message c])
  -- ^ 返回智能体本来要停下之后才处理的追加消息。没有时返回空列表。
  , toolExecution :: ToolExecutionMode
  -- ^ 工具执行模式，缺省为 'Parallel'。
  , beforeToolCall :: Maybe (BeforeToolCall c)
  , afterToolCall :: Maybe (AfterToolCall c)
  , options :: SimpleStreamOptions
  -- ^ 转发给流函数的请求选项。
  }

-- | 只有模型与消息转换函数的配置：并行执行工具，没有钩子，没有队列，不带请求选项。
agentLoopConfig :: Model -> ([Message c] -> IO [PlainMessage]) -> AgentLoopConfig c
agentLoopConfig model convertToLlm =
  AgentLoopConfig
    { model
    , convertToLlm
    , transformContext = Nothing
    , getApiKey = Nothing
    , finishTurn = Nothing
    , prepareRequest = Nothing
    , prepareNextTurn = Nothing
    , getSteeringMessages = Nothing
    , getFollowUpMessages = Nothing
    , toolExecution = Parallel
    , beforeToolCall = Nothing
    , afterToolCall = Nothing
    , options = defaultSimpleStreamOptions
    }

-- | 缺省的消息转换：丢弃自定义消息，标准消息原样通过。
defaultConvertToLlm :: [Message c] -> IO [PlainMessage]
defaultConvertToLlm = pure . mapMaybe toPlain
