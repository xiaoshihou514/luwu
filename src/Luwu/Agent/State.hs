-- | 智能体的公开状态，以及如何由初始状态得到它。
module Luwu.Agent.State (
  AgentState (..),
  AgentInitialState (..),
  emptyInitialState,
  initialAgentState,
  defaultModel,
) where

import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Luwu.Agent.Tool (SomeTool, someToolDeclaration)
import Luwu.Ai.Message (Message (..))
import Luwu.Ai.Model (Api (..), Model (..), ModelCost (..), ProviderId (..), ThinkingLevel (..))
import Luwu.Ai.Transcript (createInitialSystemMessage)
import Prelude

{- | 智能体某一时刻的状态快照。

上游把 @systemPrompt@ 作为只读的访问器属性放在状态里，每次读取都重放对话记录；
这里不把它存进状态，它始终可以由 @messages@ 得到（见 Luwu.Agent 的 @agentSystemPrompt@）。
-}
data AgentState c = AgentState
  { model :: Model
  -- ^ 之后各轮使用的模型。
  , thinkingLevel :: ThinkingLevel
  -- ^ 之后各轮请求的思考强度。
  , tools :: [SomeTool]
  -- ^ 可执行的工具。它与对话记录的系统消息所声明的工具不同时，下一次请求之前先用一条系统消息向模型宣告差异。
  , messages :: [Message c]
  -- ^ 对话记录。系统消息承载提示词与工具声明。
  , isStreaming :: Bool
  -- ^ 正在处理一次提示或续跑。直到被等待的 @agent_end@ 监听器完成之前都保持为 True。
  , streamingMessage :: Maybe (Message c)
  -- ^ 当前正在流式生成的部分助手消息（若有）。
  , pendingToolCalls :: Set Text
  -- ^ 正在执行的工具调用编号。
  , errorMessage :: Maybe Text
  -- ^ 最近一次失败或被中止的助手轮次的错误信息（若有）。
  }

-- | 构造智能体时的初始状态，全部可选。
data AgentInitialState c = AgentInitialState
  { initialSystemPrompt :: Maybe Text
  -- ^ 系统提示词。它与 @initialTools@ 成为开头的一条系统消息，除非 @initialMessages@ 已经以系统消息开头。
  , initialModel :: Maybe Model
  , initialThinkingLevel :: Maybe ThinkingLevel
  , initialTools :: Maybe [SomeTool]
  , initialMessages :: Maybe [Message c]
  }

-- | 什么都不指定。
emptyInitialState :: AgentInitialState c
emptyInitialState =
  AgentInitialState
    { initialSystemPrompt = Nothing
    , initialModel = Nothing
    , initialThinkingLevel = Nothing
    , initialTools = Nothing
    , initialMessages = Nothing
    }

-- | 由初始状态得到智能体的状态：运行期字段清零，模型与思考强度取缺省。
initialAgentState :: AgentInitialState c -> AgentState c
initialAgentState initial =
  AgentState
    { model = fromMaybe defaultModel initial.initialModel
    , thinkingLevel = fromMaybe Off initial.initialThinkingLevel
    , tools
    , messages
    , isStreaming = False
    , streamingMessage = Nothing
    , pendingToolCalls = Set.empty
    , errorMessage = Nothing
    }
 where
  tools = fromMaybe [] initial.initialTools
  base = fromMaybe [] initial.initialMessages
  -- 对话记录已经以系统消息开头时，不再另加一条。
  messages = case createInitialSystemMessage initial.initialSystemPrompt (Just (map someToolDeclaration tools)) of
    Just message | not (startsWithSystem base) -> MSystem message : base
    _ -> base
  startsWithSystem (MSystem _ : _) = True
  startsWithSystem _ = False

-- | 没有指定模型时使用的占位模型。
defaultModel :: Model
defaultModel =
  Model
    { modelId = "unknown"
    , modelName = "unknown"
    , api = Api "unknown"
    , provider = ProviderId "unknown"
    , baseUrl = ""
    , input = []
    , inputLimits = Nothing
    , cost = ModelCost 0 0 0 0 Nothing Nothing
    , headers = Nothing
    , rank = Nothing
    , label = Nothing
    , reasoning = False
    , thinkingLevelMap = Nothing
    , promptCache = Nothing
    , contextWindow = 0
    , maxTokens = 0
    , samplingParams = Nothing
    , samplingParamsByThinkingLevel = Nothing
    , compat = Nothing
    }
