{- | 智能体循环发出、供界面更新的生命周期事件。

上游是用 @type@ 字符串区分的联合；这里是代数数据类型，事件类型由构造器决定。
-}
module Luwu.Agent.Event (
  AgentEvent (..),
  AgentEventSink,
  eventKind,
) where

import Data.Text (Text)
import Luwu.Agent.Tool (ToolResult)
import Luwu.Ai.Event (AssistantMessageEvent)
import Luwu.Ai.Json (JsonValue)
import Luwu.Ai.Message (AssistantMessage, Message, ToolResultMessage)
import Luwu.Ai.Model (ProviderId)
import Luwu.Ai.Time (Milliseconds)
import Prelude

-- | 智能体事件。@c@ 是应用的自定义消息类型。
data AgentEvent c
  = -- | 开始处理。
    AgentStart
  | -- | 一次运行的最后一个事件，附本次运行产生的消息。等待中的监听器仍算在这次运行的结算之内。
    AgentEnd [Message c]
  | -- | 新的一轮：一次模型请求加上它的工具执行。
    TurnStart
  | -- | 即将调用流函数：提供方和模型编号。每轮至多一次，不代表已收到回应，也不报告提供方内部重试。
    RequestStart !ProviderId !Text
  | -- | 一轮结束：结束这一轮的助手消息，与这一轮产生的工具结果。
    TurnEnd AssistantMessage [ToolResultMessage]
  | -- | 一条消息开始：系统、用户、助手、工具结果消息都算。
    MessageStart (Message c)
  | -- | 仅助手消息：流式响应进行中的部分更新。
    MessageUpdate AssistantMessage AssistantMessageEvent
  | MessageEnd (Message c)
  | -- | 工具开始：调用编号、工具名、模型给出的原始参数。
    ToolExecutionStart !Text !Text !JsonValue
  | -- | 工具执行中报告的部分结果。
    ToolExecutionUpdate !Text !Text !JsonValue !ToolResult
  | -- | 工具结束：结果、是否出错、@execute@ 的耗时（工具没有运行时没有）。
    ToolExecutionEnd !Text !Text !ToolResult !Bool !(Maybe Milliseconds)
  deriving stock (Eq, Show, Functor)

-- | 事件的接收端。循环逐个事件调用它，并且等上一次调用返回后才交付下一个事件。
type AgentEventSink c = AgentEvent c -> IO ()

-- | 事件类型的名字。已有的类型与上游的 @type@ 字段一致；@request_start@ 是陆吾的扩展。
eventKind :: AgentEvent c -> Text
eventKind = \case
  AgentStart -> "agent_start"
  AgentEnd _ -> "agent_end"
  TurnStart -> "turn_start"
  RequestStart{} -> "request_start"
  TurnEnd _ _ -> "turn_end"
  MessageStart _ -> "message_start"
  MessageUpdate _ _ -> "message_update"
  MessageEnd _ -> "message_end"
  ToolExecutionStart{} -> "tool_execution_start"
  ToolExecutionUpdate{} -> "tool_execution_update"
  ToolExecutionEnd{} -> "tool_execution_end"
