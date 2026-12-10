{- | 一次助手响应的事件协议。

成功的流在部分更新之前发出 @Start@，并以 @Done@ 结束；请求在生成开始前就失败时，
流可以直接以 @Error@ 结束。@Done@ 与 @Error@ 不会出现在 @Start@ 之前。

每个事件携带事件发生时的部分消息（"到目前为止的响应"）。上游携带的是一个被原地修改的共享对象；
这里是不可变的快照。
-}
module Luwu.Ai.Event (
  AssistantMessageEvent (..),
  eventTag,
  eventPartial,
  eventMessage,
  isTerminalEvent,
) where

import Data.Text (Text)
import Luwu.Ai.Content (ToolCall)
import Luwu.Ai.Message (AssistantMessage, DoneReason, ErrorReason)
import Prelude

-- | 助手响应流中的一个事件。@Int@ 参数是内容块在 @content@ 中的下标。
data AssistantMessageEvent
  = Start AssistantMessage
  | TextStart !Int AssistantMessage
  | -- | 新增的文本片段。
    TextDelta !Int !Text AssistantMessage
  | -- | 该文本块的完整文本。
    TextEnd !Int !Text AssistantMessage
  | ThinkingStart !Int AssistantMessage
  | ThinkingDelta !Int !Text AssistantMessage
  | ThinkingEnd !Int !Text AssistantMessage
  | ToolCallStart !Int AssistantMessage
  | -- | 新增的参数 JSON 文本片段。
    ToolCallDelta !Int !Text AssistantMessage
  | -- | 最终的工具调用。
    ToolCallEnd !Int ToolCall AssistantMessage
  | -- | 正常结束。
    Done !DoneReason AssistantMessage
  | -- | 失败结束。
    Error !ErrorReason AssistantMessage
  deriving stock (Eq, Show)

-- | 事件类型的名字，与上游的 @type@ 字段一致。
eventTag :: AssistantMessageEvent -> Text
eventTag = \case
  Start _ -> "start"
  TextStart _ _ -> "text_start"
  TextDelta{} -> "text_delta"
  TextEnd{} -> "text_end"
  ThinkingStart _ _ -> "thinking_start"
  ThinkingDelta{} -> "thinking_delta"
  ThinkingEnd{} -> "thinking_end"
  ToolCallStart _ _ -> "toolcall_start"
  ToolCallDelta{} -> "toolcall_delta"
  ToolCallEnd{} -> "toolcall_end"
  Done _ _ -> "done"
  Error _ _ -> "error"

-- | 事件携带的部分消息；结束事件没有。
eventPartial :: AssistantMessageEvent -> Maybe AssistantMessage
eventPartial = \case
  Start partial -> Just partial
  TextStart _ partial -> Just partial
  TextDelta _ _ partial -> Just partial
  TextEnd _ _ partial -> Just partial
  ThinkingStart _ partial -> Just partial
  ThinkingDelta _ _ partial -> Just partial
  ThinkingEnd _ _ partial -> Just partial
  ToolCallStart _ partial -> Just partial
  ToolCallDelta _ _ partial -> Just partial
  ToolCallEnd _ _ partial -> Just partial
  Done _ _ -> Nothing
  Error _ _ -> Nothing

-- | 事件携带的消息：进行中的事件是部分消息，结束事件是最终消息。
eventMessage :: AssistantMessageEvent -> AssistantMessage
eventMessage = \case
  Start partial -> partial
  TextStart _ partial -> partial
  TextDelta _ _ partial -> partial
  TextEnd _ _ partial -> partial
  ThinkingStart _ partial -> partial
  ThinkingDelta _ _ partial -> partial
  ThinkingEnd _ _ partial -> partial
  ToolCallStart _ partial -> partial
  ToolCallDelta _ _ partial -> partial
  ToolCallEnd _ _ partial -> partial
  Done _ message -> message
  Error _ message -> message

-- | 是否为结束事件（@Done@ 或 @Error@）。
isTerminalEvent :: AssistantMessageEvent -> Bool
isTerminalEvent Done{} = True
isTerminalEvent Error{} = True
isTerminalEvent _ = False
