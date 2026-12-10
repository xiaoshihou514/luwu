{- | 消息：对话记录的四类标准消息，以及带应用自定义消息的扩展。

上游用 TypeScript 的接口联合 @Message = SystemMessage | UserMessage | AssistantMessage | ToolResultMessage@，
自定义消息靠全局的声明合并（declaration merging）混入 @AgentMessage@。这里改为给类型加一个参数：

> Message c

@c@ 是应用自己的自定义消息类型；不需要自定义消息时用 @Message Void@（别名 @PlainMessage@），
它装不下任何自定义消息。
-}
module Luwu.Ai.Message (
  -- * 停止原因
  StopReason (..),
  DoneReason (..),
  ErrorReason (..),
  isFailure,

  -- * 系统消息
  SystemMessage (..),
  SystemContent (..),
  SectionUpdates (..),
  systemMessage,

  -- * 用户消息
  UserMessage (..),
  UserMessageContent (..),
  userMessage,

  -- * 助手消息
  AssistantMessage (..),
  assistantMessage,
  Diagnostic (..),
  DiagnosticErrorInfo (..),
  DeferredHandle (..),

  -- * 工具结果消息
  ToolResultMessage (..),
  NestedToolCalls (..),
  NestedToolCallRecord (..),
  NestedCallStatus (..),
  toolResultMessage,

  -- * 带自定义消息的联合
  Message (..),
  PlainMessage,
  standardRole,
  toPlain,
) where

import Control.Applicative ((<|>))
import Data.Aeson (
  FromJSON (..),
  Options (..),
  ToJSON (..),
  Value (..),
  genericParseJSON,
  genericToEncoding,
  genericToJSON,
  object,
  toEncoding,
  withObject,
  (.:),
  (.=),
 )
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Void (Void)
import GHC.Generics (Generic)
import Luwu.Ai.Content (AssistantContent, TextContent, ToolCall (..), ToolResultContent, UserContent)
import Luwu.Ai.Json (JsonObject, JsonValue, parseTagTable, recordOptions, recordParseJSON, recordToEncoding, recordToJSON, tagTable, tagToJSON)
import Luwu.Ai.Model (Api, ProviderId, ThinkingLevel)
import Luwu.Ai.Time (Milliseconds, Timestamp)
import Luwu.Ai.Tool (Tool, ToolReference)
import Luwu.Ai.Usage (Usage, emptyUsage)
import Prelude

--------------------------------------------------------------------------------
-- 停止原因
--------------------------------------------------------------------------------

{- | 助手消息停止的原因。

上游是一个扁平的字符串联合；这里把"正常结束"与"失败"的取值各自收进一个子类型，
于是"带着 errorMessage 的 done 事件"这类状态无法表示。
-}
data StopReason
  = -- | 仍在生成。
    Pending
  | -- | 正常结束。
    Completed DoneReason
  | -- | 失败结束。
    Failed ErrorReason
  deriving stock (Eq, Ord, Show)

-- | 正常结束的原因。
data DoneReason = Stop | Length | ToolUse | Deferred
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 失败结束的原因。
data ErrorReason = Errored | Aborted
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 是否为失败结束（出错或被中止）。
isFailure :: StopReason -> Bool
isFailure (Failed _) = True
isFailure _ = False

doneReasonTag :: DoneReason -> Text
doneReasonTag Stop = "stop"
doneReasonTag Length = "length"
doneReasonTag ToolUse = "toolUse"
doneReasonTag Deferred = "deferred"

errorReasonTag :: ErrorReason -> Text
errorReasonTag Errored = "error"
errorReasonTag Aborted = "aborted"

instance ToJSON DoneReason where
  toJSON = tagToJSON doneReasonTag
  toEncoding = toEncoding . doneReasonTag

instance FromJSON DoneReason where
  parseJSON = parseTagTable "DoneReason" (tagTable doneReasonTag)

instance ToJSON ErrorReason where
  toJSON = tagToJSON errorReasonTag
  toEncoding = toEncoding . errorReasonTag

instance FromJSON ErrorReason where
  parseJSON = parseTagTable "ErrorReason" (tagTable errorReasonTag)

instance ToJSON StopReason where
  toJSON Pending = String "pending"
  toJSON (Completed reason) = toJSON reason
  toJSON (Failed reason) = toJSON reason
  toEncoding Pending = toEncoding ("pending" :: Text)
  toEncoding (Completed reason) = toEncoding reason
  toEncoding (Failed reason) = toEncoding reason

instance FromJSON StopReason where
  parseJSON value = do
    tag <- parseJSON value
    case tag :: Text of
      "pending" -> pure Pending
      _ -> (Completed <$> parseJSON value) <|> (Failed <$> parseJSON value)

--------------------------------------------------------------------------------
-- 系统消息
--------------------------------------------------------------------------------

{- | 某一时刻的系统指令与工具声明。

对话记录开头的第一条系统消息是系统提示词；之后的系统消息修改它：@content@ 追加指令，
@sections@ 按名字替换或删除提示词小节，@toolsAdded@ 与 @toolsRemoved@ 改变可用工具。
按顺序重放全部系统消息，就得到当前的提示词与工具集。
-}
data SystemMessage = SystemMessage
  { systemContent :: SystemContent
  -- ^ 指令文本。开头那条是基础提示词，之后的消息是补充指令。
  , sections :: Maybe SectionUpdates
  -- ^ 有名字、有顺序的提示词小节，按原样渲染在 @content@ 之后。值为 @Nothing@ 表示删除该小节。
  , toolsAdded :: Maybe [Tool]
  -- ^ 自此刻起可用的完整工具定义。
  , toolsRemoved :: Maybe [ToolReference]
  -- ^ 自此刻起不再可用的工具。
  , timestamp :: Timestamp
  }
  deriving stock (Eq, Show, Generic)

-- | 四种消息共用的 JSON 选项：内容字段的键都是 @content@。
messageOptions :: Options
messageOptions =
  recordOptions
    { fieldLabelModifier = \field ->
        if field `elem` ["systemContent", "userContent", "assistantContent", "toolResultContent"]
          then "content"
          else field
    }

-- | 系统消息的内容：纯文本，或带签名的文本块。
data SystemContent
  = PromptText Text
  | PromptBlocks [TextContent]
  deriving stock (Eq, Show, Generic)

instance ToJSON SystemContent where
  toJSON (PromptText t) = String t
  toJSON (PromptBlocks blocks) = toJSON blocks
  toEncoding (PromptText t) = toEncoding t
  toEncoding (PromptBlocks blocks) = toEncoding blocks

instance FromJSON SystemContent where
  parseJSON (String t) = pure (PromptText t)
  parseJSON v = PromptBlocks <$> parseJSON v

{- | 提示词小节的更新，按调用方给出的顺序渲染。@Nothing@ 表示删除该小节。

顺序只保存在内存里：aeson 的 JSON 对象按键名排序，经 JSON 往返之后顺序变成按键名排序。
-}
newtype SectionUpdates = SectionUpdates {sectionEntries :: [(Text, Maybe Text)]}
  deriving stock (Eq, Show)

instance ToJSON SectionUpdates where
  toJSON (SectionUpdates entries) = object [fromText name .= value | (name, value) <- entries]
  toEncoding = toEncoding . toJSON

instance FromJSON SectionUpdates where
  parseJSON = withObject "SectionUpdates" $ \obj ->
    SectionUpdates
      <$> mapM (\(key, value) -> (,) (toText key) <$> parseJSON value) (KeyMap.toList obj)

instance ToJSON SystemMessage where
  toJSON = genericToJSON messageOptions
  toEncoding = genericToEncoding messageOptions

instance FromJSON SystemMessage where
  parseJSON = genericParseJSON messageOptions

-- | 文本内容的系统消息。
systemMessage :: Timestamp -> Text -> Message c
systemMessage at text =
  MSystem
    SystemMessage
      { systemContent = PromptText text
      , sections = Nothing
      , toolsAdded = Nothing
      , toolsRemoved = Nothing
      , timestamp = at
      }

--------------------------------------------------------------------------------
-- 用户消息
--------------------------------------------------------------------------------

-- | 用户消息。
data UserMessage = UserMessage
  { userContent :: UserMessageContent
  , timestamp :: Timestamp
  }
  deriving stock (Eq, Show, Generic)

-- | 用户消息的内容：纯文本，或文本块与图片块。
data UserMessageContent
  = UserText Text
  | UserBlocks [UserContent]
  deriving stock (Eq, Show, Generic)

instance ToJSON UserMessageContent where
  toJSON (UserText t) = String t
  toJSON (UserBlocks blocks) = toJSON blocks
  toEncoding (UserText t) = toEncoding t
  toEncoding (UserBlocks blocks) = toEncoding blocks

instance FromJSON UserMessageContent where
  parseJSON (String t) = pure (UserText t)
  parseJSON v = UserBlocks <$> parseJSON v

instance ToJSON UserMessage where
  toJSON = genericToJSON messageOptions
  toEncoding = genericToEncoding messageOptions

instance FromJSON UserMessage where
  parseJSON = genericParseJSON messageOptions

-- | 文本内容的用户消息。
userMessage :: Timestamp -> Text -> Message c
userMessage at text = MUser UserMessage{userContent = UserText text, timestamp = at}

--------------------------------------------------------------------------------
-- 助手消息
--------------------------------------------------------------------------------

-- | 一次模型响应，或由一次运行失败生成的替代消息。
data AssistantMessage = AssistantMessage
  { assistantContent :: [AssistantContent]
  , api :: Api
  , provider :: ProviderId
  , model :: Text
  -- ^ 请求的模型编号。
  , responseModel :: Maybe Text
  -- ^ 提供方实际报告的模型，可能与请求的 @model@ 相同。
  , responseId :: Maybe Text
  -- ^ 提供方的响应或消息编号（若其接口提供）。
  , providerThinkingLevel :: Maybe Text
  -- ^ 提供方原生的思考强度；旧响应或不受管理的响应没有。
  , thinkingLevel :: Maybe ThinkingLevel
  -- ^ 智能体循环为本响应请求的思考强度；循环之外与旧响应没有。
  , diagnostics :: Maybe [Diagnostic]
  -- ^ 针对失败与恢复的、已脱敏的提供方或运行时诊断。
  , usage :: Usage
  , stopReason :: StopReason
  , deferred :: Maybe DeferredHandle
  , errorMessage :: Maybe Text
  , rawStopReason :: Maybe Text
  , endTurn :: Maybe Bool
  -- ^ 提供方对"模型是否明确结束了本轮"的标记；仅供调试，不影响控制流。
  , timestamp :: Timestamp
  -- ^ 请求开始的时间。
  , durationMs :: Maybe Milliseconds
  -- ^ 从 @timestamp@ 到响应结束的时长，由单调时钟测得。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AssistantMessage where
  toJSON = genericToJSON messageOptions
  toEncoding = genericToEncoding messageOptions

instance FromJSON AssistantMessage where
  parseJSON = genericParseJSON messageOptions

-- | 最小的助手消息：给定内容、提供方与模型，零用量、正常结束，其余字段为空。
assistantMessage :: Timestamp -> Api -> ProviderId -> Text -> [AssistantContent] -> AssistantMessage
assistantMessage at api provider model content =
  AssistantMessage
    { assistantContent = content
    , api
    , provider
    , model
    , responseModel = Nothing
    , responseId = Nothing
    , providerThinkingLevel = Nothing
    , thinkingLevel = Nothing
    , diagnostics = Nothing
    , usage = emptyUsage
    , stopReason = Completed Stop
    , deferred = Nothing
    , errorMessage = Nothing
    , rawStopReason = Nothing
    , endTurn = Nothing
    , timestamp = at
    , durationMs = Nothing
    }

-- | 针对失败或恢复的诊断记录，已脱敏。
data Diagnostic = Diagnostic
  { kind :: Text
  -- ^ 诊断种类，JSON 键为 @type@。
  , timestamp :: Timestamp
  , errorInfo :: Maybe DiagnosticErrorInfo
  -- ^ JSON 键为 @error@。
  , details :: Maybe JsonObject
  }
  deriving stock (Eq, Show, Generic)

-- | 被抛出的错误的摘要。
data DiagnosticErrorInfo = DiagnosticErrorInfo
  { name :: Maybe Text
  , message :: Text
  , stack :: Maybe Text
  , code :: Maybe JsonValue
  -- ^ 字符串或数字。
  }
  deriving stock (Eq, Show, Generic)

diagnosticOptions :: Options
diagnosticOptions =
  recordOptions
    { omitNothingFields = True
    , fieldLabelModifier = \field -> if field == "kind" then "type" else if field == "errorInfo" then "error" else field
    }

instance ToJSON Diagnostic where
  toJSON = genericToJSON diagnosticOptions
  toEncoding = genericToEncoding diagnosticOptions

instance FromJSON Diagnostic where
  parseJSON = genericParseJSON diagnosticOptions

instance ToJSON DiagnosticErrorInfo where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON DiagnosticErrorInfo where
  parseJSON = recordParseJSON

-- | 异步（延迟）响应的句柄。
data DeferredHandle = DeferredHandle
  { provider :: ProviderId
  , modelId :: Text
  , api :: Api
  , handleId :: Text
  -- ^ JSON 键为 @id@；提供方的令牌，例如响应编号或批次编号加行号。
  , expiresAt :: Maybe Timestamp
  , pollAfterMs :: Maybe Int
  , payload :: Maybe JsonValue
  -- ^ JSON 键为 @data@；重建最终助手消息所需的提供方数据。
  }
  deriving stock (Eq, Show, Generic)

deferredOptions :: Options
deferredOptions =
  recordOptions
    { omitNothingFields = True
    , fieldLabelModifier = \field -> if field == "handleId" then "id" else if field == "payload" then "data" else field
    }

instance ToJSON DeferredHandle where
  toJSON = genericToJSON deferredOptions
  toEncoding = genericToEncoding deferredOptions

instance FromJSON DeferredHandle where
  parseJSON = genericParseJSON deferredOptions

--------------------------------------------------------------------------------
-- 工具结果消息
--------------------------------------------------------------------------------

-- | 工具结果消息。
data ToolResultMessage = ToolResultMessage
  { toolCallId :: Text
  , toolName :: Text
  , toolResultContent :: [ToolResultContent]
  -- ^ 返回给模型的文本或图片。
  , details :: Maybe JsonValue
  -- ^ 供界面或日志使用的结构化细节，不发给模型。
  , usage :: Maybe Usage
  -- ^ 工具自身的词元用量（若有），不计入主上下文。
  , nestedCalls :: Maybe NestedToolCalls
  -- ^ 该工具调用其他工具的记录，保留在会话记录里，不发给模型。
  , isError :: Bool
  , timestamp :: Timestamp
  , durationMs :: Maybe Milliseconds
  -- ^ 工具执行的时长，由单调时钟测得。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ToolResultMessage where
  toJSON = genericToJSON messageOptions
  toEncoding = genericToEncoding messageOptions

instance FromJSON ToolResultMessage where
  parseJSON = genericParseJSON messageOptions

-- | 工具调用其他工具的记录。结果不记录。
data NestedToolCalls = NestedToolCalls
  { calls :: [NestedToolCallRecord]
  , complete :: Bool
  -- ^ @False@ 表示有调用被丢弃、参数被省略，或调用当时尚未结束。
  }
  deriving stock (Eq, Show, Generic)

-- | 另一个工具在运行时发出的一次调用。
data NestedToolCallRecord = NestedToolCallRecord
  { callId :: Text
  -- ^ JSON 键为 @id@。
  , callName :: Text
  -- ^ JSON 键为 @name@。
  , arguments :: Maybe JsonObject
  -- ^ 超过大小限制时省略，此时由 @argumentsBytes@ 给出大小。
  , argumentsBytes :: Maybe Int
  -- ^ 参数按 JSON 编码后的 UTF-8 字节数，在 @arguments@ 被省略时给出。
  , status :: NestedCallStatus
  , durationMs :: Maybe Milliseconds
  , callError :: Maybe Text
  -- ^ JSON 键为 @error@；错误文本，已截断。
  }
  deriving stock (Eq, Show, Generic)

-- | 嵌套调用的状态。
data NestedCallStatus = CallOk | CallError | CallUnfinished
  deriving stock (Eq, Ord, Show, Enum, Bounded)

nestedCallStatusTag :: NestedCallStatus -> Text
nestedCallStatusTag CallOk = "ok"
nestedCallStatusTag CallError = "error"
nestedCallStatusTag CallUnfinished = "unfinished"

instance ToJSON NestedCallStatus where
  toJSON = tagToJSON nestedCallStatusTag
  toEncoding = toEncoding . nestedCallStatusTag

instance FromJSON NestedCallStatus where
  parseJSON = parseTagTable "NestedCallStatus" (tagTable nestedCallStatusTag)

nestedRecordOptions :: Options
nestedRecordOptions =
  recordOptions
    { omitNothingFields = True
    , fieldLabelModifier = \field -> case field of
        "callId" -> "id"
        "callName" -> "name"
        "callError" -> "error"
        _ -> field
    }

instance ToJSON NestedToolCallRecord where
  toJSON = genericToJSON nestedRecordOptions
  toEncoding = genericToEncoding nestedRecordOptions

instance FromJSON NestedToolCallRecord where
  parseJSON = genericParseJSON nestedRecordOptions

instance ToJSON NestedToolCalls where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON NestedToolCalls where
  parseJSON = recordParseJSON

-- | 工具结果消息：给定调用、内容与是否出错，其余字段为空。
toolResultMessage :: Timestamp -> ToolCall -> [ToolResultContent] -> Bool -> Message c
toolResultMessage at call content isError =
  MToolResult
    ToolResultMessage
      { toolCallId = call.toolCallId
      , toolName = call.toolCallName
      , toolResultContent = content
      , details = Nothing
      , usage = Nothing
      , nestedCalls = Nothing
      , isError
      , timestamp = at
      , durationMs = Nothing
      }

--------------------------------------------------------------------------------
-- 带自定义消息的联合
--------------------------------------------------------------------------------

-- | 对话记录中的一条消息：四类标准消息之一，或应用自定义的消息 @c@。
data Message c
  = MSystem SystemMessage
  | MUser UserMessage
  | MAssistant AssistantMessage
  | MToolResult ToolResultMessage
  | MCustom c
  deriving stock (Eq, Show, Functor, Foldable)

-- | 不含自定义消息的消息。
type PlainMessage = Message Void

instance (ToJSON c) => ToJSON (Message c) where
  toJSON (MCustom custom) = toJSON custom
  toJSON (MSystem m) = withRole "system" m
  toJSON (MUser m) = withRole "user" m
  toJSON (MAssistant m) = withRole "assistant" m
  toJSON (MToolResult m) = withRole "toolResult" m

instance (FromJSON c) => FromJSON (Message c) where
  parseJSON = parseMessage

-- | 标准消息的角色的名字；自定义消息返回 @Nothing@。
standardRole :: Message c -> Maybe Text
standardRole (MSystem _) = Just "system"
standardRole (MUser _) = Just "user"
standardRole (MAssistant _) = Just "assistant"
standardRole (MToolResult _) = Just "toolResult"
standardRole (MCustom _) = Nothing

-- | 丢弃自定义消息：标准消息原样保留，自定义消息变成 @Nothing@。
toPlain :: Message c -> Maybe PlainMessage
toPlain (MSystem m) = Just (MSystem m)
toPlain (MUser m) = Just (MUser m)
toPlain (MAssistant m) = Just (MAssistant m)
toPlain (MToolResult m) = Just (MToolResult m)
toPlain (MCustom _) = Nothing

--------------------------------------------------------------------------------
-- 内部辅助
--------------------------------------------------------------------------------

-- | 标准消息的 JSON：角色字段在前，其后是消息自身的字段。
withRole :: (ToJSON a) => Text -> a -> Value
withRole role message =
  case toJSON message of
    Object fields -> object (("role" .= role) : KeyMap.toList fields)
    value -> value

-- | 按 @role@ 分派解码；其余角色按自定义消息类型 @c@ 解码。
parseMessage :: (FromJSON c) => Value -> Parser (Message c)
parseMessage value = do
  obj <- parseJSON value
  role <- obj .: "role"
  case role :: Text of
    "system" -> MSystem <$> parseJSON value
    "user" -> MUser <$> parseJSON value
    "assistant" -> MAssistant <$> parseJSON value
    "toolResult" -> MToolResult <$> parseJSON value
    _ -> MCustom <$> parseJSON value
