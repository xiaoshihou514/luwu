-- | 陆吾对话记录与白泽流式响应之间的类型适配。
module Luwu.Baize.Internal.Transcript (
  toBaizeContext,
  fromBaizeEvent,
) where

import Baize.Diagnostic qualified as BD
import Baize.Json qualified as BJ
import Baize.ModelSchema qualified as BM
import Baize.Types qualified as B
import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Maybe (fromMaybe)
import Data.Void (absurd)
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event qualified as Event
import Luwu.Ai.Message qualified as Message
import Luwu.Ai.Model qualified as Model
import Luwu.Ai.Time (Milliseconds (..), Timestamp (..))
import Luwu.Ai.Tool qualified as Tool
import Luwu.Ai.Transcript qualified as Transcript
import Luwu.Ai.Usage qualified as Usage
import Prelude

-- | 陆吾已将开头的提示词与工具折入消息；不另设白泽的顶层简写字段。
toBaizeContext :: Transcript.TranscriptContext -> B.Context
toBaizeContext context =
  B.Context
    { B.contextSystemPrompt = Nothing
    , B.contextMessages = map toBaizeMessage context.messages
    , B.contextTools = []
    }

toBaizeMessage :: Message.PlainMessage -> B.Message
toBaizeMessage = \case
  Message.MSystem message -> B.MSystem (toBaizeSystem message)
  Message.MUser message -> B.MUser (toBaizeUser message)
  Message.MAssistant message -> B.MAssistant (toBaizeAssistant message)
  Message.MToolResult message -> B.MToolResult (toBaizeToolResult message)
  Message.MCustom custom -> absurd custom

toBaizeSystem :: Message.SystemMessage -> B.SystemMessage
toBaizeSystem message =
  B.SystemMessage
    { B.smContent = case message.systemContent of
        Message.PromptText text -> B.SystemText text
        Message.PromptBlocks blocks -> B.SystemTextBlocks (map toBaizeText blocks)
    , -- 白泽以空列表表示没有更新；缺席和显式空列表在此合并。
      B.smSections = maybe [] Message.sectionEntries message.sections
    , B.smToolsAdded = maybe [] (map toBaizeTool) message.toolsAdded
    , B.smToolsRemoved = maybe [] (map toBaizeToolReference) message.toolsRemoved
    , B.smTimestamp = timestampMillis message.timestamp
    }

toBaizeUser :: Message.UserMessage -> B.UserMessage
toBaizeUser message =
  B.UserMessage
    { B.umContent = case message.userContent of
        Message.UserText text -> B.UserText text
        Message.UserBlocks blocks -> B.UserBlocks (map toBaizeUserBlock blocks)
    , B.umTimestamp = timestampMillis message.timestamp
    }

toBaizeUserBlock :: Content.UserContent -> B.UserContentBlock
toBaizeUserBlock = \case
  Content.TextBlock block -> B.UText (toBaizeText block)
  Content.ImageBlock block ->
    B.UImage B.ImageContent{B.icData = block.imageData, B.icMimeType = block.mimeType}

toBaizeTool :: Tool.Tool -> B.Tool
toBaizeTool tool =
  B.Tool
    { B.toolName = tool.name
    , B.toolDescription = tool.description
    , B.toolParameters = toBaizeParameters tool.parameters
    , B.toolConstrainedSampling = tool.constrainedSampling >>= toBaizeSampling
    }

{- | 白泽要求模式是对象。布尔模式用等义对象表示；其余非对象值不是合法的
模式，保留为子模式交给校验器，不把它们悄悄变成无约束的对象。
-}
toBaizeParameters :: Value -> Object
toBaizeParameters = \case
  Object parameters -> parameters
  Bool True -> KeyMap.empty
  Bool False -> KeyMap.singleton "not" (Object KeyMap.empty)
  schema@Array{} -> invalidSubschema schema
  schema@String{} -> invalidSubschema schema
  schema@Number{} -> invalidSubschema schema
  Null -> invalidSubschema Null
 where
  invalidSubschema schema = KeyMap.singleton "allOf" (Array (pure schema))

toBaizeToolReference :: Tool.ToolReference -> B.ToolReference
toBaizeToolReference reference = B.ToolReference{B.refName = reference.name}

toBaizeSampling :: Tool.ConstrainedSampling -> Maybe B.ConstrainedSampling
toBaizeSampling = \case
  Tool.JsonSchemaSampling strictness -> Just (B.JsonSchemaStrict (toBaizeStrictness strictness))
  Tool.GrammarSampling formats -> Just (B.GrammarConstrained (map toVariant formats))
  -- 白泽没有区分显式禁用与未设置的构造器。
  Tool.SamplingDisabled -> Nothing
 where
  toVariant (format, grammar) = (toBaizeGrammarFormat format, grammar)

toBaizeStrictness :: Tool.SamplingStrictness -> B.Strictness
toBaizeStrictness = \case
  Tool.Prefer -> B.StrictPrefer
  Tool.Require -> B.StrictRequire

toBaizeGrammarFormat :: Tool.GrammarFormat -> B.GrammarFormat
toBaizeGrammarFormat = \case
  Tool.OpenAILark -> B.OpenAILark
  Tool.OpenAIRegex -> B.OpenAIRegex

toBaizeToolResult :: Message.ToolResultMessage -> B.ToolResultMessage
toBaizeToolResult message =
  B.ToolResultMessage
    { B.trToolCallId = message.toolCallId
    , B.trToolName = message.toolName
    , B.trContent = map toBaizeUserBlock message.toolResultContent
    , B.trDetails = message.details
    , B.trUsage = toBaizeUsage <$> message.usage
    , B.trNestedCalls = toBaizeNestedCalls <$> message.nestedCalls
    , B.trIsError = message.isError
    , B.trTimestamp = timestampMillis message.timestamp
    , B.trDurationMs = milliseconds <$> message.durationMs
    }

toBaizeNestedCalls :: Message.NestedToolCalls -> B.NestedToolCalls
toBaizeNestedCalls calls =
  B.NestedToolCalls
    { B.ntCalls = map toBaizeNestedCall calls.calls
    , B.ntComplete = calls.complete
    }

toBaizeNestedCall :: Message.NestedToolCallRecord -> B.NestedToolCallRecord
toBaizeNestedCall call =
  B.NestedToolCallRecord
    { B.ntId = call.callId
    , B.ntName = call.callName
    , B.ntArguments = call.arguments
    , B.ntArgumentsBytes = call.argumentsBytes
    , B.ntStatus = case call.status of
        Message.CallOk -> B.NestedOk
        Message.CallError -> B.NestedError
        Message.CallUnfinished -> B.NestedUnfinished
    , B.ntDurationMs = milliseconds <$> call.durationMs
    , B.ntError = call.callError
    }

-- | 保留事件自身的载荷与下标，也逐项转换事件携带的消息快照。
fromBaizeEvent :: B.StreamEvent -> Event.AssistantMessageEvent
fromBaizeEvent = \case
  B.EvStart partial -> Event.Start (fromBaizeAssistant partial)
  B.EvBlock block -> fromBaizeBlockEvent block
  B.EvDone reason message -> Event.Done (fromBaizeDoneReason reason) (fromBaizeAssistant message)
  B.EvError reason message -> Event.Error (fromBaizeErrorReason reason) (fromBaizeAssistant message)

fromBaizeBlockEvent :: B.BlockEvent -> Event.AssistantMessageEvent
fromBaizeBlockEvent block =
  case block.blockKind of
    B.TextStart -> Event.TextStart index partial
    B.TextDelta delta -> Event.TextDelta index delta partial
    B.TextEnd text -> Event.TextEnd index text partial
    B.ThinkingStart -> Event.ThinkingStart index partial
    B.ThinkingDelta delta -> Event.ThinkingDelta index delta partial
    B.ThinkingEnd text -> Event.ThinkingEnd index text partial
    B.ToolcallStart -> Event.ToolCallStart index partial
    B.ToolcallDelta delta -> Event.ToolCallDelta index delta partial
    B.ToolcallEnd call -> Event.ToolCallEnd index (fromBaizeToolCall call) partial
 where
  index = block.blockContentIndex
  partial = fromBaizeAssistant block.blockPartial

toBaizeAssistant :: Message.AssistantMessage -> B.AssistantMessage
toBaizeAssistant message =
  B.AssistantMessage
    { B.amContent = map toBaizeAssistantBlock message.assistantContent
    , B.amApi = Model.apiName message.api
    , B.amProvider = Model.providerName message.provider
    , B.amModel = message.model
    , B.amResponseModel = message.responseModel
    , B.amResponseId = message.responseId
    , B.amProviderThinkingLevel = message.providerThinkingLevel
    , B.amThinkingLevel = toBaizeThinkingLevel <$> message.thinkingLevel
    , B.amDiagnostics = map toBaizeDiagnostic <$> message.diagnostics
    , B.amUsage = toBaizeUsage message.usage
    , B.amStopReason = toBaizeStopReason message.stopReason
    , B.amDeferred = toBaizeDeferred <$> message.deferred
    , B.amErrorMessage = message.errorMessage
    , B.amRawStopReason = message.rawStopReason
    , B.amEndTurn = message.endTurn
    , B.amTimestamp = timestampMillis message.timestamp
    , B.amDurationMs = milliseconds <$> message.durationMs
    }

fromBaizeAssistant :: B.AssistantMessage -> Message.AssistantMessage
fromBaizeAssistant message =
  Message.AssistantMessage
    { Message.assistantContent = map fromBaizeAssistantBlock message.amContent
    , Message.api = Model.Api message.amApi
    , Message.provider = Model.ProviderId message.amProvider
    , Message.model = message.amModel
    , Message.responseModel = message.amResponseModel
    , Message.responseId = message.amResponseId
    , Message.providerThinkingLevel = message.amProviderThinkingLevel
    , Message.thinkingLevel = fromBaizeThinkingLevel <$> message.amThinkingLevel
    , Message.diagnostics = map fromBaizeDiagnostic <$> message.amDiagnostics
    , Message.usage = fromBaizeUsage message.amUsage
    , Message.stopReason = fromBaizeStopReason message.amStopReason
    , Message.deferred = fromBaizeDeferred <$> message.amDeferred
    , Message.errorMessage = message.amErrorMessage
    , Message.rawStopReason = message.amRawStopReason
    , Message.endTurn = message.amEndTurn
    , Message.timestamp = Timestamp message.amTimestamp
    , Message.durationMs = Milliseconds <$> message.amDurationMs
    }

toBaizeAssistantBlock :: Content.AssistantContent -> B.AssistantContent
toBaizeAssistantBlock = \case
  Content.TextBlock block -> B.AText (toBaizeText block)
  Content.ThinkingBlock block ->
    B.AThinking
      B.ThinkingContent
        { B.thText = block.thinking
        , B.thSignature = block.thinkingSignature
        , -- 白泽只保存隐藏与否，陆吾的缺省与显式 False 在此合并。
          B.thRedacted = fromMaybe False block.redacted
        }
  Content.ToolCallBlock call -> B.AToolCall (toBaizeToolCall call)

fromBaizeAssistantBlock :: B.AssistantContent -> Content.AssistantContent
fromBaizeAssistantBlock = \case
  B.AText block ->
    Content.TextBlock Content.TextContent{Content.text = block.txText, Content.textSignature = block.txSignature}
  B.AThinking block ->
    Content.ThinkingBlock
      Content.ThinkingContent
        { Content.thinking = block.thText
        , Content.thinkingSignature = block.thSignature
        , Content.redacted = Just block.thRedacted
        }
  B.AToolCall call -> Content.ToolCallBlock (fromBaizeToolCall call)

toBaizeText :: Content.TextContent -> B.TextContent
toBaizeText block = B.TextContent{B.txText = block.text, B.txSignature = block.textSignature}

toBaizeToolCall :: Content.ToolCall -> B.ToolCall
toBaizeToolCall call =
  B.ToolCall
    { B.tcId = call.toolCallId
    , B.tcName = call.toolCallName
    , B.tcArguments = call.toolCallArguments
    , B.tcThoughtSignature = call.thoughtSignature
    , B.tcNamespace = call.toolCallNamespace
    , B.tcArgumentsError = call.argumentsError
    }

fromBaizeToolCall :: B.ToolCall -> Content.ToolCall
fromBaizeToolCall call =
  Content.ToolCall
    { Content.toolCallId = call.tcId
    , Content.toolCallName = call.tcName
    , Content.toolCallArguments = call.tcArguments
    , Content.thoughtSignature = call.tcThoughtSignature
    , Content.toolCallNamespace = call.tcNamespace
    , Content.argumentsError = call.tcArgumentsError
    }

toBaizeThinkingLevel :: Model.ThinkingLevel -> BM.ModelThinkingLevel
toBaizeThinkingLevel = \case
  Model.Off -> BM.MTLOff
  Model.Minimal -> BM.MTLLevel BM.TLMinimal
  Model.Low -> BM.MTLLevel BM.TLLow
  Model.Medium -> BM.MTLLevel BM.TLMedium
  Model.High -> BM.MTLLevel BM.TLHigh
  Model.XHigh -> BM.MTLLevel BM.TLXhigh
  Model.Max -> BM.MTLLevel BM.TLMax

fromBaizeThinkingLevel :: BM.ModelThinkingLevel -> Model.ThinkingLevel
fromBaizeThinkingLevel = \case
  BM.MTLOff -> Model.Off
  BM.MTLLevel BM.TLMinimal -> Model.Minimal
  BM.MTLLevel BM.TLLow -> Model.Low
  BM.MTLLevel BM.TLMedium -> Model.Medium
  BM.MTLLevel BM.TLHigh -> Model.High
  BM.MTLLevel BM.TLXhigh -> Model.XHigh
  BM.MTLLevel BM.TLMax -> Model.Max

toBaizeStopReason :: Message.StopReason -> B.StopReason
toBaizeStopReason = \case
  Message.Pending -> B.StopPending
  Message.Completed Message.Stop -> B.StopStop
  Message.Completed Message.Length -> B.StopLength
  Message.Completed Message.ToolUse -> B.StopToolUse
  Message.Completed Message.Deferred -> B.StopDeferred
  Message.Failed Message.Errored -> B.StopError
  Message.Failed Message.Aborted -> B.StopAborted

fromBaizeStopReason :: B.StopReason -> Message.StopReason
fromBaizeStopReason = \case
  B.StopPending -> Message.Pending
  B.StopStop -> Message.Completed Message.Stop
  B.StopLength -> Message.Completed Message.Length
  B.StopToolUse -> Message.Completed Message.ToolUse
  B.StopDeferred -> Message.Completed Message.Deferred
  B.StopError -> Message.Failed Message.Errored
  B.StopAborted -> Message.Failed Message.Aborted

fromBaizeDoneReason :: B.DoneReason -> Message.DoneReason
fromBaizeDoneReason = \case
  B.DoneStop -> Message.Stop
  B.DoneLength -> Message.Length
  B.DoneToolUse -> Message.ToolUse
  B.DoneDeferred -> Message.Deferred

fromBaizeErrorReason :: B.ErrorReason -> Message.ErrorReason
fromBaizeErrorReason = \case
  B.ErrorError -> Message.Errored
  B.ErrorAborted -> Message.Aborted

toBaizeDeferred :: Message.DeferredHandle -> B.DeferredHandle
toBaizeDeferred handle =
  B.DeferredHandle
    { B.deferredProvider = Model.providerName handle.provider
    , B.deferredModelId = handle.modelId
    , B.deferredApi = Model.apiName handle.api
    , B.deferredId = handle.handleId
    , B.deferredExpiresAt = timestampMillis <$> handle.expiresAt
    , B.deferredPollAfterMs = handle.pollAfterMs
    , B.deferredData = handle.payload
    }

fromBaizeDeferred :: B.DeferredHandle -> Message.DeferredHandle
fromBaizeDeferred handle =
  Message.DeferredHandle
    { Message.provider = Model.ProviderId handle.deferredProvider
    , Message.modelId = handle.deferredModelId
    , Message.api = Model.Api handle.deferredApi
    , Message.handleId = handle.deferredId
    , Message.expiresAt = Timestamp <$> handle.deferredExpiresAt
    , Message.pollAfterMs = handle.deferredPollAfterMs
    , Message.payload = handle.deferredData
    }

toBaizeDiagnostic :: Message.Diagnostic -> BD.AssistantMessageDiagnostic
toBaizeDiagnostic diagnostic =
  BD.AssistantMessageDiagnostic
    { BD.diagType = diagnostic.kind
    , BD.diagTimestamp = timestampMillis diagnostic.timestamp
    , BD.diagError = toBaizeDiagnosticError <$> diagnostic.errorInfo
    , BD.diagDetails = diagnostic.details
    }

fromBaizeDiagnostic :: BD.AssistantMessageDiagnostic -> Message.Diagnostic
fromBaizeDiagnostic diagnostic =
  Message.Diagnostic
    { Message.kind = diagnostic.diagType
    , Message.timestamp = Timestamp diagnostic.diagTimestamp
    , Message.errorInfo = fromBaizeDiagnosticError <$> diagnostic.diagError
    , Message.details = diagnostic.diagDetails
    }

toBaizeDiagnosticError :: Message.DiagnosticErrorInfo -> BD.DiagnosticErrorInfo
toBaizeDiagnosticError info =
  BD.DiagnosticErrorInfo
    { BD.deName = info.name
    , BD.deMessage = info.message
    , BD.deStack = info.stack
    , BD.deCode = info.code >>= toBaizeDiagnosticCode
    }

fromBaizeDiagnosticError :: BD.DiagnosticErrorInfo -> Message.DiagnosticErrorInfo
fromBaizeDiagnosticError info =
  Message.DiagnosticErrorInfo
    { Message.name = info.deName
    , Message.message = info.deMessage
    , Message.stack = info.deStack
    , Message.code = info.deCode >>= fromBaizeDiagnosticCode
    }

{- | 白泽的诊断码只容纳字符串与双精度数值：其他类型或溢出的数值省略，
可转换的数值也可能因双精度舍入丢失精度。
-}
toBaizeDiagnosticCode :: Value -> Maybe BD.DiagnosticCode
toBaizeDiagnosticCode = \case
  String code -> Just (BD.CodeText code)
  value@Number{} -> BD.CodeNumber <$> (BJ.jsonDouble value >>= finite)
  Object{} -> Nothing
  Array{} -> Nothing
  Bool{} -> Nothing
  Null -> Nothing

-- | 非有限的双精度数值不属于 JSON，不能作为陆吾的数值诊断码。
fromBaizeDiagnosticCode :: BD.DiagnosticCode -> Maybe Value
fromBaizeDiagnosticCode = \case
  BD.CodeText code -> Just (String code)
  BD.CodeNumber code -> Number . realToFrac <$> finite code

finite :: Double -> Maybe Double
finite number
  | isNaN number || isInfinite number = Nothing
  | otherwise = Just number

toBaizeUsage :: Usage.Usage -> B.Usage
toBaizeUsage usage =
  B.Usage
    { B.usageInput = usage.input
    , B.usageOutput = usage.output
    , B.usageCacheRead = usage.cacheRead
    , B.usageCacheWrite = usage.cacheWrite
    , B.usageCacheWrite1h = usage.cacheWrite1h
    , B.usageReasoning = usage.reasoning
    , B.usageImageOutput = usage.imageOutput
    , B.usageTotalTokens = usage.totalTokens
    , B.usageCost = toBaizeCost usage.cost
    }

fromBaizeUsage :: B.Usage -> Usage.Usage
fromBaizeUsage usage =
  Usage.Usage
    { Usage.input = usage.usageInput
    , Usage.output = usage.usageOutput
    , Usage.cacheRead = usage.usageCacheRead
    , Usage.cacheWrite = usage.usageCacheWrite
    , Usage.cacheWrite1h = usage.usageCacheWrite1h
    , Usage.reasoning = usage.usageReasoning
    , Usage.imageOutput = usage.usageImageOutput
    , Usage.totalTokens = usage.usageTotalTokens
    , Usage.cost = fromBaizeCost usage.usageCost
    }

toBaizeCost :: Usage.Cost -> B.Cost
toBaizeCost cost =
  B.Cost
    { B.costInput = cost.input
    , B.costOutput = cost.output
    , B.costCacheRead = cost.cacheRead
    , B.costCacheWrite = cost.cacheWrite
    , B.costTotal = cost.total
    , B.costTotalFromProvider = cost.totalFromProvider
    }

fromBaizeCost :: B.Cost -> Usage.Cost
fromBaizeCost cost =
  Usage.Cost
    { Usage.input = cost.costInput
    , Usage.output = cost.costOutput
    , Usage.cacheRead = cost.costCacheRead
    , Usage.cacheWrite = cost.costCacheWrite
    , Usage.total = cost.costTotal
    , Usage.totalFromProvider = cost.costTotalFromProvider
    }
