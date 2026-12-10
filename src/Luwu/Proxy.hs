{- | 代理流函数：把对模型的请求转给一台 pi 代理服务器，由它负责认证并转发给各模型提供方。

服务器发出的协议事件去掉了部分消息（以节省带宽），这里在客户端把它重建出来。
HTTP 由调用方注入（"Luwu.Ai.Http" 的 'FetchFunction'）；建立在 http-client 上的实现见
@luwu:proxy@ 子库的 "Luwu.Proxy.Http"。对应上游的 proxy.ts。
-}
module Luwu.Proxy (
  -- * 流函数
  ProxyStreamOptions (..),
  defaultProxyStreamOptions,
  streamProxy,
  serializableOptions,
  ProxyException (..),

  -- * 协议
  ProxyAssistantMessageEvent (..),
  ProxyState (..),
  initialProxyState,
  applyProxyEvent,
) where

import Control.Concurrent.Async (async)
import Control.Exception (Exception, displayException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  decodeStrictText,
  encode,
  object,
  withObject,
  (.:),
  (.:?),
  (.=),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy

import Control.Applicative ((<|>))
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (Decoding (..), decodeUtf8, streamDecodeUtf8)
import Luwu.Agent.Runtime (exceptionMessage)
import Luwu.Ai.Abort
import Luwu.Ai.Content (Content (..), TextContent (..), ThinkingContent (..), ToolCall (..), toolCall)
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Http
import Luwu.Ai.Json
import Luwu.Ai.Message
import Luwu.Ai.Model (Model (..))
import Luwu.Ai.Options (SimpleStreamOptions (..), defaultSimpleStreamOptions)
import Luwu.Ai.StreamingJson
import Luwu.Ai.Time (Timestamp, currentTimestamp)
import Luwu.Ai.Transcript (TranscriptContext)
import Luwu.Ai.Usage (Usage)
import Prelude

--------------------------------------------------------------------------------
-- 选项
--------------------------------------------------------------------------------

-- | 代理流函数的选项。
data ProxyStreamOptions = ProxyStreamOptions
  { proxyUrl :: Text
  -- ^ 代理服务器的地址，例如 @"https://genai.example.com"@。
  , authToken :: Text
  -- ^ 代理服务器的认证令牌。
  , proxyRequest :: SimpleStreamOptions
  {- ^ 请求选项。其中可以序列化的字段（温度、最大词元数、思考强度等）发给服务器；
  密钥、中止信号、回调等只在本地使用，不会发送。
  -}
  , proxySignal :: Maybe AbortSignal
  -- ^ 这次代理请求的中止信号。
  }

-- | 只有地址与令牌的选项，不带请求选项。
defaultProxyStreamOptions :: Text -> Text -> ProxyStreamOptions
defaultProxyStreamOptions proxyUrl authToken =
  ProxyStreamOptions
    { proxyUrl
    , authToken
    , proxyRequest = defaultSimpleStreamOptions
    , proxySignal = Nothing
    }

-- | 发给服务器的请求选项：只含可以序列化的字段，缺省的字段不写。
serializableOptions :: SimpleStreamOptions -> Value
serializableOptions options =
  object
    [ field
    | (name, value) <-
        [ ("temperature", toJSON <$> options.temperature)
        , ("samplingParams", toJSON <$> options.samplingParams)
        , ("maxTokens", toJSON <$> options.maxTokens)
        , ("reasoning", toJSON <$> options.reasoning)
        , ("cacheRetention", toJSON <$> options.cacheRetention)
        , ("sessionId", toJSON <$> options.sessionId)
        , ("disableContinuation", toJSON <$> options.disableContinuation)
        , ("headers", toJSON <$> options.headers)
        , ("metadata", toJSON <$> options.metadata)
        , ("transport", toJSON <$> options.transport)
        , ("thinkingBudgets", toJSON <$> options.thinkingBudgets)
        , ("maxRetryDelayMs", toJSON <$> options.maxRetryDelayMs)
        ]
    , Just value' <- [value]
    , let field = name .= value'
    ]

--------------------------------------------------------------------------------
-- 协议
--------------------------------------------------------------------------------

-- | 代理服务器发出的事件：去掉了部分消息。
data ProxyAssistantMessageEvent
  = ProxyStart
  | ProxyTextStart !Int
  | ProxyTextDelta !Int !Text
  | -- | 内容块下标与文本签名。
    ProxyTextEnd !Int !(Maybe Text)
  | ProxyThinkingStart !Int
  | ProxyThinkingDelta !Int !Text
  | ProxyThinkingEnd !Int !(Maybe Text)
  | -- | 内容块下标、调用编号、工具名。
    ProxyToolCallStart !Int !Text !Text
  | ProxyToolCallDelta !Int !Text
  | -- | 最终的工具调用，可能带着流式过程中没有的字段。
    ProxyToolCallEnd !Int !ToolCall
  | -- | 正常结束：原因、用量、提供方原生的思考强度。
    ProxyDone !DoneReason !Usage !(Maybe Text)
  | -- | 失败结束：原因、错误信息、用量。
    ProxyFailed !ErrorReason !(Maybe Text) !Usage !(Maybe Text)
  deriving stock (Eq, Show)

instance FromJSON ProxyAssistantMessageEvent where
  parseJSON = withObject "ProxyAssistantMessageEvent" $ \obj -> do
    kind <- obj .: "type"
    case kind :: Text of
      "start" -> pure ProxyStart
      "text_start" -> ProxyTextStart <$> obj .: "contentIndex"
      "text_delta" -> ProxyTextDelta <$> obj .: "contentIndex" <*> obj .: "delta"
      "text_end" -> ProxyTextEnd <$> obj .: "contentIndex" <*> obj .:? "contentSignature"
      "thinking_start" -> ProxyThinkingStart <$> obj .: "contentIndex"
      "thinking_delta" -> ProxyThinkingDelta <$> obj .: "contentIndex" <*> obj .: "delta"
      "thinking_end" -> ProxyThinkingEnd <$> obj .: "contentIndex" <*> obj .:? "contentSignature"
      "toolcall_start" -> ProxyToolCallStart <$> obj .: "contentIndex" <*> obj .: "id" <*> obj .: "toolName"
      "toolcall_delta" -> ProxyToolCallDelta <$> obj .: "contentIndex" <*> obj .: "delta"
      "toolcall_end" -> ProxyToolCallEnd <$> obj .: "contentIndex" <*> obj .: "toolCall"
      "done" -> ProxyDone <$> obj .: "reason" <*> obj .: "usage" <*> obj .:? "providerThinkingLevel"
      "error" -> ProxyFailed <$> obj .: "reason" <*> obj .:? "errorMessage" <*> obj .: "usage" <*> obj .:? "providerThinkingLevel"
      other -> fail ("未知的代理事件类型：" <> T.unpack other)

-- | 重建部分消息所需的状态。
data ProxyState = ProxyState
  { proxyPartial :: AssistantMessage
  -- ^ 目前为止的部分消息。
  , proxyToolArguments :: Map Int ToolCallArgumentsStream
  {- ^ 各个还开着的服务器端工具调用的参数流，按下标。不放在内容块上，
  原始的参数文本因此不会进入部分消息与对话记录。
  -}
  }

-- | 一条响应开始时的状态：空的部分消息。
initialProxyState :: Model -> Timestamp -> ProxyState
initialProxyState model now =
  ProxyState
    { proxyPartial =
        (assistantMessage now model.api model.provider model.modelId [])
          { stopReason = Pending
          }
    , proxyToolArguments = Map.empty
    }

{- | 处理一个代理事件，更新部分消息，得到发给消费者的事件。

协议不对（下标越界、给非文本块发文本增量）时返回说明；调用方把它变成失败的结束事件。
-}
applyProxyEvent :: ProxyAssistantMessageEvent -> ProxyState -> Either Text (AssistantMessageEvent, ProxyState)
applyProxyEvent proxyEvent state = case proxyEvent of
  ProxyStart -> Right (Start state.proxyPartial, state)
  ProxyTextStart index -> replace index (TextBlock (TextContent "" Nothing)) $ \partial ->
    (TextStart index partial, state.proxyToolArguments)
  ProxyTextDelta index delta -> do
    block <- textBlock index
    replace index (TextBlock block{text = block.text <> delta}) $ \partial ->
      (TextDelta index delta partial, state.proxyToolArguments)
  ProxyTextEnd index signature -> do
    block <- textBlock index
    replace index (TextBlock block{textSignature = signature}) $ \partial ->
      (TextEnd index block.text partial, state.proxyToolArguments)
  ProxyThinkingStart index -> replace index (ThinkingBlock (ThinkingContent "" Nothing Nothing)) $ \partial ->
    (ThinkingStart index partial, state.proxyToolArguments)
  ProxyThinkingDelta index delta -> do
    block <- thinkingBlock index
    replace index (ThinkingBlock block{thinking = block.thinking <> delta}) $ \partial ->
      (ThinkingDelta index delta partial, state.proxyToolArguments)
  ProxyThinkingEnd index signature -> do
    block <- thinkingBlock index
    replace index (ThinkingBlock block{thinkingSignature = signature}) $ \partial ->
      (ThinkingEnd index block.thinking partial, state.proxyToolArguments)
  ProxyToolCallStart index callId toolName ->
    replace index (ToolCallBlock (toolCall callId toolName emptyObject)) $ \partial ->
      (ToolCallStart index partial, Map.singleton index newToolCallArgumentsStream)
  ProxyToolCallDelta index delta -> do
    block <- toolCallBlock index
    let arguments = fromMaybe newToolCallArgumentsStream (Map.lookup index state.proxyToolArguments)
        (arguments', partialArguments) = appendArguments delta arguments
    replace index (ToolCallBlock block{toolCallArguments = partialArguments}) $ \partial ->
      (ToolCallDelta index delta partial, Map.insert index arguments' state.proxyToolArguments)
  ProxyToolCallEnd index incoming -> do
    block <- toolCallBlock index
    replace index (ToolCallBlock (mergeToolCall block incoming)) $ \partial ->
      (ToolCallEnd index (mergeToolCall block incoming) partial, Map.delete index state.proxyToolArguments)
  ProxyDone reason usage providerThinkingLevel ->
    let partial =
          state.proxyPartial
            { stopReason = Completed reason
            , Luwu.Ai.Message.usage = usage
            , providerThinkingLevel = providerThinkingLevel <|> state.proxyPartial.providerThinkingLevel
            }
     in Right (Done reason partial, state{proxyPartial = partial})
  ProxyFailed reason errorMessage usage providerThinkingLevel ->
    let partial =
          state.proxyPartial
            { stopReason = Failed reason
            , Luwu.Ai.Message.usage = usage
            , Luwu.Ai.Message.errorMessage = errorMessage
            , providerThinkingLevel = providerThinkingLevel <|> state.proxyPartial.providerThinkingLevel
            }
     in Right (Error reason partial, state{proxyPartial = partial})
 where
  -- 写入内容块：下标正好在末尾时追加，否则替换已有的块。更新之后的部分消息交给给定的函数，
  -- 由它生成事件与新的参数流表。
  replace index block build = do
    content <- replaceBlock index block state.proxyPartial.assistantContent
    let partial = state.proxyPartial{assistantContent = content}
        (event, streams) = build partial
    pure (event, state{proxyPartial = partial, proxyToolArguments = streams})

  blockAt index
    | index < 0 || index >= length state.proxyPartial.assistantContent =
        Left ("contentIndex " <> T.pack (show index) <> " 超出范围")
    | otherwise = Right (state.proxyPartial.assistantContent !! index)

  textBlock index =
    blockAt index >>= \case
      TextBlock block -> Right block
      _ -> Left "Received text event for non-text content"
  thinkingBlock index =
    blockAt index >>= \case
      ThinkingBlock block -> Right block
      _ -> Left "Received thinking event for non-thinking content"
  toolCallBlock index =
    blockAt index >>= \case
      ToolCallBlock block -> Right block
      _ -> Left "Received toolcall event for non-toolCall content"

  replaceBlock index block content
    | index == length content = Right (content ++ [block])
    | index < length content = Right (take index content ++ [block] ++ drop (index + 1) content)
    | otherwise = Left ("contentIndex " <> T.pack (show index) <> " 超出范围")

  -- Object.assign：后来给出的字段覆盖已有的字段，没有给出的保持不变。
  mergeToolCall current incoming =
    ToolCall
      { toolCallId = incoming.toolCallId
      , toolCallName = incoming.toolCallName
      , toolCallArguments = incoming.toolCallArguments
      , thoughtSignature = incoming.thoughtSignature <|> current.thoughtSignature
      , toolCallNamespace = incoming.toolCallNamespace <|> current.toolCallNamespace
      , argumentsError = incoming.argumentsError <|> current.argumentsError
      }

--------------------------------------------------------------------------------
-- 流函数
--------------------------------------------------------------------------------

-- | 代理请求的失败。
data ProxyException
  = -- | 服务器拒绝了这个请求；文本是给用户看的说明。
    ProxyRejected Text
  | -- | 服务器发来的东西无法解读。
    ProxyProtocol Text
  deriving stock (Eq, Show)

instance Exception ProxyException where
  displayException = \case
    ProxyRejected message -> T.unpack message
    ProxyProtocol message -> T.unpack message

{- | 经由代理服务器的流函数。取数函数决定请求怎样发出。

与其他的流函数一样，失败不抛出异常，而是以失败的结束事件了结流：服务器返回错误状态、连接在响应完成之前断开、
请求被中止，或者协议无法解读，都是这样。
-}
streamProxy ::
  FetchFunction -> Model -> TranscriptContext -> ProxyStreamOptions -> IO AssistantMessageEventStream
streamProxy fetch model context options = do
  stream <- newAssistantMessageEventStream
  _worker <- async $ do
    now <- currentTimestamp
    stateRef <- newIORef (initialProxyState model now)
    outcome <- try $ do
      response <- fetch (proxyHttpRequest model context options)
      if responseStatus response < 200 || responseStatus response >= 300
        then rejectionMessage response >>= throwIO . ProxyRejected
        else readProxyStream options stateRef stream response
    case outcome of
      Right () -> pure ()
      Left exception -> do
        aborted <- maybe (pure False) isAborted options.proxySignal
        state <- readIORef stateRef
        let reason = if aborted then Aborted else Errored
            partial =
              (proxyPartial state)
                { stopReason = Failed reason
                , Luwu.Ai.Message.errorMessage = Just (exceptionMessage exception)
                }
        push stream (Error reason partial)
  pure stream

-- | 代理请求：POST 到 @/api/stream@，带 Bearer 令牌，请求体是模型、对话记录与可序列化的选项。
proxyHttpRequest :: Model -> TranscriptContext -> ProxyStreamOptions -> HttpRequest
proxyHttpRequest model context options =
  HttpRequest
    { requestMethod = "POST"
    , requestUrl = options.proxyUrl <> "/api/stream"
    , requestHeaders =
        KeyMap.fromList
          [ ("Authorization", "Bearer " <> options.authToken)
          , ("Content-Type", "application/json")
          ]
    , requestBody =
        Just
          $ encodeStrict
          $ object
            [ "model" .= model
            , "context" .= context
            , "options" .= serializableOptions options.proxyRequest
            ]
    , requestSignal = options.proxySignal
    }

-- | 服务器拒绝时的说明：优先用响应体里的 @error@，否则是状态码与状态短语。
rejectionMessage :: HttpResponse -> IO Text
rejectionMessage response = do
  body <- readAll response
  pure $ case decodeStrictText (decodeUtf8 body) of
    Just (Object fields) | Just (String message) <- KeyMap.lookup "error" fields -> "Proxy error: " <> message
    _ ->
      "Proxy error: "
        <> T.pack (show (responseStatus response))
        <> " "
        <> responseStatusText response

readAll :: HttpResponse -> IO ByteString
readAll response = go []
 where
  go chunks = do
    chunk <- responseChunks response
    case chunk of
      Nothing -> pure (mconcat (reverse chunks))
      Just bytes -> go (bytes : chunks)

-- | 读响应正文：按行解析协议事件并推入流。响应在没有结束事件的情况下断开时，补一个失败的结束事件。
readProxyStream :: ProxyStreamOptions -> IORef ProxyState -> AssistantMessageEventStream -> HttpResponse -> IO ()
readProxyStream options stateRef stream response = do
  sawTerminalRef <- newIORef False
  let
    processLine line = do
      let payload = T.strip (T.drop 6 line)
      when ("data: " `T.isPrefixOf` line && not (T.null payload)) $
        case decodeStrictText payload of
          Nothing -> throwIO (ProxyProtocol ("无法解析代理事件：" <> payload))
          Just proxyEvent -> do
            state <- readIORef stateRef
            case applyProxyEvent proxyEvent state of
              Left message -> throwIO (ProxyProtocol message)
              Right (event, state') -> do
                writeIORef stateRef state'
                when (isTerminal event) (writeIORef sawTerminalRef True)
                push stream event

    -- 只切新到的文本，不在每一片上重扫已经处理过的部分。
    -- 分片的 UTF-8 解码：多字节字符可能跨片，所以带着续解码函数往下走。
    loop decode buffer = do
      chunk <- responseChunks response
      case chunk of
        Nothing -> pure buffer
        Just bytes -> do
          aborted <- maybe (pure False) isAborted options.proxySignal
          when aborted (throwIO (ProxyProtocol "Request aborted by user"))
          let Some text _undecodable decode' = decode bytes
              pieces = T.splitOn "\n" (buffer <> text)
          forM_ (init pieces) processLine
          loop decode' (last pieces)
  remaining <- loop streamDecodeUtf8 ""
  -- 最后一个事件可能没有换行符：处理缓冲区里剩下的部分。
  unless (T.null remaining) (processLine remaining)
  sawTerminal <- readIORef sawTerminalRef
  unless sawTerminal $ do
    state <- readIORef stateRef
    let partial =
          (proxyPartial state)
            { stopReason = Failed Errored
            , Luwu.Ai.Message.errorMessage = Just "Connection closed by proxy server before the response completed"
            }
    push stream (Error Errored partial)
 where
  isTerminal Done{} = True
  isTerminal Error{} = True
  isTerminal _ = False

-- | 紧凑的 JSON 字节串。
encodeStrict :: Value -> ByteString
encodeStrict = Lazy.toStrict . encode
