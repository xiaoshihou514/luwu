module Luwu.Proxy.ProxySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (foldM, forM_, void)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.Abort
import Luwu.Ai.Content (Content (..))
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..), eventTag)
import Luwu.Ai.EventStream
import Luwu.Ai.Http
import Luwu.Ai.Message
import Luwu.Ai.Options (SimpleStreamOptions (..), defaultSimpleStreamOptions)
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Transcript (Context (..), normalizeContext)
import Luwu.Ai.Usage (emptyUsage)
import Luwu.Proxy
import Luwu.TestSupport (mockModel)
import Test.Hspec
import Prelude

-- | 把协议事件编码成服务器发出的一行。
line :: Value -> ByteString
line event = "data: " <> Lazy.toStrict (Aeson.encode event) <> "\n\n"

-- | 服务器发出的协议事件的 JSON。
startEvent :: Value
startEvent = object ["type" .= ("start" :: Text)]

textStartEvent :: Int -> Value
textStartEvent index = object ["type" .= ("text_start" :: Text), "contentIndex" .= index]

textDeltaEvent :: Int -> Text -> Value
textDeltaEvent index delta =
  object ["type" .= ("text_delta" :: Text), "contentIndex" .= index, "delta" .= delta]

textEndEvent :: Int -> Maybe Text -> Value
textEndEvent index signature =
  object ["type" .= ("text_end" :: Text), "contentIndex" .= index, "contentSignature" .= signature]

toolStartEvent :: Int -> Text -> Text -> Value
toolStartEvent index callId toolName =
  object
    [ "type" .= ("toolcall_start" :: Text)
    , "contentIndex" .= index
    , "id" .= callId
    , "toolName" .= toolName
    ]

toolDeltaEvent :: Int -> Text -> Value
toolDeltaEvent index delta =
  object ["type" .= ("toolcall_delta" :: Text), "contentIndex" .= index, "delta" .= delta]

toolEndEvent :: Int -> Value -> Value
toolEndEvent index call =
  object ["type" .= ("toolcall_end" :: Text), "contentIndex" .= index, "toolCall" .= call]

doneEvent :: DoneReason -> Value
doneEvent reason =
  object
    [ "type" .= ("done" :: Text)
    , "reason" .= reason
    , "usage" .= emptyUsage
    , "providerThinkingLevel" .= ("high" :: Text)
    ]

-- | 按固定的分片依次给出正文的动作：每片 @chunkSize@ 字节，读完返回 @Nothing@。
chunkedBy :: Int -> ByteString -> IO (IO (Maybe ByteString))
chunkedBy chunkSize body = do
  remaining <- newIORef (cut body)
  pure
    ( atomicModifyIORef' remaining \case
        [] -> ([], Nothing)
        (chunk : rest) -> (rest, Just chunk)
    )
 where
  cut text
    | Char8.null text = []
    | otherwise = Char8.take chunkSize text : cut (Char8.drop chunkSize text)

-- | 用 200 与给定的正文分片回答的取数函数，并记录收到的请求。
respondingWith :: Int -> ByteString -> IO (IORef [HttpRequest], FetchFunction)
respondingWith chunkSize body = do
  seen <- newIORef []
  pure
    ( seen
    , \request -> do
        modifyIORef' seen (request :)
        chunks <- chunkedBy chunkSize body
        pure
          HttpResponse
            { responseStatus = 200
            , responseStatusText = "OK"
            , responseHeaders = KeyMap.fromList [("Content-Type", "text/event-stream")]
            , responseChunks = chunks
            }
    )

-- | 以给定的状态与正文回答的取数函数。
rejectingWith :: Int -> Text -> ByteString -> FetchFunction
rejectingWith status statusText body _request = do
  chunks <- chunkedBy 1024 body
  pure
    HttpResponse
      { responseStatus = status
      , responseStatusText = statusText
      , responseHeaders = KeyMap.fromList [("Content-Type", "application/json")]
      , responseChunks = chunks
      }

-- | 代理选项：本地的地址与令牌，外加可以序列化的请求选项。
proxyOptions :: ProxyStreamOptions
proxyOptions =
  (defaultProxyStreamOptions "https://proxy.example.com" "test-token")
    { proxyRequest =
        defaultSimpleStreamOptions
          { sessionId = Just "session-1"
          , temperature = Just 0.2
          , apiKey = Just "never-sent"
          , maxTokens = Just 99
          }
    }

emptyContext :: Context
emptyContext = Context{systemPrompt = Just "", messages = [], tools = Nothing}

-- | 运行代理流函数，返回事件与最终消息。
runProxy :: FetchFunction -> IO ([AssistantMessageEvent], AssistantMessage)
runProxy fetch = do
  stream <- streamProxy fetch mockModel (normalizeContext emptyContext) proxyOptions
  events <- streamToList stream
  final <- awaitResult stream
  pure (events, final)

-- | 消息里的文本块的文字。
textsOf :: AssistantMessage -> [Text]
textsOf message = [block.text | TextBlock block <- message.assistantContent]

-- | 事件里工具调用块的命名空间。
namespacesOf :: [AssistantMessageEvent] -> [Maybe Text]
namespacesOf events = [call.toolCallNamespace | ToolCallEnd _ call _ <- events]

-- | 状态里工具调用块的参数。
argumentsOf :: ProxyState -> [KeyMap Value]
argumentsOf state =
  [call.toolCallArguments | ToolCallBlock call <- (proxyPartial state).assistantContent]

-- | 状态里内容块的简短描述。
describeContent :: ProxyState -> [Text]
describeContent state =
  [ description
  | block <- (proxyPartial state).assistantContent
  , let description = case block of
          TextBlock b -> "text:" <> b.text
          ThinkingBlock b -> "thinking:" <> b.thinking
          ToolCallBlock _ -> "toolCall"
  ]

-- | 逐个应用事件，任一步出错就让用例失败。
applyAll :: ProxyState -> [ProxyAssistantMessageEvent] -> IO ProxyState
applyAll start events = do
  outcome <- pure (foldM (\state event -> snd <$> applyProxyEvent event state) start events)
  either (throwIO . ErrorCall . T.unpack) pure outcome

spec :: Spec
spec = do
  describe "streamProxy" $ do
    it "保留只在 toolcall_end 里给出的工具调用元数据；请求带着令牌发往 /api/stream" $ do
      let call =
            object
              [ "type" .= ("toolCall" :: Text)
              , "id" .= ("call_test|fc_test" :: Text)
              , "name" .= ("lookup" :: Text)
              , "arguments" .= object ["value" .= ("hello" :: Text)]
              , "namespace" .= ("dynamic_tools" :: Text)
              ]
          body =
            mconcat
              [ line startEvent
              , line (toolStartEvent 0 "call_test|fc_test" "lookup")
              , line (toolDeltaEvent 0 "{\"value\":\"hello\"}")
              , line (toolEndEvent 0 call)
              , line (doneEvent ToolUse)
              ]
      (seen, fetch) <- respondingWith 64 body
      (events, final) <- runProxy fetch
      namespacesOf events `shouldBe` [Just "dynamic_tools"]
      case final.assistantContent of
        [ToolCallBlock result] -> do
          result.toolCallNamespace `shouldBe` Just "dynamic_tools"
          result.toolCallArguments `shouldBe` KeyMap.fromList [("value", String "hello")]
        other -> expectationFailure ("期望一个工具调用块，实际是 " ++ show (length other))
      requests <- readIORef seen
      case requests of
        [request] -> do
          request.requestUrl `shouldBe` "https://proxy.example.com/api/stream"
          request.requestMethod `shouldBe` "POST"
          request.requestHeaders
            `shouldBe` KeyMap.fromList
              [("Authorization", "Bearer test-token"), ("Content-Type", "application/json")]
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "最后一个事件没有换行符时也处理" $ do
      let body = line startEvent <> "data: " <> Lazy.toStrict (Aeson.encode (doneEvent Stop))
      (_, fetch) <- respondingWith 7 body
      (events, final) <- runProxy fetch
      map eventTag events `shouldBe` ["start", "done"]
      final.stopReason `shouldBe` Completed Stop
      final.providerThinkingLevel `shouldBe` Just "high"

    it "流在没有结束事件时断开：补一个失败的结束事件，不让调用方一直等" $ do
      (_, fetch) <- respondingWith 5 (line startEvent)
      (events, final) <- runProxy fetch
      map eventTag events `shouldBe` ["start", "error"]
      final.stopReason `shouldBe` Failed Errored
      final.errorMessage `shouldBe` Just "代理服务器在响应结束前关闭了连接"

    it "服务器拒绝时，说明优先取响应体里的 error，否则是状态码与状态短语" $ do
      (_, final) <- runProxy (rejectingWith 403 "Forbidden" "{\"error\":\"nope\"}")
      final.stopReason `shouldBe` Failed Errored
      final.errorMessage `shouldBe` Just "代理请求失败：nope"
      (_, final') <- runProxy (rejectingWith 500 "Internal Server Error" "not json")
      final'.errorMessage `shouldBe` Just "代理请求失败：500 Internal Server Error"

    it "代理发来的结束错误保留远端文案" $ do
      let message = "The provider failed to complete the request" :: Text
          failure = object ["type" .= ("error" :: Text), "reason" .= Errored, "errorMessage" .= message, "usage" .= emptyUsage]
      (_, fetch) <- respondingWith 64 (line startEvent <> line failure)
      (events, final) <- runProxy fetch
      map eventTag events `shouldBe` ["start", "error"]
      final.errorMessage `shouldBe` Just message

    it "请求体含模型、对话记录与可序列化的选项；密钥与中止信号不发给服务器" $ do
      (seen, fetch) <- respondingWith 64 (line startEvent <> line (doneEvent Stop))
      _ <- runProxy fetch
      requests <- readIORef seen
      case requests of
        [request] -> case request.requestBody >>= Aeson.decodeStrict of
          Just (Object fields) -> do
            Object modelFields <- pure (fromMaybe Null (KeyMap.lookup "model" fields))
            KeyMap.lookup "id" modelFields `shouldBe` Just (String "mock")
            Object optionFields <- pure (fromMaybe Null (KeyMap.lookup "options" fields))
            KeyMap.lookup "sessionId" optionFields `shouldBe` Just (String "session-1")
            KeyMap.lookup "temperature" optionFields `shouldBe` Just (toJSON (0.2 :: Double))
            KeyMap.lookup "maxTokens" optionFields `shouldBe` Just (toJSON (99 :: Int))
            KeyMap.member "apiKey" optionFields `shouldBe` False
            KeyMap.member "signal" optionFields `shouldBe` False
            Object contextFields <- pure (fromMaybe Null (KeyMap.lookup "context" fields))
            KeyMap.member "messages" contextFields `shouldBe` True
          other -> expectationFailure ("期望 JSON 对象，实际是 " ++ show other)
        other -> expectationFailure ("期望一次请求，实际是 " ++ show (length other))

    it "读完一个分片之后请求被中止：以 aborted 失败结束" $ do
      controller <- newAbortController
      abortedFlag <- newIORef False
      let fetch request = do
            forM_ request.requestSignal \signal -> void (onAbort signal (writeIORef abortedFlag True))
            let waitForAbort = do
                  aborted <- readIORef abortedFlag
                  if aborted then pure () else threadDelay 1000 >> waitForAbort
            -- 第一个分片立刻到达，之后的分片要等到请求被中止才到。
            delivered <- newIORef False
            pure
              HttpResponse
                { responseStatus = 200
                , responseStatusText = "OK"
                , responseHeaders = KeyMap.fromList []
                , responseChunks = do
                    first <- readIORef delivered
                    writeIORef delivered True
                    if first
                      then waitForAbort >> pure (Just (line (textStartEvent 0)))
                      else pure (Just (line startEvent))
                }
      stream <-
        streamProxy
          fetch
          mockModel
          (normalizeContext emptyContext)
          proxyOptions{proxySignal = Just controller.signal}
      firstEvent <- next stream
      case firstEvent of
        Just event -> do
          eventTag event `shouldBe` "start"
          abort controller
          remaining <- streamToList stream
          map eventTag remaining `shouldBe` ["error"]
          final <- awaitResult stream
          final.stopReason `shouldBe` Failed Aborted
          final.errorMessage `shouldBe` Just "代理请求已中止"
        Nothing -> expectationFailure "期望先收到 start"

    it "分片边界切开多字节字符与换行符时仍然正确" $ do
      let body =
            mconcat
              [ line startEvent
              , line (textStartEvent 0)
              , line (textDeltaEvent 0 "你好，")
              , line (textDeltaEvent 0 "世界")
              , line (textEndEvent 0 (Just "sig"))
              , line (doneEvent Stop)
              ]
      (_, fetch) <- respondingWith 1 body
      (events, final) <- runProxy fetch
      map eventTag events
        `shouldBe` ["start", "text_start", "text_delta", "text_delta", "text_end", "done"]
      textsOf final `shouldBe` ["你好，世界"]
      case final.assistantContent of
        [TextBlock block] -> block.textSignature `shouldBe` Just "sig"
        _ -> expectationFailure "期望一个文本块"

  describe "applyProxyEvent" $ do
    let initial = initialProxyState mockModel (Timestamp 0)

    it "按顺序重建部分消息" $ do
      final <-
        applyAll
          initial
          [ ProxyStart
          , ProxyTextStart 0
          , ProxyTextDelta 0 "he"
          , ProxyTextDelta 0 "llo"
          , ProxyTextEnd 0 Nothing
          , ProxyThinkingStart 1
          , ProxyThinkingDelta 1 "hmm"
          , ProxyThinkingEnd 1 Nothing
          , ProxyDone Stop emptyUsage Nothing
          ]
      describeContent final `shouldBe` ["text:hello", "thinking:hmm"]
      (proxyPartial final).stopReason `shouldBe` Completed Stop

    it "工具调用的参数随着分片增长；每个事件带着更新后的部分消息" $ do
      let deltas = [ProxyToolCallDelta 0 chunk | chunk <- ["{\"path\":", "\"a.ts\",", "\"content\":\"x", "\"}"]]
          start = ProxyToolCallStart 0 "call_1" "write"
      Right (startEventSeen, started) <- pure (applyProxyEvent start initial)
      eventTag startEventSeen `shouldBe` "toolcall_start"
      grown <- applyAll started deltas
      argumentsOf grown `shouldBe` [KeyMap.fromList [("path", String "a.ts"), ("content", String "x")]]
      let complete = Content.toolCall "call_1" "write" (KeyMap.fromList [("path", String "a.ts"), ("content", String "full")])
      Right (endEvent, _) <- pure (applyProxyEvent (ProxyToolCallEnd 0 complete) grown)
      eventTag endEvent `shouldBe` "toolcall_end"

    it "协议不对时报告说明，而不是抛出异常" $ do
      case applyProxyEvent (ProxyTextDelta 3 "x") initial of
        Left message -> message `shouldBe` "内容下标 3 超出范围"
        Right _ -> expectationFailure "期望协议错误"
      thinking <- applyAll initial [ProxyThinkingStart 0]
      case applyProxyEvent (ProxyTextDelta 0 "x") thinking of
        Left message -> message `shouldBe` "收到文本事件，但下标 0 处不是文本块"
        Right _ -> expectationFailure "期望协议错误"
