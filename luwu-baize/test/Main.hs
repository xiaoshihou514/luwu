{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}

module Main (main) where

import Baize.Abort qualified as Baize
import Baize.Api qualified as Baize
import Baize.Diagnostic qualified as Baize
import Baize.EventStream qualified as Baize
import Baize.Faux qualified as Faux
import Baize.Models qualified as Models
import Baize.Types qualified as Baize
import Control.Exception (finally, toException)
import Data.Aeson (FromJSON, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Luwu.Agent (Agent, AgentOptions (..), Prompt (..), agentState, defaultOptions, newAgent, prompt, subscribe)
import Luwu.Agent.Event (AgentEvent (..))
import Luwu.Agent.State (AgentInitialState (..), AgentState (..), emptyInitialState)
import Luwu.Agent.Tool (AgentTool, agentTool, compileTool, jsonParams, toolResult)
import Luwu.Ai.Abort qualified as Abort
import Luwu.Ai.Content qualified as Content
import Luwu.Ai.Event (AssistantMessageEvent (..), eventTag)
import Luwu.Ai.EventStream qualified as Stream
import Luwu.Ai.Message qualified as Message
import Luwu.Ai.Model qualified as Model
import Luwu.Ai.Options qualified as Options
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Transcript qualified as Transcript
import Luwu.Ai.Usage (Usage (output))
import Luwu.Baize (streamWithBaize, toLuwuModel)
import Luwu.Schema.Builders (Property (..), defaultObjectOptions, defaultStrOptions, obj, str)
import System.Timeout (timeout)
import Test.Hspec (around_, describe, expectationFailure, hspec, it, shouldBe, shouldNotBe, shouldReturn, shouldSatisfy)

main :: IO ()
main = hspec $ around_ withDeadline $ describe "陆吾的白泽适配" do
  it "按提供商和编号查找自定义接口的模型，并保留模型信息与响应回调" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    found <- requireJust "目录里没有目标模型" =<< Models.getModelOfType Models.ChatKind models providerId modelId
    Baize.modelInfoType found `shouldBe` Baize.Chat
    fmap Baize.modelApiText (Baize.narrowApi @'Baize.CustomApi found) `shouldBe` Just apiId
    model.modelId `shouldBe` modelId
    model.modelName `shouldBe` "离线模型"
    model.provider `shouldBe` Model.ProviderId providerId
    model.api `shouldBe` Model.Api apiId
    model.input `shouldBe` [Model.Text, Model.Image]
    model.reasoning `shouldBe` True
    model.contextWindow `shouldBe` 8192
    model.maxTokens `shouldBe` 1024
    (model.rank, model.label) `shouldBe` (Just 2, Just "测试")
    reply <- Faux.fauxAssistantMessage [Faux.fauxText "12345678"] Faux.defaultFauxMessageOptions
    Faux.fauxSetResponses faux [Faux.FauxReply reply]
    responses <- newIORef []
    let options = Options.defaultSimpleStreamOptions{Options.onResponse = Just (\response target -> modifyIORef' responses ((response.status, target) :))}
    response <- streamWithBaize models model userContext options
    final <- Stream.awaitResult response
    (final.api, final.provider, final.model) `shouldBe` (model.api, model.provider, model.modelId)
    final.stopReason `shouldBe` Message.Completed Message.Stop
    final.assistantContent `shouldBe` [Content.mkText "12345678"]
    output final.usage `shouldBe` 2
    readIORef responses `shouldReturn` [(200, model)]
    callCount faux `shouldReturn` 1

  it "按顺序转发思考和正文的增量，并保留已经取出的部分快照" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions{Faux.foTokenSize = (1, 1)}
    let replyOptions = Faux.defaultFauxMessageOptions{Faux.fmStopReason = Baize.StopLength, Faux.fmResponseId = Just "response-1"}
    reply <- Faux.fauxAssistantMessage [Faux.fauxThinking "plan", Faux.fauxText "abcdefgh"] replyOptions
    Faux.fauxSetResponses faux [Faux.FauxReply reply]
    response <- streamWithBaize models model userContext Options.defaultSimpleStreamOptions
    events <- Stream.streamToList response
    case events of
      [ Start initial
        , ThinkingStart 0 _
        , ThinkingDelta 0 "plan" _
        , ThinkingEnd 0 "plan" _
        , TextStart 1 _
        , TextDelta 1 "abcd" firstText
        , TextDelta 1 "efgh" secondText
        , TextEnd 1 "abcdefgh" _
        , Done Message.Length final
        ] -> do
          initial.assistantContent `shouldBe` []
          initial.stopReason `shouldBe` Message.Pending
          textOf firstText `shouldBe` "abcd"
          textOf secondText `shouldBe` "abcdefgh"
          firstText.stopReason `shouldBe` Message.Pending
          final.stopReason `shouldBe` Message.Completed Message.Length
          final.responseId `shouldBe` Just "response-1"
          Stream.awaitResult response `shouldReturn` final
      other -> expectationFailure ("事件不符预期：" <> show other)

  it "按原顺序转发系统小节、图片与带签名的历史消息" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    seen <- newIORef []
    let sections = [("z", Just "先"), ("a", Just "后"), ("old", Nothing)]
        system = Message.SystemMessage (Message.PromptText "规则") (Just (Message.SectionUpdates sections)) Nothing Nothing (Timestamp 1)
        picture = Content.ImageBlock (Content.ImageContent "aW1hZ2U=" "image/png")
        user = Message.UserMessage (Message.UserBlocks [Content.mkText "看图", picture]) (Timestamp 2)
        text = Content.TextBlock (Content.TextContent "先前的回答" (Just "text-id"))
        thinking = Content.ThinkingBlock (Content.ThinkingContent "" (Just "opaque") (Just True))
        earlier = Message.assistantMessage (Timestamp 3) model.api model.provider model.modelId [thinking, text]
        context = Transcript.normalizeContext (Transcript.Context Nothing [Message.MSystem system, Message.MUser user, Message.MAssistant earlier] Nothing)
    Faux.fauxSetResponses
      faux
      [ Faux.FauxFactory \incoming _ _ _ -> do
          modifyIORef' seen (Baize.transcriptMessages incoming :)
          Faux.fauxAssistantMessage [Faux.fauxText "收到"] Faux.defaultFauxMessageOptions
      ]
    response <- streamWithBaize models model context Options.defaultSimpleStreamOptions
    final <- Stream.awaitResult response
    final.stopReason `shouldBe` Message.Completed Message.Stop
    readIORef seen >>= \case
      [[Baize.MSystem actualSystem, Baize.MUser actualUser, Baize.MAssistant actualReply]] -> do
        Baize.smSections actualSystem `shouldBe` sections
        Baize.umContent actualUser `shouldBe` Baize.UserBlocks [Baize.UText (Baize.TextContent "看图" Nothing), Baize.UImage (Baize.ImageContent "aW1hZ2U=" "image/png")]
        Baize.amContent actualReply `shouldBe` [Baize.AThinking (Baize.ThinkingContent "" (Just "opaque") True), Baize.AText (Baize.TextContent "先前的回答" (Just "text-id"))]
      other -> expectationFailure ("白泽没有收到原来的消息次序：" <> show other)

  it "执行陆吾工具，并向下一次白泽请求回传原调用和执行结果" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    tool <- either (fail . show) pure (compileTool echoTool)
    let arguments = KeyMap.singleton "label" (String "小陆")
    call <- Faux.fauxToolCall "echo" arguments (Just "call-1")
    firstReply <- Faux.fauxAssistantMessage [call] Faux.defaultFauxMessageOptions{Faux.fmStopReason = Baize.StopToolUse}
    requests <- newIORef []
    let capture context = modifyIORef' requests (Baize.transcriptMessages context :)
    Faux.fauxSetResponses
      faux
      [ Faux.FauxFactory \context _ _ _ -> capture context >> pure firstReply
      , Faux.FauxFactory \context _ _ _ -> do
          capture context
          let resultTexts =
                [ Baize.txText text
                | Baize.MToolResult result <- Baize.transcriptMessages context
                , Baize.UText text <- Baize.trContent result
                ]
          Faux.fauxAssistantMessage [Faux.fauxText (Text.concat resultTexts)] Faux.defaultFauxMessageOptions
      ]
    let initial = emptyInitialState{initialSystemPrompt = Just "请使用工具。", initialModel = Just model, initialTools = Just [tool]}
    agent <- newAgent (defaultOptions (streamWithBaize models)){initialState = initial} :: IO (Agent ())
    toolsSeen <- newIORef []
    _ <- subscribe agent \event _ -> case event of
      MessageUpdate _ (ToolCallEnd 0 toolCall _) -> modifyIORef' toolsSeen (toolCall :)
      _ -> pure ()
    prompt agent (TextPrompt "请回声。" [])
    readIORef toolsSeen `shouldReturn` [Content.toolCall "call-1" "echo" arguments]
    calls <- reverse <$> readIORef requests
    case calls of
      [[Baize.MSystem system, Baize.MUser user], [Baize.MSystem _, Baize.MUser _, Baize.MAssistant first, Baize.MToolResult result]] -> do
        Baize.smContent system `shouldBe` Baize.SystemText "请使用工具。"
        map Baize.toolName (Baize.smToolsAdded system) `shouldBe` ["echo"]
        Baize.umContent user `shouldBe` Baize.UserText "请回声。"
        Baize.amContent first `shouldBe` [call]
        Baize.trToolCallId result `shouldBe` "call-1"
        Baize.trToolName result `shouldBe` "echo"
        Baize.trIsError result `shouldBe` False
        Baize.trContent result `shouldBe` [Baize.UText (Baize.TextContent "回声：小陆" Nothing)]
      other -> expectationFailure ("白泽收到的两轮记录不符预期：" <> show other)
    state <- agentState agent
    [textOf message | Message.MAssistant message <- state.messages] `shouldBe` ["", "回声：小陆"]
    callCount faux `shouldReturn` 2
    Faux.fauxPendingResponseCount faux `shouldReturn` 0

  it "在请求之前取消时只发出取消事件，不消耗提供商的回复" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    reply <- Faux.fauxAssistantMessage [Faux.fauxText "仍在队列里"] Faux.defaultFauxMessageOptions
    Faux.fauxSetResponses faux [Faux.FauxReply reply]
    controller <- Abort.newAbortController
    Abort.abort controller
    let options = Options.defaultSimpleStreamOptions{Options.signal = Just controller.signal}
    response <- streamWithBaize models model userContext options
    final <- expectImmediateError response Message.Aborted
    final.assistantContent `shouldBe` []
    callCount faux `shouldReturn` 0
    Faux.fauxPendingResponseCount faux `shouldReturn` 1

  it "收到第一段正文后取消，转发白泽的取消原因和已生成内容" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions{Faux.foTokensPerSecond = Just 5, Faux.foTokenSize = (1, 1)}
    let fullText = Text.replicate 128 "abcd"
    reply <- Faux.fauxAssistantMessage [Faux.fauxText fullText] Faux.defaultFauxMessageOptions
    Faux.fauxSetResponses faux [Faux.FauxReply reply]
    controller <- Abort.newAbortController
    let options = Options.defaultSimpleStreamOptions{Options.signal = Just controller.signal}
    flip finally (Abort.abort controller) do
      response <- streamWithBaize models model userContext options
      Stream.next response >>= \case
        Just (Start _) -> pure ()
        other -> expectationFailure ("第一个事件不是开始事件：" <> show other)
      Stream.next response >>= \case
        Just (TextStart 0 _) -> pure ()
        other -> expectationFailure ("正文没有开始：" <> show other)
      Stream.next response >>= \case
        Just (TextDelta 0 "abcd" partial) -> textOf partial `shouldBe` "abcd"
        other -> expectationFailure ("没有收到首段正文：" <> show other)
      Abort.abort controller
      rest <- Stream.streamToList response
      case reverse rest of
        Error Message.Aborted final : _ -> do
          final.stopReason `shouldBe` Message.Failed Message.Aborted
          final.errorMessage `shouldBe` Just (Baize.errorMessageOf (toException (Baize.Aborted Nothing)))
          let partialText = textOf final
          partialText `shouldSatisfy` Text.isPrefixOf "abcd"
          fullText `shouldSatisfy` Text.isPrefixOf partialText
          partialText `shouldNotBe` fullText
          Stream.awaitResult response `shouldReturn` final
        other -> expectationFailure ("白泽没有以取消结束：" <> show other)
      callCount faux `shouldReturn` 1

  it "模型不存在或接口不匹配时在准备阶段失败，不发开始事件" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    let missing = model{Model.modelId = "missing-model"}
        wrongApi = model{Model.api = Model.Api "openai-responses"}
        check target = do
          response <- streamWithBaize models target userContext Options.defaultSimpleStreamOptions
          final <- expectImmediateError response Message.Errored
          (final.api, final.provider, final.model) `shouldBe` (target.api, target.provider, target.modelId)
    check missing
    check wrongApi
    callCount faux `shouldReturn` 0

  it "拒绝不能转接的旧版 HTTP 回调和父遥测跨度" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    let withFetch = Options.defaultSimpleStreamOptions{Options.fetch = Just (\_ -> fail "不应调用旧版 HTTP 回调")}
        withTelemetry = Options.defaultSimpleStreamOptions{Options.telemetry = Just (String "legacy-span")}
        check field options = do
          response <- streamWithBaize models model userContext options
          final <- expectImmediateError response Message.Errored
          fmap Text.toLower final.errorMessage `shouldSatisfy` maybe False (Text.isInfixOf field)
    check "fetch" withFetch
    check "telemetry" withTelemetry
    callCount faux `shouldReturn` 0

  it "保留提供商失败时的已生成内容和结构化诊断" do
    (models, faux, model) <- fixture Faux.defaultFauxProviderOptions
    let details = KeyMap.singleton "stage" (String "replay")
        info = Baize.DiagnosticErrorInfo (Just "FauxFailure") "流中故障" Nothing (Just (Baize.CodeNumber 503))
        diagnostic = Baize.mkDiagnostic 123 "provider-error" (Just info) (Just details)
        replyOptions = Faux.defaultFauxMessageOptions{Faux.fmStopReason = Baize.StopError, Faux.fmErrorMessage = Just "流中故障"}
    reply <- Faux.fauxAssistantMessage [Faux.fauxText "已生成"] replyOptions
    Faux.fauxSetResponses faux [Faux.FauxReply reply{Baize.amDiagnostics = Just [diagnostic]}]
    response <- streamWithBaize models model userContext Options.defaultSimpleStreamOptions
    events <- Stream.streamToList response
    map eventTag events `shouldBe` ["start", "text_start", "text_delta", "text_end", "error"]
    case reverse events of
      Error Message.Errored final : _ -> do
        final.stopReason `shouldBe` Message.Failed Message.Errored
        final.errorMessage `shouldBe` Just "流中故障"
        final.assistantContent `shouldBe` [Content.mkText "已生成"]
        let expectedInfo = Message.DiagnosticErrorInfo (Just "FauxFailure") "流中故障" Nothing (Just (Number 503))
        final.diagnostics `shouldBe` Just [Message.Diagnostic "provider-error" (Timestamp 123) (Just expectedInfo) (Just details)]
      other -> expectationFailure ("白泽没有以错误结束：" <> show other)

providerId, modelId, apiId :: Text
providerId = "test-provider"
modelId = "test-model"
apiId = "faux:luwu-tests"

fixture :: Faux.FauxProviderOptions -> IO (Models.Models, Faux.FauxProviderHandle, Model.Model)
fixture options = do
  models <- Models.createModels Models.defaultCreateModelsOptions
  let model =
        (Faux.fauxModelDefinition modelId)
          { Faux.fdName = Just "离线模型"
          , Faux.fdReasoning = True
          , Faux.fdContextWindow = 8192
          , Faux.fdMaxTokens = 1024
          , Faux.fdRank = Just 2
          , Faux.fdLabel = Just "测试"
          }
  faux <- Faux.fauxProvider options{Faux.foApi = Just apiId, Faux.foProvider = providerId, Faux.foModels = [Faux.fauxModelDefinition "decoy", model]}
  Models.setProvider models (Faux.fauxProviderValue faux)
  found <- requireJust "没有创建目标模型" (Faux.fauxGetModel faux (Just modelId))
  pure (models, faux, toLuwuModel (Baize.SomeModel found))

userContext :: Transcript.TranscriptContext
userContext = Transcript.normalizeContext (Transcript.Context Nothing [Message.userMessage (Timestamp 1) "问题"] Nothing)

newtype EchoArguments = EchoArguments {label :: Text}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

echoTool :: AgentTool EchoArguments
echoTool =
  agentTool "echo" "回传给定文字" (jsonParams schema) \_ arguments _ _ ->
    pure (toolResult [Content.mkText ("回声：" <> arguments.label)])
 where
  schema = obj [("label", Required (str defaultStrOptions))] defaultObjectOptions

textOf :: Message.AssistantMessage -> Text
textOf message = Content.contentText "" message.assistantContent

callCount :: Faux.FauxProviderHandle -> IO Int
callCount faux = Faux.fsCallCount <$> Faux.fauxGetState faux

expectImmediateError :: Stream.AssistantMessageEventStream -> Message.ErrorReason -> IO Message.AssistantMessage
expectImmediateError response reason = do
  events <- Stream.streamToList response
  case events of
    [Error actual final] -> do
      actual `shouldBe` reason
      final.stopReason `shouldBe` Message.Failed reason
      final.errorMessage `shouldSatisfy` maybe False (not . Text.null)
      Stream.awaitResult response `shouldReturn` final
      pure final
    other -> fail ("期望只有一个结束错误，收到：" <> show other)

requireJust :: String -> Maybe a -> IO a
requireJust message = maybe (fail message) pure

withDeadline :: IO () -> IO ()
withDeadline action = do
  result <- timeout 5_000_000 action
  result `shouldBe` Just ()
