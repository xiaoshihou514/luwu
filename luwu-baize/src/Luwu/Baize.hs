{- | 把白泽的模型目录接入陆吾的智能体循环。

用 'toLuwuModel' 把白泽目录里的聊天模型设为陆吾的模型，再把
@streamWithBaize models@ 传给 @defaultOptions@。陆吾继续管理工具与对话状态，
白泽负责认证、接口分派和网络传输；调用方无需转换消息或消费第二条事件流。
-}
module Luwu.Baize (
  streamWithBaize,
  toLuwuModel,
) where

import Baize.Abort qualified as BAbort
import Baize.EventStream qualified as BStream
import Baize.Models qualified as Baize
import Baize.Types qualified as B
import Control.Concurrent (forkIOWithUnmask)
import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, mask_, try)
import Control.Monad (void)
import Data.List (find)
import Data.Text (Text)
import Luwu.Agent.Config (StreamFn)
import Luwu.Ai.Abort qualified as LAbort
import Luwu.Ai.Event qualified as L
import Luwu.Ai.EventStream qualified as LStream
import Luwu.Ai.Message qualified as L
import Luwu.Ai.Model qualified as L
import Luwu.Ai.Options qualified as L
import Luwu.Ai.Time (currentTimestamp)
import Luwu.Baize.Internal.Options (toBaizeOptions, toLuwuModel)
import Luwu.Baize.Internal.Transcript (fromBaizeEvent, toBaizeContext)

{- | 从白泽目录里选择与陆吾模型的提供方、编号、接口都一致的聊天模型。

请求采用白泽目录中的模型配置；如果要更改地址或模型专属参数，应修改白泽提供方或目录，
而不是修改陆吾侧的模型副本。已有中止信号会传入白泽，并在请求结束时注销转发回调。
不兼容的旧版 HTTP 注入和遥测选项、找不到模型、接口不匹配都以准备阶段的错误事件报告。
-}
streamWithBaize :: Baize.Models -> StreamFn
streamWithBaize models model context options = mask_ do
  stream <- LStream.newAssistantMessageEventStream
  _ <- forkIOWithUnmask \unmask -> do
    outcome <- try (unmask (withSignal options.signal (request stream)))
    case outcome of
      Right () -> pure ()
      Left exception -> finishException stream exception
  pure stream
 where
  request stream signal = do
    let provider = model.provider.providerName
        identifier = model.modelId
        api = model.api.apiName
        address = provider <> "/" <> identifier
        candidates = filter ((== identifier) . B.modelInfoId)
    case toBaizeOptions model signal options of
      Left problem -> finishError stream L.Errored problem
      Right mapped -> do
        listed <- cancellable signal (Baize.getModels models (Just provider))
        let available = candidates listed
        case find ((== api) . B.modelInfoApi) available of
          Just (B.SomeModel selected) -> do
            source <- Baize.streamSimple models selected (toBaizeContext context) (Baize.plainRequest mapped)
            void (BStream.collectEvents source (LStream.push stream . fromBaizeEvent))
          Nothing
            | null available -> finishError stream L.Errored ("白泽目录中没有聊天模型：" <> address)
            | otherwise -> finishError stream L.Errored ("白泽目录中该模型的接口与陆吾模型不匹配：" <> address <> "（" <> api <> "）")

  finishError :: LStream.AssistantMessageEventStream -> L.ErrorReason -> Text -> IO ()
  finishError stream reason problem = do
    now <- currentTimestamp
    let initial = L.assistantMessage now model.api model.provider model.modelId []
        result = initial{L.stopReason = L.Failed reason, L.errorMessage = Just problem}
    LStream.push stream (L.Error reason result)

  finishException :: LStream.AssistantMessageEventStream -> SomeException -> IO ()
  finishException stream exception
    | Just (_ :: SomeAsyncException) <- fromException exception = LStream.failWith stream exception
    | Just (_ :: BAbort.Aborted) <- fromException exception = finishError stream L.Aborted (BStream.errorMessageOf exception)
    | otherwise = finishError stream L.Errored (BStream.errorMessageOf exception)

withSignal :: Maybe LAbort.AbortSignal -> (Maybe BAbort.AbortSignal -> IO a) -> IO a
withSignal Nothing action = action Nothing
withSignal (Just source) action = do
  signal <- BAbort.controllerSignal <$> BAbort.newAbortController
  bracket (LAbort.onAbort source (BAbort.abort signal)) id \_ -> do
    BAbort.throwIfAborted signal
    action (Just signal)

cancellable :: Maybe BAbort.AbortSignal -> IO a -> IO a
cancellable Nothing action = action
cancellable (Just signal) action = BAbort.raceAbort signal action
