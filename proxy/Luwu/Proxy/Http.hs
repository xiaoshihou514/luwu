{- | 代理流函数的 HTTP 传输：建立在 http-client 上的 'FetchFunction'。

与 JavaScript 的 @fetch@ 保持一致：错误的状态码照常返回响应，由调用方检查；
不设响应头超时，需要超时的地方由调用方用中止信号表达。
'newTlsManager' 造出连接管理器，'httpFetch' 把它变成可以注入的取数函数。
-}
module Luwu.Proxy.Http (
  HttpFetchAborted (..),
  httpFetch,
  newTlsManager,
  streamProxyHttp,
) where

import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (Exception (..), asyncExceptionFromException, asyncExceptionToException, mask_, onException, throwIO)
import Control.Monad (join, when)
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as B
import Data.CaseInsensitive qualified as CI
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Luwu.Ai.Abort (isAborted, onAbort)
import Luwu.Ai.EventStream (AssistantMessageEventStream)
import Luwu.Ai.Http (FetchFunction, HttpRequest (..), HttpResponse (..))
import Luwu.Ai.Model (Model)
import Luwu.Ai.Transcript (TranscriptContext)
import Luwu.Proxy (ProxyStreamOptions, streamProxy)
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.TLS qualified as TLS
import Network.HTTP.Types qualified as W
import Prelude

{- | 请求因中止信号而取消。'requestSignal' 触发时，正在等待网络的线程
（调用 'httpFetch' 或 'responseChunks' 的那个）收到这个异常，之后再读正文也抛它。
-}
data HttpFetchAborted = HttpFetchAborted
  deriving (Eq)

-- 部分 GHC 版本展示异步异常包装时走 Show，而不是调用内部异常的 displayException。
instance Show HttpFetchAborted where
  show HttpFetchAborted = "HTTP 请求已中止"

instance Exception HttpFetchAborted where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

{- | 基于 http-client 的 'FetchFunction'。

请求头以原来的头名与大小写发出，@Host@、@Accept-Encoding@、@Content-Length@ 由 http-client 补充。
连接在正文读完、读取出错或信号触发时释放；调用方既不读完也不中止的话，连接会一直占着，
直到响应被回收。

中止：http-client 没有取消接口，所以这里记下正在等待网络的线程，信号触发时向它抛出
'HttpFetchAborted'，并关闭响应。
-}
httpFetch :: H.Manager -> FetchFunction
httpFetch manager request = do
  clientRequest <- toClientRequest request
  waiting <- newIORef Nothing
  release <- newIORef (pure ())
  finished <- newIORef False
  let
    -- 在 mask 之内调用：先确认信号没有触发，再把自己登记为正在等待的线程。
    -- 登记之前看得到信号已经触发，登记之后一定有人来打断，两步之间没有空隙。
    beginWaiting = do
      aborted <- maybe (pure False) isAborted request.requestSignal
      when aborted (throwIO HttpFetchAborted)
      myThreadId >>= writeIORef waiting . Just

    endWaiting = writeIORef waiting Nothing

    close = join (readIORef release)

    -- 先打断正在等待的线程，再释放连接。反过来做的话，被关闭惊醒的线程可能在异常送达之前
    -- 又去读那个已经关掉的套接字。
    cancel = do
      readIORef waiting >>= maybe (pure ()) (\thread -> throwTo thread HttpFetchAborted)
      close

  unregister <- maybe (pure (pure ())) (\signal -> onAbort signal cancel) request.requestSignal
  response <-
    mask_
      ( do
          beginWaiting
          response <- H.responseOpen clientRequest manager `onException` endWaiting
          -- 响应到手后先装好释放动作再走出 mask：之后无论从哪里退出，连接都有人释放。
          writeIORef release (H.responseClose response)
          endWaiting
          pure response
      )
      `onException` (close <* unregister)

  let
    readChunk = do
      done <- readIORef finished
      if done
        then pure Nothing
        else mask_ $ do
          beginWaiting
          chunk <- H.brRead (H.responseBody response) `onException` (endWaiting <* close <* unregister)
          endWaiting
          if B.null chunk
            then Nothing <$ (close <* writeIORef finished True <* unregister)
            else pure (Just chunk)

  pure
    HttpResponse
      { responseStatus = W.statusCode (H.responseStatus response)
      , responseStatusText = decodeUtf8 (W.statusMessage (H.responseStatus response))
      , responseHeaders = toFetchHeaders (H.responseHeaders response)
      , responseChunks = readChunk
      }

-- | 把 'HttpRequest' 转成 http-client 的请求。
toClientRequest :: HttpRequest -> IO H.Request
toClientRequest request = do
  parsed <- H.parseRequest (T.unpack request.requestUrl)
  pure
    parsed
      { H.method = encodeUtf8 request.requestMethod
      , H.requestHeaders =
          [(CI.mk (encodeUtf8 (toText name)), encodeUtf8 value) | (name, value) <- KeyMap.toList request.requestHeaders]
      , H.requestBody = maybe "" H.RequestBodyBS request.requestBody
      , -- fetch 没有响应头超时；流式响应的首字节可能很久才到。
        H.responseTimeout = H.responseTimeoutNone
      }

-- | 响应头转成 @KeyMap Text@，头名保留服务器发来时的大小写。
toFetchHeaders :: W.ResponseHeaders -> KeyMap Text
toFetchHeaders headers =
  KeyMap.fromList [(fromText (decodeUtf8 (CI.original name)), decodeUtf8 value) | (name, value) <- headers]

-- | 带 TLS 的连接管理器（默认设置）。创建的代价不小，整个程序共用一个。
newTlsManager :: IO H.Manager
newTlsManager = TLS.newTlsManager

-- | 经由代理服务器的流函数，请求经 @manager@ 发出。
streamProxyHttp ::
  H.Manager -> Model -> TranscriptContext -> ProxyStreamOptions -> IO AssistantMessageEventStream
streamProxyHttp manager = streamProxy (httpFetch manager)
