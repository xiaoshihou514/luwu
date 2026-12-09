{- | 可注入的 HTTP 实现，对应 JavaScript 的 @fetch@。

两个地方用到它：流选项里的 @fetch@（提供方适配器的可替换 HTTP 实现），
以及代理流函数的传输层。这里只描述"发一次请求、按到达顺序读正文分块"这一最小接口。
-}
module Luwu.Ai.Http (
  HttpRequest (..),
  HttpResponse (..),
  FetchFunction,
  responseHeader,
) where

import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.Abort (AbortSignal)
import Prelude

-- | 一次 HTTP 请求。
data HttpRequest = HttpRequest
  { requestMethod :: !Text
  -- ^ 方法，例如 @"POST"@。
  , requestUrl :: !Text
  -- ^ 完整的地址。
  , requestHeaders :: !(KeyMap Text)
  -- ^ 请求头。
  , requestBody :: Maybe ByteString
  -- ^ 请求体。
  , requestSignal :: Maybe AbortSignal
  -- ^ 触发后应当取消请求。
  }

{- | 一次 HTTP 响应：状态行、响应头，以及按到达顺序读取正文分块的动作
（返回 @Nothing@ 表示正文读完）。错误的状态码同样产生响应，由调用方检查。
-}
data HttpResponse = HttpResponse
  { responseStatus :: !Int
  , responseStatusText :: !Text
  -- ^ 状态短语，例如 @"OK"@。
  , responseHeaders :: !(KeyMap Text)
  , responseChunks :: IO (Maybe ByteString)
  }

-- | 注入的 HTTP 实现。网络层面的失败以异常抛出。
type FetchFunction = HttpRequest -> IO HttpResponse

-- | 不区分大小写地查响应头。
responseHeader :: Text -> HttpResponse -> Maybe Text
responseHeader name response =
  case [value | (key, value) <- KeyMap.toList response.responseHeaders, T.toLower (toText key) == T.toLower name] of
    (value : _) -> Just value
    [] -> Nothing
