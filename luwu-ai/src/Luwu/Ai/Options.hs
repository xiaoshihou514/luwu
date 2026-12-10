{- | 流式请求的选项：认证、传输、采样、思考强度，以及各种观察回调。

上游把 @StreamOptions@ 与扩展它的 @SimpleStreamOptions@ 分成两个接口；luwu 只用到后者，
所以这里是一个平铺的记录。可选字段一律是 @Maybe@，缺省值由接口适配器决定。
-}
module Luwu.Ai.Options (
  -- * 传输与采样
  Transport (..),
  SamplingParams,
  ThinkingBudgets (..),
  ToolChoice (..),
  DeferredRequest (..),
  DeferredWindow (..),

  -- * 提供方请求
  ProviderEnv,
  ProviderHeaders (..),
  ProviderResponse (..),
  TelemetrySpan,

  -- * 选项
  SimpleStreamOptions (..),
  defaultSimpleStreamOptions,
) where

import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value (..),
  object,
  toEncoding,
  withObject,
  (.:?),
  (.=),
 )
import Data.Aeson.KeyMap (KeyMap)
import Data.Text (Text)
import GHC.Generics (Generic)
import Luwu.Ai.Abort (AbortSignal)
import Luwu.Ai.Http (FetchFunction)
import Luwu.Ai.Identity (ClientIdentity)
import Luwu.Ai.Json (JsonObject, JsonValue, parseTagTable, recordParseJSON, recordToEncoding, recordToJSON, tagTable, tagToJSON)
import Luwu.Ai.Model (CacheRetention, Model, ThinkingLevel)
import Prelude

--------------------------------------------------------------------------------
-- 传输与采样
--------------------------------------------------------------------------------

-- | 首选的传输方式。不支持多种传输的提供方忽略它。
data Transport = Sse | WebSocket | WebSocketCached | Auto
  deriving stock (Eq, Ord, Show, Enum, Bounded)

transportTag :: Transport -> Text
transportTag = \case
  Sse -> "sse"
  WebSocket -> "websocket"
  WebSocketCached -> "websocket-cached"
  Auto -> "auto"

instance ToJSON Transport where
  toJSON = tagToJSON transportTag
  toEncoding = toEncoding . transportTag

instance FromJSON Transport where
  parseJSON = parseTagTable "Transport" (tagTable transportTag)

-- | 任意的采样参数，按键原样并入请求体。
type SamplingParams = JsonObject

-- | 各思考强度的词元预算（仅用于按词元计预算的提供方）。
data ThinkingBudgets = ThinkingBudgets
  { minimal :: Maybe Int
  , low :: Maybe Int
  , medium :: Maybe Int
  , high :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ThinkingBudgets where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ThinkingBudgets where
  parseJSON = recordParseJSON

-- | 与提供方无关的工具选择。
data ToolChoice = ChooseAutomatically | ChooseNoTool
  deriving stock (Eq, Ord, Show, Enum, Bounded)

toolChoiceTag :: ToolChoice -> Text
toolChoiceTag = \case
  ChooseAutomatically -> "auto"
  ChooseNoTool -> "none"

instance ToJSON ToolChoice where
  toJSON = tagToJSON toolChoiceTag
  toEncoding = toEncoding . toolChoiceTag

instance FromJSON ToolChoice where
  parseJSON = parseTagTable "ToolChoice" (tagTable toolChoiceTag)

-- | 延迟响应的时间窗口。
data DeferredWindow = Minutes15 | Hour1 | Hours24
  deriving stock (Eq, Ord, Show, Enum, Bounded)

deferredWindowTag :: DeferredWindow -> Text
deferredWindowTag = \case
  Minutes15 -> "15m"
  Hour1 -> "1h"
  Hours24 -> "24h"

instance ToJSON DeferredWindow where
  toJSON = tagToJSON deferredWindowTag
  toEncoding = toEncoding . deferredWindowTag

instance FromJSON DeferredWindow where
  parseJSON = parseTagTable "DeferredWindow" (tagTable deferredWindowTag)

{- | 请求一个可稍后轮询的延迟响应，可选一个时间窗口。
JSON 形式是 @true@，或者带 @window@ 的对象。
-}
newtype DeferredRequest = DeferredRequest {window :: Maybe DeferredWindow}
  deriving stock (Eq, Show)

instance ToJSON DeferredRequest where
  toJSON (DeferredRequest Nothing) = Bool True
  toJSON (DeferredRequest (Just window)) = object ["window" .= window]
  toEncoding = toEncoding . toJSON

instance FromJSON DeferredRequest where
  parseJSON (Bool True) = pure (DeferredRequest Nothing)
  parseJSON value = withObject "DeferredRequest" (\obj -> DeferredRequest <$> obj .:? "window") value

--------------------------------------------------------------------------------
-- 提供方请求
--------------------------------------------------------------------------------

-- | 按提供方给出的环境变量覆盖，优先于进程环境。
type ProviderEnv = KeyMap Text

-- | 附加或覆盖的请求头。@Just@ 的值覆盖同名默认头，@Nothing@（JSON 的 @null@）去掉同名的默认头。
newtype ProviderHeaders = ProviderHeaders (KeyMap (Maybe Text))
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

-- | 一次 HTTP 响应的状态与响应头，传给 @onResponse@ 回调。
data ProviderResponse = ProviderResponse
  { status :: !Int
  , headers :: !(KeyMap Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ProviderResponse where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ProviderResponse where
  parseJSON = recordParseJSON

-- | 请求所属的父遥测跨度。luwu 只转发，不解读。
type TelemetrySpan = JsonValue

--------------------------------------------------------------------------------
-- 选项
--------------------------------------------------------------------------------

-- | 流式请求的全部选项。除注明外都是可选的。
data SimpleStreamOptions = SimpleStreamOptions
  { signal :: Maybe AbortSignal
  -- ^ 中止信号。
  , telemetry :: Maybe TelemetrySpan
  , apiKey :: Maybe Text
  , fetch :: Maybe FetchFunction
  -- ^ 可替换的 HTTP 实现；不支持注入的实现拒绝它。不影响 WebSocket 传输。
  , env :: Maybe ProviderEnv
  , onPayload :: Maybe (JsonValue -> Model -> IO (Maybe JsonValue))
  -- ^ 发送前检查或替换请求体：返回替换后的载荷，@Nothing@ 保持不变。
  , onResponse :: Maybe (ProviderResponse -> Model -> IO ())
  -- ^ 每次收到 HTTP 响应后调用，包括错误响应与重试的响应。覆盖范围因提供方而异。
  , onProviderStreamEvent :: Maybe (JsonValue -> Model -> IO ())
  {- ^ 每个解析后的提供方流事件的观察者，在归一化之前调用。事件数据归适配器所有，只读；
  只有明确支持的适配器才会调用它。
  -}
  , headers :: Maybe ProviderHeaders
  , identity :: Maybe ClientIdentity
  -- ^ 请求如何标识调用方。
  , timeoutMs :: Maybe Int
  -- ^ HTTP 请求超时。
  , maxRetries :: Maybe Int
  -- ^ 客户端重试的最大次数。
  , maxRetryDelayMs :: Maybe Int
  -- ^ 等待服务端要求的长重试的上限（毫秒）；超过则立即失败。
  , temperature :: Maybe Double
  , samplingParams :: Maybe SamplingParams
  -- ^ 原样并入请求体的采样参数，覆盖 @Model@ 上同名的默认值。
  , maxTokens :: Maybe Int
  , transport :: Maybe Transport
  , cacheRetention :: Maybe CacheRetention
  -- ^ 提示词缓存的保留偏好。
  , sessionId :: Maybe Text
  -- ^ 供支持会话缓存的提供方使用的会话标识。
  , disableContinuation :: Maybe Bool
  -- ^ 不使用、也不改写服务端的续接状态（例如缓存预热这类重放）。
  , websocketConnectTimeoutMs :: Maybe Int
  , metadata :: Maybe JsonObject
  -- ^ 附在请求里的元数据，提供方各取所需。
  , toolChoice :: Maybe ToolChoice
  , reasoning :: Maybe ThinkingLevel
  -- ^ 请求的思考强度。@Nothing@ 表示不思考。
  , deferred :: Maybe DeferredRequest
  , thinkingBudgets :: Maybe ThinkingBudgets
  }

-- | 全部可选字段为 @Nothing@ 的选项。
defaultSimpleStreamOptions :: SimpleStreamOptions
defaultSimpleStreamOptions =
  SimpleStreamOptions
    { signal = Nothing
    , telemetry = Nothing
    , apiKey = Nothing
    , fetch = Nothing
    , env = Nothing
    , onPayload = Nothing
    , onResponse = Nothing
    , onProviderStreamEvent = Nothing
    , headers = Nothing
    , identity = Nothing
    , timeoutMs = Nothing
    , maxRetries = Nothing
    , maxRetryDelayMs = Nothing
    , temperature = Nothing
    , samplingParams = Nothing
    , maxTokens = Nothing
    , transport = Nothing
    , cacheRetention = Nothing
    , sessionId = Nothing
    , disableContinuation = Nothing
    , websocketConnectTimeoutMs = Nothing
    , metadata = Nothing
    , toolChoice = Nothing
    , reasoning = Nothing
    , deferred = Nothing
    , thinkingBudgets = Nothing
    }

-- | 回调字段只显示是否设置。
instance Show SimpleStreamOptions where
  show options =
    "SimpleStreamOptions {temperature = "
      ++ show options.temperature
      ++ ", maxTokens = "
      ++ show options.maxTokens
      ++ ", reasoning = "
      ++ show options.reasoning
      ++ ", sessionId = "
      ++ show options.sessionId
      ++ ", transport = "
      ++ show options.transport
      ++ ", thinkingBudgets = "
      ++ show options.thinkingBudgets
      ++ ", onPayload = "
      ++ maybe "Nothing" (const "Just <callback>") options.onPayload
      ++ ", onResponse = "
      ++ maybe "Nothing" (const "Just <callback>") options.onResponse
      ++ "}"
