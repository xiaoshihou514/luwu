module Luwu.Baize.Internal.Options (
  toLuwuModel,
  toBaizeOptions,
) where

import Baize.Abort (AbortSignal)
import Baize.Codec.Model (compatForToJSON)
import Baize.Identity qualified as BaizeIdentity
import Baize.ModelSchema qualified as BaizeModel
import Baize.Options qualified as Baize
import Baize.Types qualified as BaizeTypes
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Luwu.Ai.Identity qualified as LuwuIdentity
import Luwu.Ai.Model qualified as LuwuModel
import Luwu.Ai.Options qualified as Luwu

{- | 把白泽目录条目投影成可供陆吾设置的模型。这不是可逆转换：实际请求使用目录里的
带类型索引的白泽模型；不以陆吾模型的字段重建或覆盖它。
-}
toLuwuModel :: BaizeTypes.SomeModel -> LuwuModel.Model
toLuwuModel (BaizeTypes.SomeModel model) =
  LuwuModel.Model
    { LuwuModel.modelId = fields.mfId
    , LuwuModel.modelName = fields.mfName
    , LuwuModel.api = LuwuModel.Api (BaizeTypes.modelApiText model)
    , LuwuModel.provider = LuwuModel.ProviderId fields.mfProvider
    , LuwuModel.baseUrl = fields.mfBaseUrl
    , LuwuModel.input = map toLuwuModality fields.mfInput
    , LuwuModel.inputLimits = toLuwuInputLimits <$> fields.mfInputLimits
    , LuwuModel.cost = toLuwuCost fields.mfCost
    , LuwuModel.headers = case fields.mfHeaders of
        [] -> Nothing
        headers -> Just (entriesToKeyMap headers)
    , LuwuModel.rank = fields.mfRank
    , LuwuModel.label = fields.mfLabel
    , LuwuModel.reasoning = fields.mfReasoning
    , LuwuModel.thinkingLevelMap = LuwuModel.ThinkingLevelMap . Map.mapKeys toLuwuThinkingLevel <$> fields.mfThinkingLevelMap
    , LuwuModel.promptCache = toLuwuPromptCache <$> fields.mfPromptCache
    , LuwuModel.contextWindow = fields.mfContextWindow
    , LuwuModel.maxTokens = fields.mfMaxTokens
    , LuwuModel.samplingParams = fields.mfSamplingParams
    , LuwuModel.samplingParamsByThinkingLevel = Map.mapKeys toLuwuThinkingLevel <$> fields.mfSamplingParamsByThinkingLevel
    , LuwuModel.compat = compatForToJSON (BaizeTypes.modelApiTag model) <$> BaizeTypes.modelCompat model
    }
 where
  fields = BaizeTypes.modelFields model

toLuwuModality :: BaizeModel.Modality -> LuwuModel.InputModality
toLuwuModality = \case
  BaizeModel.TextModality -> LuwuModel.Text
  BaizeModel.ImageModality -> LuwuModel.Image

toLuwuThinkingLevel :: BaizeModel.ModelThinkingLevel -> LuwuModel.ThinkingLevel
toLuwuThinkingLevel = \case
  BaizeModel.MTLOff -> LuwuModel.Off
  BaizeModel.MTLLevel level -> case level of
    BaizeModel.TLMinimal -> LuwuModel.Minimal
    BaizeModel.TLLow -> LuwuModel.Low
    BaizeModel.TLMedium -> LuwuModel.Medium
    BaizeModel.TLHigh -> LuwuModel.High
    BaizeModel.TLXhigh -> LuwuModel.XHigh
    BaizeModel.TLMax -> LuwuModel.Max

toLuwuCost :: BaizeModel.ModelCost -> LuwuModel.ModelCost
toLuwuCost cost =
  LuwuModel.ModelCost
    { LuwuModel.input = cost.mcInput
    , LuwuModel.output = cost.mcOutput
    , LuwuModel.cacheRead = cost.mcCacheRead
    , LuwuModel.cacheWrite = cost.mcCacheWrite
    , LuwuModel.imageOutput = cost.mcImageOutput
    , LuwuModel.tiers = fmap (map toLuwuTier) cost.mcTiers
    }

-- 陆吾的价格档没有图像输出单价或嵌套价格档。
toLuwuTier :: BaizeModel.ModelCostTier -> LuwuModel.ModelCostTier
toLuwuTier tier =
  LuwuModel.ModelCostTier
    { LuwuModel.inputTokensAbove = tier.tierInputTokensAbove
    , LuwuModel.input = cost.mcInput
    , LuwuModel.output = cost.mcOutput
    , LuwuModel.cacheRead = cost.mcCacheRead
    , LuwuModel.cacheWrite = cost.mcCacheWrite
    }
 where
  cost = tier.tierCost

toLuwuPromptCache :: BaizeModel.ModelPromptCache -> LuwuModel.PromptCache
toLuwuPromptCache cache =
  LuwuModel.PromptCache{LuwuModel.short = cache.pcShort, LuwuModel.long = cache.pcLong}

toLuwuInputLimits :: BaizeModel.ModelInputLimits -> LuwuModel.ModelInputLimits
toLuwuInputLimits limits =
  LuwuModel.ModelInputLimits
    { LuwuModel.maxRequestBytes = limits.maxRequestBytes
    , LuwuModel.images = toLuwuImageLimits <$> limits.imageLimits
    }

toLuwuImageLimits :: BaizeModel.ModelImageInputLimits -> LuwuModel.ImageInputLimits
toLuwuImageLimits limits =
  LuwuModel.ImageInputLimits
    { LuwuModel.resize = toLuwuImageResize <$> limits.imageResize
    , LuwuModel.maxPerMessage = limits.imageMaxPerMessage
    , LuwuModel.maxPerRequest = limits.imageMaxPerRequest
    }

toLuwuImageResize :: BaizeModel.ModelImageResizeOptions -> LuwuModel.ModelImageResize
toLuwuImageResize resize =
  LuwuModel.ModelImageResize
    { LuwuModel.maxWidth = resize.resizeMaxWidth
    , LuwuModel.maxHeight = resize.resizeMaxHeight
    , LuwuModel.maxBytes = resize.resizeMaxBytes
    , LuwuModel.jpegQuality = resize.resizeJpegQuality
    }

{- | 转换陆吾的流式选项。取消信号由调用方连接后传入；三个回调都看到调用方原来的
陆吾模型，而不是白泽在执行请求时交给回调的模型。回调触发时机及覆盖范围由白泽提供方决定。
-}
toBaizeOptions :: LuwuModel.Model -> Maybe AbortSignal -> Luwu.SimpleStreamOptions -> Either Text Baize.SimpleStreamOptions
toBaizeOptions model signal options
  | isJust options.telemetry = Left "不支持 telemetry：陆吾的 JSON 遥测跨度不能作为白泽的父跨度"
  -- 陆吾响应没有关闭动作，不能保证中途停止读取时释放连接。
  | isJust options.fetch = Left "不支持 fetch：陆吾的 HTTP 响应没有可主动释放连接的关闭动作"
  | otherwise =
      Right
        Baize.StreamOptions
          { Baize.streamBase = base
          , Baize.streamOnProviderStreamEvent = withLuwuModel <$> options.onProviderStreamEvent
          , Baize.streamTemperature = options.temperature
          , Baize.streamSamplingParams = options.samplingParams
          , Baize.streamMaxTokens = options.maxTokens
          , Baize.streamTransport = toBaizeTransport <$> options.transport
          , Baize.streamCacheRetention = toBaizeCacheRetention <$> options.cacheRetention
          , Baize.streamSessionId = options.sessionId
          , Baize.streamDisableContinuation = options.disableContinuation
          , Baize.streamWebsocketConnectTimeoutMs = options.websocketConnectTimeoutMs
          , Baize.streamMetadata = options.metadata
          , Baize.streamExtra =
              Baize.SimpleExtra
                { Baize.seToolChoice = toBaizeToolChoice <$> options.toolChoice
                , Baize.seReasoning = options.reasoning >>= toBaizeThinkingLevel
                , Baize.seDeferred = toBaizeDeferred <$> options.deferred
                , Baize.seThinkingBudgets = toBaizeThinkingBudgets <$> options.thinkingBudgets
                }
          }
 where
  base =
    Baize.ProviderRequestOptions
      { Baize.prSignal = signal
      , Baize.prTelemetry = Nothing
      , Baize.prApiKey = options.apiKey
      , Baize.prFetch = Nothing
      , Baize.prEnv = Map.fromList . keyMapToEntries <$> options.env
      , Baize.prOnPayload = withLuwuModel <$> options.onPayload
      , Baize.prOnResponse = (\callback -> withLuwuModel (callback . toLuwuResponse)) <$> options.onResponse
      , Baize.prHeaders = toBaizeHeaders <$> options.headers
      , Baize.prIdentity = toBaizeIdentity <$> options.identity
      , Baize.prTimeoutMs = options.timeoutMs
      , Baize.prMaxRetries = options.maxRetries
      , Baize.prMaxRetryDelayMs = options.maxRetryDelayMs
      }

  withLuwuModel :: (a -> LuwuModel.Model -> b) -> a -> BaizeTypes.AnyModel -> b
  withLuwuModel callback value _ = callback value model

-- 模型与响应的精确重名标头只能保留最后一项；陆吾的键映射也不能保留标头次序。
entriesToKeyMap :: [(Text, a)] -> KeyMap.KeyMap a
entriesToKeyMap = KeyMap.fromList . map (\(name, value) -> (Key.fromText name, value))

keyMapToEntries :: KeyMap.KeyMap a -> [(Text, a)]
keyMapToEntries = map (\(name, value) -> (Key.toText name, value)) . KeyMap.toList

toLuwuResponse :: BaizeTypes.ProviderResponse -> Luwu.ProviderResponse
toLuwuResponse response =
  Luwu.ProviderResponse
    { Luwu.status = response.responseStatus
    , Luwu.headers = entriesToKeyMap response.responseHeaders
    }

toBaizeHeaders :: Luwu.ProviderHeaders -> Baize.ProviderHeaders
toBaizeHeaders (Luwu.ProviderHeaders headers) = Baize.ProviderHeaders (keyMapToEntries headers)

toBaizeIdentity :: LuwuIdentity.ClientIdentity -> BaizeIdentity.ClientIdentity
toBaizeIdentity identity =
  BaizeIdentity.ClientIdentity
    { BaizeIdentity.identityUserAgent = toBaizeUserAgent <$> identity.userAgent
    , BaizeIdentity.identityAttribution = case identity.attribution of
        Nothing -> BaizeIdentity.AttributionUnset
        Just LuwuIdentity.NoAttribution -> BaizeIdentity.AttributionOff
        Just (LuwuIdentity.Attribution attribution) ->
          BaizeIdentity.AttributionOf
            BaizeIdentity.ClientAttribution
              { BaizeIdentity.attributionName = attribution.name
              , BaizeIdentity.attributionUrl = attribution.url
              , BaizeIdentity.attributionCategories = attribution.categories
              }
    , BaizeIdentity.identityVersion = identity.version
    }

toBaizeUserAgent :: LuwuIdentity.UserAgentMode -> BaizeIdentity.UserAgentMode
toBaizeUserAgent = \case
  LuwuIdentity.Detailed -> BaizeIdentity.UADetailed
  LuwuIdentity.Short -> BaizeIdentity.UAShort
  LuwuIdentity.Custom value -> BaizeIdentity.UACustom value

toBaizeTransport :: Luwu.Transport -> Baize.Transport
toBaizeTransport = \case
  Luwu.Sse -> Baize.TransportSse
  Luwu.WebSocket -> Baize.TransportWebsocket
  Luwu.WebSocketCached -> Baize.TransportWebsocketCached
  Luwu.Auto -> Baize.TransportAuto

toBaizeCacheRetention :: LuwuModel.CacheRetention -> BaizeModel.CacheRetention
toBaizeCacheRetention = \case
  LuwuModel.NoCache -> BaizeModel.CacheNone
  LuwuModel.ShortCache -> BaizeModel.CacheShort
  LuwuModel.LongCache -> BaizeModel.CacheLong

toBaizeToolChoice :: Luwu.ToolChoice -> Baize.ToolChoice
toBaizeToolChoice = \case
  Luwu.ChooseAutomatically -> Baize.ToolChoiceAuto
  Luwu.ChooseNoTool -> Baize.ToolChoiceNone

toBaizeThinkingLevel :: LuwuModel.ThinkingLevel -> Maybe BaizeModel.ThinkingLevel
toBaizeThinkingLevel = \case
  -- 白泽用缺省值表示关闭，不将关闭视为请求的思考强度。
  LuwuModel.Off -> Nothing
  LuwuModel.Minimal -> Just BaizeModel.TLMinimal
  LuwuModel.Low -> Just BaizeModel.TLLow
  LuwuModel.Medium -> Just BaizeModel.TLMedium
  LuwuModel.High -> Just BaizeModel.TLHigh
  LuwuModel.XHigh -> Just BaizeModel.TLXhigh
  LuwuModel.Max -> Just BaizeModel.TLMax

toBaizeDeferred :: Luwu.DeferredRequest -> Baize.DeferredRequest
toBaizeDeferred request = Baize.DeferredRequest (toBaizeWindow <$> request.window)

toBaizeWindow :: Luwu.DeferredWindow -> Baize.DeferredWindow
toBaizeWindow = \case
  Luwu.Minutes15 -> Baize.Window15m
  Luwu.Hour1 -> Baize.Window1h
  Luwu.Hours24 -> Baize.Window24h

toBaizeThinkingBudgets :: Luwu.ThinkingBudgets -> Baize.ThinkingBudgets
toBaizeThinkingBudgets budgets =
  Baize.ThinkingBudgets
    { Baize.budgetMinimal = budgets.minimal
    , Baize.budgetLow = budgets.low
    , Baize.budgetMedium = budgets.medium
    , Baize.budgetHigh = budgets.high
    }
