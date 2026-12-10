{- | 模型目录中的聊天模型条目：它使用哪个接口与提供方、单价、上下文窗口等。

本模块只保留 luwu（智能体循环）会读取或转发的字段。提供方私有的兼容性配置 @compat@
在这里是不透明的 JSON，由各接口适配器自行解释。
-}
module Luwu.Ai.Model (
  -- * 标识
  Api (..),
  ProviderId (..),

  -- * 思考强度
  ThinkingLevel (..),

  -- * 输入与缓存
  InputModality (..),
  CacheRetention (..),
  PromptCache (..),
  ThinkingLevelMap (..),

  -- * 费用
  ModelCost (..),
  ModelCostTier (..),

  -- * 输入限制
  ModelInputLimits (..),
  ImageInputLimits (..),
  ModelImageResize (..),

  -- * 模型
  Model (..),
) where

import Data.Aeson (
  FromJSON (..),
  FromJSONKey (..),
  Options (..),
  ToJSON (..),
  ToJSONKey (..),
  Value (..),
  genericParseJSON,
  genericToEncoding,
  genericToJSON,
  object,
  toEncoding,
  withObject,
  (.=),
 )
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (FromJSONKeyFunction (..), toJSONKeyText)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Luwu.Ai.Json (
  JsonObject,
  JsonValue,
  parseTagTable,
  recordOptions,
  recordParseJSON,
  recordToEncoding,
  recordToJSON,
  tagTable,
  tagToJSON,
 )
import Prelude

--------------------------------------------------------------------------------
-- 标识
--------------------------------------------------------------------------------

{- | 模型使用的接口，例如 @"openai-responses"@、@"anthropic-messages"@。
未知接口用原样的字符串表示，对应上游的 @KnownApi | (string & {})@。
-}
newtype Api = Api {apiName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | 提供方的标识，例如 @"openai"@、@"anthropic"@。未知提供方用原样的字符串表示。
newtype ProviderId = ProviderId {providerName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

--------------------------------------------------------------------------------
-- 思考强度
--------------------------------------------------------------------------------

{- | 思考强度。@XHigh@ 与 @Max@ 只有部分模型系列支持，
请用模型目录中的 @thinkingLevelMap@ 判断某个模型是否支持。
-}
data ThinkingLevel = Off | Minimal | Low | Medium | High | XHigh | Max
  deriving stock (Eq, Ord, Show, Enum, Bounded)

thinkingLevelTag :: ThinkingLevel -> Text
thinkingLevelTag = \case
  Off -> "off"
  Minimal -> "minimal"
  Low -> "low"
  Medium -> "medium"
  High -> "high"
  XHigh -> "xhigh"
  Max -> "max"

instance ToJSON ThinkingLevel where
  toJSON = tagToJSON thinkingLevelTag
  toEncoding = toEncoding . thinkingLevelTag

instance FromJSON ThinkingLevel where
  parseJSON = parseTagTable "ThinkingLevel" (tagTable thinkingLevelTag)

-- | 作 JSON 对象的键时，标签与作值时相同。
instance ToJSONKey ThinkingLevel where
  toJSONKey = toJSONKeyText thinkingLevelTag

instance FromJSONKey ThinkingLevel where
  fromJSONKey = FromJSONKeyTextParser (parseTagTable "ThinkingLevel" (tagTable thinkingLevelTag) . String)

--------------------------------------------------------------------------------
-- 输入与缓存
--------------------------------------------------------------------------------

-- | 模型接受的输入形式。
data InputModality = Text | Image
  deriving stock (Eq, Ord, Show, Enum, Bounded)

inputModalityTag :: InputModality -> Text
inputModalityTag Text = "text"
inputModalityTag Image = "image"

instance ToJSON InputModality where
  toJSON = tagToJSON inputModalityTag
  toEncoding = toEncoding . inputModalityTag

instance FromJSON InputModality where
  parseJSON = parseTagTable "InputModality" (tagTable inputModalityTag)

-- | 提示词缓存的保留时长偏好。
data CacheRetention = NoCache | ShortCache | LongCache
  deriving stock (Eq, Ord, Show, Enum, Bounded)

cacheRetentionTag :: CacheRetention -> Text
cacheRetentionTag = \case
  NoCache -> "none"
  ShortCache -> "short"
  LongCache -> "long"

instance ToJSON CacheRetention where
  toJSON = tagToJSON cacheRetentionTag
  toEncoding = toEncoding . cacheRetentionTag

instance FromJSON CacheRetention where
  parseJSON = parseTagTable "CacheRetention" (tagTable cacheRetentionTag)

-- | 各保留档次的提示词缓存寿命（秒）。提供方的缓存行为未知时没有。
data PromptCache = PromptCache
  { short :: Maybe Double
  , long :: Maybe Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PromptCache where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON PromptCache where
  parseJSON = recordParseJSON

{- | 提供方为每个思考强度实际发送的值。@Just (Just v)@ 发送 @v@；@Just Nothing@ 隐藏该强度；
某个强度没有条目时，@Off@ 到 @High@ 用提供方的默认值，@XHigh@ 与 @Max@ 只在被转成字符串时才提供。
-}
newtype ThinkingLevelMap = ThinkingLevelMap (Map ThinkingLevel (Maybe Text))
  deriving stock (Eq, Show)

instance ToJSON ThinkingLevelMap where
  toJSON (ThinkingLevelMap entries) =
    object [fromText (thinkingLevelTag level) .= value | (level, value) <- Map.toList entries]
  toEncoding = toEncoding . toJSON

instance FromJSON ThinkingLevelMap where
  parseJSON = withObject "ThinkingLevelMap" $ \obj ->
    ThinkingLevelMap . Map.fromList <$> mapM parseEntry (KeyMap.toList obj)
   where
    parseEntry (key, value) = do
      level <- parseTagTable "ThinkingLevel" (tagTable thinkingLevelTag) (String (toText key))
      parsed <- parseJSON value
      pure (level, parsed)

--------------------------------------------------------------------------------
-- 费用
--------------------------------------------------------------------------------

-- | 模型单价，美元每百万词元。
data ModelCost = ModelCost
  { input :: Double
  , output :: Double
  , cacheRead :: Double
  , cacheWrite :: Double
  , imageOutput :: Maybe Double
  -- ^ 图像输出词元的单价。缺省表示图像词元按 @output@ 计价。
  , tiers :: Maybe [ModelCostTier]
  -- ^ 按请求计费的分档：满足条件的最高输入门槛适用于整个请求。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ModelCost where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ModelCost where
  parseJSON = recordParseJSON

-- | 一档单价：请求的输入词元超过 @inputTokensAbove@ 时使用。
data ModelCostTier = ModelCostTier
  { inputTokensAbove :: Double
  , input :: Double
  , output :: Double
  , cacheRead :: Double
  , cacheWrite :: Double
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ModelCostTier where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ModelCostTier where
  parseJSON = recordParseJSON

--------------------------------------------------------------------------------
-- 输入限制
--------------------------------------------------------------------------------

-- | 提供方的输入限制与缓存安全的预处理信息。
data ModelInputLimits = ModelInputLimits
  { maxRequestBytes :: Maybe Int
  -- ^ 序列化后的提供方请求的最大字节数。
  , images :: Maybe ImageInputLimits
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ModelInputLimits where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ModelInputLimits where
  parseJSON = recordParseJSON

-- | 每条消息与每个请求可接受的图片数量，以及新图片进入对话记录前的缩放配置。
data ImageInputLimits = ImageInputLimits
  { resize :: Maybe ModelImageResize
  , maxPerMessage :: Maybe Int
  , maxPerRequest :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ImageInputLimits where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ImageInputLimits where
  parseJSON = recordParseJSON

-- | 图片的缩放配置。
data ModelImageResize = ModelImageResize
  { maxWidth :: Maybe Int
  , maxHeight :: Maybe Int
  , maxBytes :: Maybe Int
  -- ^ base64 编码后的最大载荷字节数。
  , jpegQuality :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ModelImageResize where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ModelImageResize where
  parseJSON = recordParseJSON

--------------------------------------------------------------------------------
-- 模型
--------------------------------------------------------------------------------

-- | 聊天模型：可供 @stream@ 等函数使用的目录条目。
data Model = Model
  { modelId :: Text
  -- ^ JSON 键为 @id@。
  , modelName :: Text
  -- ^ JSON 键为 @name@。
  , api :: Api
  , provider :: ProviderId
  , baseUrl :: Text
  , input :: [InputModality]
  , inputLimits :: Maybe ModelInputLimits
  , cost :: ModelCost
  , headers :: Maybe (KeyMap Text)
  -- ^ 请求该模型时附带的额外请求头。
  , rank :: Maybe Int
  -- ^ 模型列表与模糊查找中的排序位置，越小越靠前；缺省为 0。
  , label :: Maybe Text
  -- ^ 模型列表里显示在模型旁边的简短说明，例如 @"preset"@。
  , reasoning :: Bool
  -- ^ 是否支持思考。
  , thinkingLevelMap :: Maybe ThinkingLevelMap
  -- ^ 思考强度与提供方私有取值的对应关系。
  , promptCache :: Maybe PromptCache
  -- ^ 各保留档次的提示词缓存寿命；提供方的缓存行为未知时没有。
  , contextWindow :: Int
  , maxTokens :: Int
  , samplingParams :: Maybe JsonObject
  -- ^ 默认采样参数；请求级的键覆盖这里。
  , samplingParamsByThinkingLevel :: Maybe (Map ThinkingLevel JsonObject)
  -- ^ 按生效的思考强度选择的采样参数覆盖。
  , compat :: Maybe JsonValue
  -- ^ 接口私有的兼容性覆盖。luwu 不解读它，由接口适配器解释。
  }
  deriving stock (Eq, Show, Generic)

modelOptions :: Options
modelOptions =
  recordOptions
    { fieldLabelModifier = \field -> case field of
        "modelId" -> "id"
        "modelName" -> "name"
        _ -> field
    }

instance ToJSON Model where
  toJSON = genericToJSON modelOptions
  toEncoding = genericToEncoding modelOptions

instance FromJSON Model where
  parseJSON = genericParseJSON modelOptions
