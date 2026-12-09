{- | 请求如何向提供方表明调用者的身份：@User-Agent@ 与提供方的归属标头。

身份是可以持久化的普通数据。缺省情况（字段为 @Nothing@）由接口适配器决定：
详细的 @User-Agent@、不带归属标头。
-}
module Luwu.Ai.Identity (
  -- * 身份
  ClientIdentity (..),
  UserAgentMode (..),
  Attribution (..),
  ClientAttribution (..),
  piAttribution,
  mergeClientIdentity,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, toEncoding, withObject, (.:), (.=))
import Data.Text (Text)
import GHC.Generics (Generic)
import Luwu.Ai.Json (recordParseJSON, recordToEncoding, recordToJSON)
import Prelude

-- | 请求标识自己的方式。每个字段可选；缺省的字段用接口适配器的默认值。
data ClientIdentity = ClientIdentity
  { userAgent :: Maybe UserAgentMode
  -- ^ 缺省为 @Just Detailed@ 所对应的详细模式。
  , attribution :: Maybe Attribution
  {- ^ 提供方的归属标头。@Just NoAttribution@ 关闭归属标头，
  也会盖掉其他来源合并进来的归属设置。
  -}
  , version :: Maybe Text
  -- ^ 详细 @User-Agent@ 中的版本号。缺省为接口适配器自己的版本。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ClientIdentity where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ClientIdentity where
  parseJSON = recordParseJSON

-- | @User-Agent@ 的模式。
data UserAgentMode
  = -- | @pi/<版本> (<平台>; <运行时>/<运行时版本>; <架构>)@。
    Detailed
  | -- | @pi@。
    Short
  | -- | 给定的值。
    Custom Text
  deriving stock (Eq, Show)

instance ToJSON UserAgentMode where
  toJSON Detailed = String "detailed"
  toJSON Short = String "short"
  toJSON (Custom value) = object ["custom" .= value]
  toEncoding = toEncoding . toJSON

instance FromJSON UserAgentMode where
  parseJSON (String "detailed") = pure Detailed
  parseJSON (String "short") = pure Short
  parseJSON other = withObject "UserAgentMode" (.: "custom") other

{- | 归属标头的开关与内容。上游写作 @ClientAttribution | null@：
缺省（外层为 @Nothing@）沿用其他来源；@Just NoAttribution@ 明确关闭。
-}
data Attribution = NoAttribution | Attribution ClientAttribution
  deriving stock (Eq, Show)

instance ToJSON Attribution where
  toJSON NoAttribution = Null
  toJSON (Attribution value) = toJSON value
  toEncoding = toEncoding . toJSON

instance FromJSON Attribution where
  parseJSON Null = pure NoAttribution
  parseJSON value = Attribution <$> parseJSON value

-- | 请求归属于哪个应用。各接口适配器把这些字段映射为各自的标头。
data ClientAttribution = ClientAttribution
  { name :: Text
  -- ^ 应用名：OpenRouter 的应用标题，NVIDIA 的调用来源（首字母大写），OpenCode 的客户端名。
  , url :: Text
  -- ^ 应用地址：OpenRouter 的 @HTTP-Referer@。
  , categories :: Maybe [Text]
  -- ^ 应用类别，例如 @["cli-agent"]@：OpenRouter 的 @X-OpenRouter-Categories@。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ClientAttribution where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ClientAttribution where
  parseJSON = recordParseJSON

-- | pi 自身的归属。智能体循环默认使用它。
piAttribution :: ClientAttribution
piAttribution = ClientAttribution{name = "pi", url = "https://pi.dev", categories = Just ["cli-agent"]}

-- | 逐字段合并身份：靠后的来源优先，未设置的字段被跳过。全部未设置时返回 @Nothing@。
mergeClientIdentity :: [Maybe ClientIdentity] -> Maybe ClientIdentity
mergeClientIdentity sources
  | null defineds = Nothing
  | otherwise =
      Just
        ClientIdentity
          { userAgent = lastDefined userAgent
          , attribution = lastDefined attribution
          , version = lastDefined version
          }
 where
  defineds = [source | Just source <- sources]
  lastDefined :: forall a. (ClientIdentity -> Maybe a) -> Maybe a
  lastDefined pick = case reverse [value | source <- defineds, Just value <- [pick source]] of
    (value : _) -> Just value
    [] -> Nothing
