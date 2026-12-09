{- | 模型可以调用的工具的声明：名称、描述与参数的 JSON Schema。

这是发给模型、写进对话记录的那一部分；可执行的 @AgentTool@ 在 luwu 核心库里定义。
-}
module Luwu.Ai.Tool (
  Tool (..),
  ToolReference (..),
  ConstrainedSampling (..),
  SamplingStrictness (..),
  GrammarFormat (..),
  declaration,
) where

import Data.Aeson (
  FromJSON (..),
  Object,
  ToJSON (..),
  Value (..),
  object,
  toEncoding,
  withObject,
  (.:),
  (.=),
 )
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import GHC.Generics (Generic)
import Luwu.Ai.Json (
  JsonValue,
  parseTagTable,
  recordParseJSON,
  recordToEncoding,
  recordToJSON,
  tagTable,
 )
import Prelude

-- | 模型可以调用的一个工具。@parameters@ 是其参数的 JSON Schema。
data Tool = Tool
  { name :: Text
  , description :: Text
  , parameters :: JsonValue
  , constrainedSampling :: Maybe ConstrainedSampling
  -- ^ 提供方一侧的受限采样配置。缺省时由提供方决定。
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Tool where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON Tool where
  parseJSON = recordParseJSON

-- | 按名字引用一个工具，用于声明"哪些工具不再可用"。
data ToolReference = ToolReference {name :: Text}
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON ToolReference where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON ToolReference where
  parseJSON = recordParseJSON

-- | 提供方一侧的受限采样。
data ConstrainedSampling
  = -- | JSON 约束采样，大致对应各接口的 @strict@。
    JsonSchemaSampling SamplingStrictness
  | -- | 按提供方各自的编码方式表达同一意图的语法变体。
    GrammarSampling [(GrammarFormat, Text)]
  | -- | 显式关闭。
    SamplingDisabled
  deriving stock (Eq, Show)

-- | JSON 约束采样的严格程度。
data SamplingStrictness = Prefer | Require
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 语法格式。
data GrammarFormat = OpenAILark | OpenAIRegex
  deriving stock (Eq, Ord, Show, Enum, Bounded)

samplingStrictnessTag :: SamplingStrictness -> Text
samplingStrictnessTag = \case
  Prefer -> "prefer"
  Require -> "require"

grammarFormatTag :: GrammarFormat -> Text
grammarFormatTag = \case
  OpenAILark -> "openai_lark"
  OpenAIRegex -> "openai_regex"

instance ToJSON ConstrainedSampling where
  toJSON SamplingDisabled = Bool False
  toJSON (JsonSchemaSampling strictness) =
    object ["type" .= ("json_schema" :: Text), "strict" .= samplingStrictnessTag strictness]
  toJSON (GrammarSampling variants) =
    object
      [ "type" .= ("grammar" :: Text)
      , "variants" .= object [fromText (grammarFormatTag format) .= text | (format, text) <- variants]
      ]
  toEncoding = toEncoding . toJSON

instance FromJSON ConstrainedSampling where
  parseJSON (Bool False) = pure SamplingDisabled
  parseJSON value = withObject "ConstrainedSampling" parseFields value
   where
    parseFields obj = do
      kind <- obj .: "type"
      case kind :: Text of
        "json_schema" -> do
          strictness <- obj .: "strict"
          JsonSchemaSampling
            <$> parseTagTable "SamplingStrictness" (tagTable samplingStrictnessTag) strictness
        "grammar" -> do
          variants <- obj .: "variants"
          GrammarSampling <$> mapM parseVariant (KeyMap.toList (variants :: Object))
        other -> fail ("未知的受限采样类型：" ++ show other)
    parseVariant (key, text) = do
      format <- parseTagTable "GrammarFormat" (tagTable grammarFormatTag) (String (toText key))
      parsed <- parseJSON text
      pure (format, parsed)

-- | 不带受限采样配置的工具声明。
declaration :: Text -> Text -> JsonValue -> Tool
declaration name description parameters =
  Tool{name, description, parameters, constrainedSampling = Nothing}
