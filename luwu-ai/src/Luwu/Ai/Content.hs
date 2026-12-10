{-# LANGUAGE RecordWildCards #-}

{- | 消息的内容块：文本、思考、图片与工具调用。

上游把内容写成按 @type@ 区分的联合类型，例如助手消息是
@(TextContent | ThinkingContent | ToolCall)[]@，工具结果是 @(TextContent | ImageContent)[]@。
这里用一个按角色索引的 GADT 表达同一约束：

> data Content (允许图片) (允许思考) (允许工具调用)

某个角色不允许的块，连构造都通不过类型检查：

> ImageBlock img :: AssistantContent   -- 编译错误：'True 与 'False 不匹配

而对 @AssistantContent@ 做模式匹配时，编译器知道 @ImageBlock@ 不可能出现，
不写那个分支也不算遗漏。
-}
module Luwu.Ai.Content (
  -- * 块类型
  TextContent (..),
  ThinkingContent (..),
  ImageContent (..),
  ToolCall (..),
  toolCall,

  -- * 按角色索引的内容块
  Content (..),
  AssistantContent,
  UserContent,
  ToolResultContent,
  SBool (..),
  KnownBool (..),
  parseContent,

  -- * 构造
  mkText,
  mkImage,
  mkThinking,
  mkToolCall,

  -- * 读取
  textBlocks,
  toolCalls,
  asToolCall,
  contentText,
) where

import Control.Monad ((>=>))
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu.Ai.Json (JsonObject, (.=?))
import Prelude

-- | 文本块。
data TextContent = TextContent
  { text :: !Text
  , textSignature :: Maybe Text
  -- ^ 提供方的消息元数据，例如 OpenAI Responses 的签名。
  }
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON TextContent where
  toJSON TextContent{text, textSignature} =
    object (["type" .= ("text" :: Text), "text" .= text] ++ "textSignature" .=? textSignature)

instance FromJSON TextContent where
  parseJSON = parseTagged "text" $ \obj ->
    TextContent <$> obj .: "text" <*> obj .:? "textSignature"

-- | 思考块（推理内容）。
data ThinkingContent = ThinkingContent
  { thinking :: !Text
  , thinkingSignature :: Maybe Text
  -- ^ 提供方私有的不透明签名或可回放的推理数据。
  , redacted :: Maybe Bool
  -- ^ @Just True@ 表示这段思考已被安全过滤涂黑，加密内容存于 @thinkingSignature@。
  }
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON ThinkingContent where
  toJSON ThinkingContent{thinking, thinkingSignature, redacted} =
    object
      ( ["type" .= ("thinking" :: Text), "thinking" .= thinking]
          ++ "thinkingSignature" .=? thinkingSignature
          ++ "redacted" .=? redacted
      )

instance FromJSON ThinkingContent where
  parseJSON = parseTagged "thinking" $ \obj ->
    ThinkingContent <$> obj .: "thinking" <*> obj .:? "thinkingSignature" <*> obj .:? "redacted"

-- | 图片块，base64 编码。
data ImageContent = ImageContent
  { imageData :: !Text
  , mimeType :: !Text
  }
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON ImageContent where
  toJSON ImageContent{imageData, mimeType} =
    object ["type" .= ("image" :: Text), "data" .= imageData, "mimeType" .= mimeType]

instance FromJSON ImageContent where
  parseJSON = parseTagged "image" $ \obj ->
    ImageContent <$> obj .: "data" <*> obj .: "mimeType"

-- | 助手发出的一次工具调用。
data ToolCall = ToolCall
  { toolCallId :: !Text
  , toolCallName :: !Text
  , toolCallArguments :: !JsonObject
  -- ^ 模型给出的完整参数文本不是合法 JSON 对象时为空对象，原因见 @argumentsError@。
  , thoughtSignature :: Maybe Text
  -- ^ Google 专用：复用思考上下文的不透明签名。
  , toolCallNamespace :: Maybe Text
  -- ^ OpenAI Responses 中动态加载或带命名空间的工具所在的命名空间。
  , argumentsError :: Maybe Text
  -- ^ 模型的完整参数文本不是合法 JSON 对象时的说明。
  }
  deriving stock (Eq, Ord, Show, Generic)

-- | 只有编号、名称与参数的工具调用，其余可选字段为空。
toolCall :: Text -> Text -> JsonObject -> ToolCall
toolCall toolCallId toolCallName toolCallArguments =
  ToolCall
    { toolCallId
    , toolCallName
    , toolCallArguments
    , thoughtSignature = Nothing
    , toolCallNamespace = Nothing
    , argumentsError = Nothing
    }

instance ToJSON ToolCall where
  toJSON ToolCall{..} =
    object
      ( [ "type" .= ("toolCall" :: Text)
        , "id" .= toolCallId
        , "name" .= toolCallName
        , "arguments" .= toolCallArguments
        ]
          ++ "thoughtSignature" .=? thoughtSignature
          ++ "namespace" .=? toolCallNamespace
          ++ "argumentsError" .=? argumentsError
      )

instance FromJSON ToolCall where
  parseJSON = parseTagged "toolCall" $ \obj ->
    ToolCall
      <$> obj .: "id"
      <*> obj .: "name"
      <*> obj .: "arguments"
      <*> obj .:? "thoughtSignature"
      <*> obj .:? "namespace"
      <*> obj .:? "argumentsError"

{- | 按角色索引的内容块。三个类型参数依次表示：是否允许图片块、是否允许思考块、是否允许工具调用块。
文本块对所有角色开放，所以它的构造器对三个参数都多态。
-}
data Content (image :: Bool) (thinking :: Bool) (toolCall :: Bool) where
  TextBlock :: TextContent -> Content i t c
  ImageBlock :: ImageContent -> Content 'True t c
  ThinkingBlock :: ThinkingContent -> Content i 'True c
  ToolCallBlock :: ToolCall -> Content i t 'True

-- | 助手消息的内容：文本、思考与工具调用。
type AssistantContent = Content 'False 'True 'True

-- | 用户消息的内容块：文本与图片。
type UserContent = Content 'True 'False 'False

-- | 工具结果的内容块：文本与图片。
type ToolResultContent = Content 'True 'False 'False

deriving stock instance Eq (Content i t c)
deriving stock instance Ord (Content i t c)
deriving stock instance Show (Content i t c)

instance ToJSON (Content i t c) where
  toJSON (TextBlock block) = toJSON block
  toJSON (ImageBlock block) = toJSON block
  toJSON (ThinkingBlock block) = toJSON block
  toJSON (ToolCallBlock block) = toJSON block
  toEncoding (TextBlock block) = toEncoding block
  toEncoding (ImageBlock block) = toEncoding block
  toEncoding (ThinkingBlock block) = toEncoding block
  toEncoding (ToolCallBlock block) = toEncoding block

-- | 布尔标记的单例：把类型层面的取值带到运行时，并在匹配时让类型跟着收窄。
data SBool (b :: Bool) where
  STrue :: SBool 'True
  SFalse :: SBool 'False

-- | 在类型层面已知取值的布尔标记。
class KnownBool (b :: Bool) where
  sbool :: proxy b -> SBool b

instance KnownBool 'True where
  sbool _ = STrue

instance KnownBool 'False where
  sbool _ = SFalse

{- | 从 JSON 解码某个角色的内容块。角色不允许的块类型在解码时报告为错误：
这是信任边界（会话文件、网络输入），所以要检查。
-}
parseContent :: forall i t c. (KnownBool i, KnownBool t, KnownBool c) => Value -> Parser (Content i t c)
parseContent value = do
  obj <- parseJSON value
  tag <- obj .: "type"
  let
    disallowed :: Parser a
    disallowed = fail ("该消息角色不允许的内容块类型：" ++ T.unpack tag)
  case tag of
    "text" -> TextBlock <$> parseJSON value
    "image" -> case sbool (Proxy @i) of
      STrue -> ImageBlock <$> parseJSON value
      SFalse -> disallowed
    "thinking" -> case sbool (Proxy @t) of
      STrue -> ThinkingBlock <$> parseJSON value
      SFalse -> disallowed
    "toolCall" -> case sbool (Proxy @c) of
      STrue -> ToolCallBlock <$> parseJSON value
      SFalse -> disallowed
    _ -> fail ("未知的内容块类型：" ++ T.unpack tag)

-- | 文本块，不带签名。
mkText :: Text -> Content i t c
mkText t = TextBlock (TextContent t Nothing)

-- | 图片块。
mkImage :: Text -> Text -> Content 'True t c
mkImage d m = ImageBlock (ImageContent d m)

-- | 思考块，不带签名。
mkThinking :: Text -> Content i 'True c
mkThinking t = ThinkingBlock (ThinkingContent t Nothing Nothing)

-- | 工具调用块。
mkToolCall :: ToolCall -> Content i t 'True
mkToolCall = ToolCallBlock

-- | 全部文本块。
textBlocks :: [Content i t c] -> [TextContent]
textBlocks blocks = [b | TextBlock b <- blocks]

-- | 全部工具调用块。
toolCalls :: [Content i t c] -> [ToolCall]
toolCalls blocks = [b | ToolCallBlock b <- blocks]

-- | 工具调用块里的调用；其他块返回 @Nothing@。
asToolCall :: Content i t c -> Maybe ToolCall
asToolCall (ToolCallBlock call) = Just call
asToolCall _ = Nothing

-- | 把文本块的文字用分隔符连起来，其他块忽略。对应上游的 @contentText@。
contentText :: Text -> [Content i t c] -> Text
contentText separator blocks = T.intercalate separator (map text (textBlocks blocks))

-- | 读取带 @type@ 标签的对象：标签相符才继续解析字段。
parseTagged :: Text -> (Object -> Parser a) -> Value -> Parser a
parseTagged tag parseFields =
  parseJSON >=> \obj -> do
    actual <- obj .: "type"
    if actual == tag
      then parseFields obj
      else fail ("期望 type 为 " ++ show tag ++ " 的内容块，实际是 " ++ show (actual :: Text))

-- | 助手内容的解码：只接受文本、思考与工具调用块。
instance FromJSON AssistantContent where
  parseJSON = parseContent

{- | 用户内容与工具结果内容的解码：只接受文本与图片块。
两个角色允许的块相同，所以是同一个类型，共用这一个实例。
-}
instance FromJSON UserContent where
  parseJSON = parseContent
