{- | 契约层共用的 JSON 记法：类型别名、通用的派生辅助与小型构造工具。

上游（pi-ai）用 TypeScript 的 JsonValue / JsonObject；这里直接采用 aeson 的 Value，
只给出与上游文档一致的别名。各类型的 JSON 实例约定：

  * 单构造器记录：字段名即 JSON 键，@Nothing@ 字段省略不写（上游对象里
    @undefined@ 的字段同样不会被序列化）；
  * 枚举：构造器名的小驼峰形式作为标签，例如 @ToolUse@ 记作 @"toolUse"@。
-}
module Luwu.Ai.Json (
  -- * 别名
  JsonValue,
  JsonObject,
  Key,
  Object,
  Value (..),

  -- * 记录
  recordToJSON,
  recordToEncoding,
  recordParseJSON,
  recordOptions,

  -- * 枚举
  enumToJSON,
  enumToEncoding,
  enumParseJSON,
  tagToJSON,
  parseTagTable,
  tagTable,

  -- * 小型构造辅助
  emptyObject,
  objectFromList,
  objectLookup,
  (.=?),
) where

import Data.Aeson (
  GFromJSON,
  GToJSON',
  Key,
  Object,
  Options (..),
  ToJSON (..),
  Value (..),
  Zero,
  defaultOptions,
  genericParseJSON,
  genericToEncoding,
  genericToJSON,
  withText,
  (.=),
 )
import Data.Aeson.Encoding (Encoding)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser)
import Data.Char (toLower)
import Data.Text (Text)
import GHC.Generics (Generic, Rep)
import Prelude

-- | 任意 JSON 值。
type JsonValue = Value

{- | JSON 对象。注意 aeson 的 KeyMap 不保持插入顺序（缺省实现按字典序排列），
顺序有意义的数据（例如提示词小节）要用别的类型保存顺序。
-}
type JsonObject = Object

-- | 单构造器记录的通用选项。
recordOptions :: Options
recordOptions = defaultOptions{omitNothingFields = True}

-- | 记录的 @toJSON@：@recordOptions@ 的泛型实现。
recordToJSON :: (Generic a, GToJSON' Value Zero (Rep a)) => a -> Value
recordToJSON = genericToJSON recordOptions

-- | 记录的 @toEncoding@。
recordToEncoding :: (Generic a, GToJSON' Encoding Zero (Rep a)) => a -> Encoding
recordToEncoding = genericToEncoding recordOptions

-- | 记录的 @parseJSON@。未知的字段被忽略；缺少必需字段时报错。
recordParseJSON :: (Generic a, GFromJSON Zero (Rep a)) => Value -> Parser a
recordParseJSON = genericParseJSON recordOptions

-- | 枚举的通用选项：构造器名的小驼峰形式作为标签。
enumOptions :: Options
enumOptions = defaultOptions{constructorTagModifier = lowerFirst}

-- | 枚举的 @toJSON@。
enumToJSON :: (Generic a, GToJSON' Value Zero (Rep a)) => a -> Value
enumToJSON = genericToJSON enumOptions

-- | 枚举的 @toEncoding@。
enumToEncoding :: (Generic a, GToJSON' Encoding Zero (Rep a)) => a -> Encoding
enumToEncoding = genericToEncoding enumOptions

-- | 枚举的 @parseJSON@。
enumParseJSON :: (Generic a, GFromJSON Zero (Rep a)) => Value -> Parser a
enumParseJSON = genericParseJSON enumOptions

-- | 首字母改为小写，其余不变。
lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (c : cs) = toLower c : cs

-- | 空对象。
emptyObject :: JsonObject
emptyObject = KeyMap.empty

-- | 由键值对构造对象。
objectFromList :: [(Key, Value)] -> JsonObject
objectFromList = KeyMap.fromList

-- | 查键。
objectLookup :: Key -> JsonObject -> Maybe Value
objectLookup = KeyMap.lookup

{- | 可选字段：值为 @Nothing@ 时得到空列表。用于手写的 JSON 实例，例如
@object ([k1 .= v1, k2 .= v2] ++ "opt" .=? opt)@。
-}
(.=?) :: (ToJSON a) => Key -> Maybe a -> [Pair]
_ .=? Nothing = []
k .=? Just v = [k .= v]

infix 7 .=?

-- | 用给定的标签文本编码枚举值，供标签不是简单小驼峰的枚举使用。
tagToJSON :: (a -> Text) -> a -> Value
tagToJSON tag = String . tag

-- | 用标签表解码枚举值；表中没有的标签报错。
parseTagTable :: String -> [(Text, a)] -> Value -> Parser a
parseTagTable name table = withText name $ \tag ->
  maybe (fail ("未知的 " ++ name ++ "：" ++ show tag)) pure (lookup tag table)

-- | 由标签函数生成全部取值的标签表，供 @parseTagTable@ 使用。
tagTable :: forall a. (Bounded a, Enum a) => (a -> Text) -> [(Text, a)]
tagTable tag = [(tag value, value) | value <- [minBound .. maxBound]]
