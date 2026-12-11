{- | JSON Schema 构造器：返回普通 JSON Schema 对象的短函数。

上游（pi-schema 的 builders.ts）的构造器同时携带所接受值的静态类型，这里只保留“返回普通 JSON
Schema”的一半：产出的对象与上游构造器产出的完全相同，可以像任何 Schema 一样交给校验器编译。

每个构造器接受一个选项记录，字段全是 'Maybe'，'Nothing' 的字段不出现在 JSON 里；各个 @defaultXxx@
即全部缺省的选项。注解集中放在 'Annotations' 里：只接受注解的构造器直接以它为选项，其余的记录用
一个字段带上它。注解字段不直接铺进各个记录，因为 GHC 对同名字段的记录更新按类型消歧的做法
（-Wambiguous-fields）将被取消，那样写 @r{title = …}@ 会在 -Wall 下报警。
-}
module Luwu.Schema.Builders (
  -- * 注解
  Annotations (..),
  defaultAnnotations,
  withDescription,

  -- * 选项记录
  StrOptions (..),
  defaultStrOptions,
  NumberOptions (..),
  defaultNumberOptions,
  ArrOptions (..),
  defaultArrOptions,
  ObjectOptions (..),
  defaultObjectOptions,

  -- * 构造器
  str,
  strDesc,
  num,
  int,
  bool,
  nul,
  unknown,
  lit,
  enumOf,
  oneOf,
  union,
  nullable,
  arr,
  tuple,
  mapOf,
  recursive,

  -- * 对象的属性
  Property (..),
  opt,
  obj,
  propertySchema,
) where

import Data.Aeson (Key, ToJSON (..), Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.Scientific (Scientific)
import Data.Text (Text)
import GHC.Generics (Generic)
import Prelude

{- | 每个构造器都接受的注解：它们描述 Schema，从不改变 Schema 接受什么。
只接受注解的构造器（'bool'、'nul'、'unknown'、'lit'、'oneOf'、'union'、'nullable'、'tuple'、'mapOf'）
直接以它为选项。
-}
data Annotations = Annotations
  { title :: Maybe Text
  -- ^ 标题。
  , description :: Maybe Text
  -- ^ 说明。
  , examples :: Maybe [Value]
  -- ^ 示例值。
  , deprecated :: Maybe Bool
  -- ^ 是否已弃用。
  , defaultValue :: Maybe Value
  {- ^ 默认值，给工具与表单看的注解，校验从不插入它。上游字段名为 @default@，
  与 Haskell 关键字冲突而改名，JSON 里仍是 @"default"@。
  -}
  }
  deriving (Eq, Show, Generic)

-- | 全部缺省的注解。
defaultAnnotations :: Annotations
defaultAnnotations =
  Annotations
    { title = Nothing
    , description = Nothing
    , examples = Nothing
    , deprecated = Nothing
    , defaultValue = Nothing
    }

-- | 添加或替换说明，不改校验条件。布尔模式转换为接受同样输入的对象模式；其他非模式值原样保留，仍由校验器报错。
withDescription :: Text -> Value -> Value
withDescription text = \case
  Object fields -> Object (KeyMap.insert "description" (String text) fields)
  Bool True -> object ["description" .= text]
  Bool False -> object ["description" .= text, "not" .= object []]
  invalid -> invalid

-- | 注解对应的键值对，'Nothing' 的不出现。
annotationPairs :: Annotations -> [Pair]
annotationPairs o =
  concat
    [ "title" .=? o.title
    , "description" .=? o.description
    , "examples" .=? o.examples
    , "deprecated" .=? o.deprecated
    , "default" .=? o.defaultValue
    ]

-- | 字符串的选项：注解、长度界限（按码点计）、模式与格式。
data StrOptions = StrOptions
  { strAnnotations :: Annotations
  -- ^ 注解。
  , minLength :: Maybe Int
  -- ^ 最短长度。
  , maxLength :: Maybe Int
  -- ^ 最长长度。
  , pattern :: Maybe Text
  -- ^ 正则模式。
  , format :: Maybe Text
  -- ^ 格式名。
  }
  deriving (Eq, Show, Generic)

-- | 全部缺省的字符串选项。
defaultStrOptions :: StrOptions
defaultStrOptions =
  StrOptions
    { strAnnotations = defaultAnnotations
    , minLength = Nothing
    , maxLength = Nothing
    , pattern = Nothing
    , format = Nothing
    }

-- | 数值与整数的选项：注解与上下界。
data NumberOptions = NumberOptions
  { numberAnnotations :: Annotations
  -- ^ 注解。
  , minimum :: Maybe Scientific
  -- ^ 下界（含）。
  , maximum :: Maybe Scientific
  -- ^ 上界（含）。
  , exclusiveMinimum :: Maybe Scientific
  -- ^ 下界（不含）。
  , exclusiveMaximum :: Maybe Scientific
  -- ^ 上界（不含）。
  , multipleOf :: Maybe Scientific
  -- ^ 倍数。
  }
  deriving (Eq, Show, Generic)

-- | 全部缺省的数值选项。
defaultNumberOptions :: NumberOptions
defaultNumberOptions =
  NumberOptions
    { numberAnnotations = defaultAnnotations
    , minimum = Nothing
    , maximum = Nothing
    , exclusiveMinimum = Nothing
    , exclusiveMaximum = Nothing
    , multipleOf = Nothing
    }

-- | 数组的选项：注解、长度界限与元素是否唯一。
data ArrOptions = ArrOptions
  { arrAnnotations :: Annotations
  -- ^ 注解。
  , minItems :: Maybe Int
  -- ^ 最少元素数。
  , maxItems :: Maybe Int
  -- ^ 最多元素数。
  , uniqueItems :: Maybe Bool
  -- ^ 元素是否必须互不相同。
  }
  deriving (Eq, Show, Generic)

-- | 全部缺省的数组选项。
defaultArrOptions :: ArrOptions
defaultArrOptions =
  ArrOptions
    { arrAnnotations = defaultAnnotations
    , minItems = Nothing
    , maxItems = Nothing
    , uniqueItems = Nothing
    }

-- | 对象的选项：注解与是否允许其他属性。
data ObjectOptions = ObjectOptions
  { objAnnotations :: Annotations
  -- ^ 注解。
  , open :: Maybe Bool
  -- ^ 'True' 允许出现其他属性：此时不写 @"additionalProperties": false@。
  }
  deriving (Eq, Show, Generic)

-- | 全部缺省的对象选项（封闭对象）。
defaultObjectOptions :: ObjectOptions
defaultObjectOptions =
  ObjectOptions
    { objAnnotations = defaultAnnotations
    , open = Nothing
    }

-- | 字符串，可带长度界限（按码点计）、模式与格式。
str :: StrOptions -> Value
str o =
  object
    ( ["type" .= String "string"]
        <> annotationPairs o.strAnnotations
        <> concat
          [ "minLength" .=? o.minLength
          , "maxLength" .=? o.maxLength
          , "pattern" .=? o.pattern
          , "format" .=? o.format
          ]
    )

-- | 只有说明、没有长度或格式约束的字符串模式。
strDesc :: Text -> Value
strDesc text = withDescription text (str defaultStrOptions)

-- | 数值，可带上下界。
num :: NumberOptions -> Value
num o = object (["type" .= String "number"] <> numberPairs o)

-- | 整数，可带上下界。
int :: NumberOptions -> Value
int o = object (["type" .= String "integer"] <> numberPairs o)

numberPairs :: NumberOptions -> [Pair]
numberPairs o =
  annotationPairs o.numberAnnotations
    <> concat
      [ "minimum" .=? o.minimum
      , "maximum" .=? o.maximum
      , "exclusiveMinimum" .=? o.exclusiveMinimum
      , "exclusiveMaximum" .=? o.exclusiveMaximum
      , "multipleOf" .=? o.multipleOf
      ]

-- | 布尔值。
bool :: Annotations -> Value
bool o = object (["type" .= String "boolean"] <> annotationPairs o)

-- | @null@。
nul :: Annotations -> Value
nul o = object (["type" .= String "null"] <> annotationPairs o)

-- | 任意值。
unknown :: Annotations -> Value
unknown = object . annotationPairs

-- | 恰好为这个值（字符串、数值、布尔或 null）。
lit :: Value -> Annotations -> Value
lit value o = object (["const" .= value] <> annotationPairs o)

-- | 给定值之一，生成 JSON Schema 的 @enum@；参数是值，不是子模式。
enumOf :: [Value] -> Annotations -> Value
enumOf values o = object (["enum" .= values] <> annotationPairs o)

-- | 'enumOf' 的旧名，保留与上游的兼容。不会生成 JSON Schema 的 @oneOf@。
oneOf :: [Value] -> Annotations -> Value
oneOf = enumOf

-- | 至少满足一个给定的子模式，生成 JSON Schema 的 @anyOf@。
union :: [Value] -> Annotations -> Value
union schemas o = object (["anyOf" .= schemas] <> annotationPairs o)

-- | 这个 Schema 或 @null@。
nullable :: Value -> Annotations -> Value
nullable schema o =
  object (["anyOf" .= [schema, object ["type" .= String "null"]]] <> annotationPairs o)

-- | 元素都是 @items@ 的数组，可带长度界限与元素是否唯一。
arr :: Value -> ArrOptions -> Value
arr items o =
  object
    ( ["type" .= String "array", "items" .= items]
        <> annotationPairs o.arrAnnotations
        <> concat
          [ "minItems" .=? o.minItems
          , "maxItems" .=? o.maxItems
          , "uniqueItems" .=? o.uniqueItems
          ]
    )

-- | 定长数组，元素依次匹配 @items@。
tuple :: [Value] -> Annotations -> Value
tuple items o =
  object
    ( [ "type" .= String "array"
      , "prefixItems" .= items
      , "items" .= False
      , "minItems" .= length items
      ]
        <> annotationPairs o
    )

-- | 键为字符串、值都是 @value@ 的对象（记录）。上游名为 @map@，与 Prelude 的 'Prelude.map' 冲突而改名。
mapOf :: Value -> Annotations -> Value
mapOf value o =
  object (["type" .= String "object", "additionalProperties" .= value] <> annotationPairs o)

{- | 包含自身的 Schema，例如树的子节点还是树：@build@ 收到它返回的 Schema 的引用。
@schemaId@ 成为 Schema 的 @$id@，也是引用的目标，因此在同一个 Schema 里的各个递归 Schema 之间必须唯一。
-}
recursive :: Text -> (Value -> Value) -> Value
recursive schemaId build = case build (object ["$ref" .= schemaId]) of
  Object o -> Object (KeyMap.insert "$id" (String schemaId) o)
  -- 上游的对象展开对非对象不带来任何键，结果只有 $id。
  _ -> object ["$id" .= schemaId]

-- | 'obj' 的属性：必填（直接给出 Schema）或可选（用 'opt' 标记，不进 @required@）。
data Property = Required Value | Optional Value
  deriving (Eq, Show, Generic)

-- | 把 'obj' 的一个属性标记为可选。
opt :: Value -> Property
opt = Optional

-- | 属性的 Schema，与是否可选无关。
propertySchema :: Property -> Value
propertySchema (Required schema) = schema
propertySchema (Optional schema) = schema

{- | 封闭对象：给出的属性（除非用 'opt' 标记，否则必填）且没有其他属性。
'open' 为 'True' 时允许其他属性，其他系统的工具 Schema 常常如此。
-}
obj :: [(Key, Property)] -> ObjectOptions -> Value
obj properties o =
  object
    ( ["type" .= String "object", "properties" .= object [(name, propertySchema p) | (name, p) <- properties]]
        <> required
        <> ["additionalProperties" .= False | o.open /= Just True]
        <> annotationPairs o.objAnnotations
    )
 where
  required = case [name | (name, Required _) <- properties] of
    [] -> []
    names -> ["required" .= names]

-- | 可选的键值对：'Nothing' 不产生任何键。
(.=?) :: (ToJSON a) => Key -> Maybe a -> [Pair]
_ .=? Nothing = []
k .=? Just v = [k .= v]

infix 7 .=?
