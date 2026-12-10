-- | 公开类型：compile 接受的模式、它的选项，以及校验与编译失败时给出的结果。
module Luwu.Schema.Types (
  -- * 模式与选项
  JsonSchema,
  Draft (..),
  UnresolvedRefs (..),
  FormatCheck,
  FormatChecks,
  CompileOptions (..),
  defaultCompileOptions,

  -- * 结果
  ValidationError (..),
  ParseResult (..),
  CompileError (..),
  compileErrorMessage,
) where

import Data.Aeson (Value)
import Data.Map (Map)
import Data.Text (Text)

{- | JSON Schema：@true@、@false@ 或一个模式对象。模式来自工具定义、MCP 服务器等不受信任的来源，
compile 防御地读取每个关键字，而不是信任某个静态形状。
-}
type JsonSchema = Value

-- | 采用哪一版草案的语义。
data Draft = Draft202012 | Draft7
  deriving (Eq, Ord, Show)

-- | 指向不存在之处的 @\$ref@（缺少的定义、没有登记的文档）怎么办。
data UnresolvedRefs
  = -- | 让 compile 失败。
    ThrowOnUnresolved
  | -- | 把它编译成 @false@：只有该处的值校验失败，错误信息含 "unresolved reference"。
    RejectUnresolved
  deriving (Eq, Ord, Show)

-- | 格式检查：字符串是否具有该格式。
type FormatCheck = Text -> Bool

-- | 格式名到它的检查。
type FormatChecks = Map Text FormatCheck

-- | compile 的选项。
data CompileOptions = CompileOptions
  { draft :: Draft
  -- ^ 采用哪一版草案的语义。
  , formats :: FormatChecks
  -- ^ 要检查的格式。缺省为空：此时 @format@ 只是注解，正如 2020-12 所规定。
  , schemas :: Map Text JsonSchema
  -- ^ 按 URI 登记的其他文档，供跨文档 @\$ref@ 使用。
  , unresolvedRefs :: UnresolvedRefs
  -- ^ 指向不存在之处的 @\$ref@ 怎么办。
  }

-- | 缺省选项：2020-12，不检查格式，不登记文档，落空的 @\$ref@ 让 compile 失败。
defaultCompileOptions :: CompileOptions
defaultCompileOptions =
  CompileOptions
    { draft = Draft202012
    , formats = mempty
    , schemas = mempty
    , unresolvedRefs = ThrowOnUnresolved
    }

-- | 值的一处失败：位置（JSON Pointer，@""@ 表示值本身）、失败的关键字与一条消息。
data ValidationError = ValidationError
  { path :: Text
  , keyword :: Text
  , message :: Text
  }
  deriving (Eq, Ord, Show)

-- | validate 的结果：有效时是值本身，无效时是它的错误。
data ParseResult a
  = Parsed a
  | Invalid [ValidationError]
  deriving (Eq, Ord, Show, Functor)

-- | 编译失败：模式残缺，@\$ref@ 落空，或正则无法编译。总带着一条可读的消息。
data CompileError
  = -- | 子模式既不是对象也不是布尔；参数是它的 JSON。
    MalformedSchema Text
  | -- | @\$ref@ 与它落空的说明（没有登记的文档、没有的锚点或指针）。
    UnresolvedRef Text Text
  | -- | 无法编译的 @pattern@ 与原因。
    InvalidPattern Text Text
  deriving (Eq, Ord, Show)

-- | 编译失败的可读消息。
compileErrorMessage :: CompileError -> Text
compileErrorMessage = \case
  MalformedSchema json -> "A schema must be an object or a boolean, got " <> json
  UnresolvedRef ref where_ -> "Unresolved $ref " <> ref <> where_
  InvalidPattern source reason -> "Invalid pattern " <> source <> ": " <> reason
