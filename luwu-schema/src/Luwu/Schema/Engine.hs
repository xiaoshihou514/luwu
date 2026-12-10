{- | 校验引擎：把一份 JSON Schema 解析成便于检查的上下文，并解析其中的引用。

这是 pi-schema 的简化移植，覆盖工具参数模式常用的关键字。
-}
module Luwu.Schema.Engine (
  -- * 引擎
  Engine (..),
  compileEngine,

  -- * 引用
  resolveRef,

  -- * 读取模式对象
  field,
  member,
  entriesOf,
  itemsOf,
  stringsOf,
  subschemas,
  visitSchema,
  anchorSources,
  patternSources,
  refSources,

  -- * 值
  jsonType,
  typeMatches,
  typeNames,
  matchesPattern,
  render,
  escape,
  failure,
  compilePattern,
) where

import Data.Aeson (Value (..), encode)
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (nub)
import Data.List qualified as List
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific qualified as Scientific
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as LT
import Data.Text.Lazy.Encoding qualified as LTE
import Data.Vector qualified as Vector
import Luwu.Schema.Types (CompileError (..), CompileOptions (..), JsonSchema, UnresolvedRefs (..), ValidationError (..))

import Text.Regex.TDFA (Regex, defaultCompOpt, defaultExecOpt, makeRegexOptsM, matchTest)
import Prelude

-- | 编译好的模式。
data Engine = Engine
  { options :: CompileOptions
  , root :: JsonSchema
  -- ^ 被编译的文档。
  , documents :: Map Text JsonSchema
  -- ^ 根文档按它的 @\\$id@ 登记，再加上选项里登记的其他文档。
  , anchors :: Map Text JsonSchema
  -- ^ 根文档里的 @\\$anchor@ 名到它标注的子模式。
  , patterns :: Map Text Regex
  -- ^ 模式里出现的每一条正则，各编译一次。
  }

--------------------------------------------------------------------------------
-- 编译
--------------------------------------------------------------------------------

{- | 编译一份模式。

检查每个子模式位置都是对象或布尔；编译模式里出现的全部正则；登记文档与锚点。
选项要求落空的引用报错时，在这里逐一核对引用能否解析。
-}
compileEngine :: CompileOptions -> JsonSchema -> Either CompileError Engine
compileEngine compileOptions schema = do
  checkSchemaPositions schema
  compiledPatterns <- mapM (\source -> (,) source <$> compilePattern source) (nub (patternSources schema))
  let engine =
        Engine
          { options = compileOptions
          , root = schema
          , documents =
              Map.fromList
                ( [(identifier, schema) | Object obj <- [schema], Just (String identifier) <- [field "$id" obj]]
                    ++ Map.toList compileOptions.schemas
                )
          , anchors = Map.fromList (anchorSources schema)
          , patterns = Map.fromList compiledPatterns
          }
  case compileOptions.unresolvedRefs of
    ThrowOnUnresolved -> mapM_ (verifyRef engine) (nub (refSources schema)) >> Right engine
    RejectUnresolved -> Right engine

-- | 子模式位置上必须是对象或布尔。
checkSchemaPositions :: JsonSchema -> Either CompileError ()
checkSchemaPositions = \case
  Bool _ -> Right ()
  Object obj -> mapM_ checkSchemaPositions (map snd (subschemas obj))
  other -> Left (MalformedSchema (render other))

-- | 引用必须能够解析。
verifyRef :: Engine -> Text -> Either CompileError ()
verifyRef engine ref = either (\where_ -> Left (UnresolvedRef ref where_)) (\_ -> Right ()) (resolveRef engine ref)

{- | 编译一条正则。这里是 ECMAScript 正则的位置；regex-tdfa 不支持前瞻、后顾与 @\\p@，
用到它们的模式无法编译，报告为编译失败。
-}
compilePattern :: Text -> Either CompileError Regex
compilePattern source = case makeRegexOptsM defaultCompOpt defaultExecOpt (T.unpack source) :: Maybe Regex of
  Just regex -> Right regex
  Nothing -> Left (InvalidPattern source "regex-tdfa 无法编译这条正则")

--------------------------------------------------------------------------------
-- 读取模式对象
--------------------------------------------------------------------------------

-- | 取关键字的值。
field :: Key -> KeyMap Value -> Maybe Value
field = KeyMap.lookup

-- | 关键字是否存在。
member :: Key -> KeyMap Value -> Bool
member = KeyMap.member

-- | 值若是对象，返回它的条目；否则为空。
entriesOf :: Value -> [(Key, Value)]
entriesOf (Object obj) = KeyMap.toList obj
entriesOf _ = []

-- | 值若是数组，返回带下标的元素；否则为空。
itemsOf :: Value -> [(Int, Value)]
itemsOf (Array items) = zip [0 ..] (Vector.toList items)
itemsOf _ = []

-- | 值若是字符串的数组，返回这些字符串；单个字符串也算一项。
stringsOf :: Value -> [Text]
stringsOf (Array items) = [text | String text <- Vector.toList items]
stringsOf (String text) = [text]
stringsOf _ = []

{- | 模式对象里取值为子模式的位置：关键字本身，或者数组、对象里的下标、键。

draft 7 的 @items@ 数组形式与 @dependencies@（取值可以是子模式）也算在内。
-}
subschemas :: KeyMap Value -> [(Text, JsonSchema)]
subschemas obj =
  concat
    [ [(toText keyword, value) | keyword <- singleKeywords, Just value <- [field keyword obj]]
    , itemsSchemas
    , [(toText keyword <> "/" <> T.pack (show index), item) | keyword <- arrayKeywords, Just value <- [field keyword obj], (index, item) <- itemsOf value]
    , [(toText keyword <> "/" <> toText name, item) | keyword <- objectKeywords, Just value <- [field keyword obj], (name, item) <- entriesOf value]
    , [("dependencies/" <> toText name, item) | Just value <- [field "dependencies" obj], (name, item) <- entriesOf value, isSchema item]
    ]
 where
  singleKeywords :: [Key]
  singleKeywords = ["additionalItems", "additionalProperties", "contains", "propertyNames", "not", "if", "then", "else"]
  -- items 是模式时它本身是一个子模式；是数组时（draft 7 的形式）每个元素各是一个子模式。
  itemsSchemas = case field "items" obj of
    Just itemSchema@(Object _) -> [("items", itemSchema)]
    Just itemSchema@(Bool _) -> [("items", itemSchema)]
    Just (Array schemas) -> [("items/" <> T.pack (show index), value) | (index, value) <- zip [0 :: Int ..] (Vector.toList schemas)]
    _ -> []
  arrayKeywords :: [Key]
  arrayKeywords = ["prefixItems", "allOf", "anyOf", "oneOf"]
  objectKeywords :: [Key]
  objectKeywords = ["properties", "patternProperties", "$defs", "definitions", "dependentSchemas"]
  isSchema (Object _) = True
  isSchema (Bool _) = True
  isSchema _ = False

-- | 访问模式与它的全部子模式对象。
visitSchema :: (KeyMap Value -> [a]) -> JsonSchema -> [a]
visitSchema f = go
 where
  go = \case
    Object obj -> f obj ++ concatMap go (map snd (subschemas obj))
    _ -> []

-- | 模式里出现的全部正则来源：@pattern@ 与 @patternProperties@ 的键。
patternSources :: JsonSchema -> [Text]
patternSources = visitSchema \obj ->
  [source | String source <- [fromMaybe Null (field "pattern" obj)]]
    ++ map (toText . fst) (entriesOf (fromMaybe Null (field "patternProperties" obj)))

-- | 模式里出现的全部 @\\$ref@。
refSources :: JsonSchema -> [Text]
refSources = visitSchema \obj -> [ref | String ref <- [fromMaybe Null (field "$ref" obj)]]

-- | 模式里的全部锚点：名字到它标注的子模式。
anchorSources :: JsonSchema -> [(Text, JsonSchema)]
anchorSources = visitSchema \obj -> [(name, Object obj) | String name <- [fromMaybe Null (field "$anchor" obj)]]

--------------------------------------------------------------------------------
-- 引用
--------------------------------------------------------------------------------

{- | 解析一个 @\\$ref@，得到它指向的子模式。

只在根文档与选项登记的文档之间解析：@"#"@ 是根文档，@"#/a/b"@ 是 JSON Pointer，
@"#name"@ 是锚点；其他引用按片段之前的部分查找登记的文档。
不解析嵌套 @\\$id@ 所改变的基准，也不做网络抓取。
-}
resolveRef :: Engine -> Text -> Either Text JsonSchema
resolveRef engine ref = do
  document <-
    if T.null name
      then Right engine.root
      else maybe (Left ("there is no registered document " <> name)) Right (Map.lookup name engine.documents)
  -- 单独的 "#" 指向文档本身。
  if T.null fragment || fragment == "#"
    then Right document
    else
      if "/" `T.isPrefixOf` T.drop 1 fragment
        then maybe (Left ("no such location " <> fragment)) Right (pointerInto document (T.drop 1 fragment))
        else maybe (Left ("no anchor " <> T.drop 1 fragment)) Right (Map.lookup (T.drop 1 fragment) (Map.fromList (anchorSources document)))
 where
  (name, fragment) = T.breakOn "#" ref

-- | 指针里的一段：@~1@ 是 @/@，@~0@ 是 @~@。
unescapeToken :: Text -> Text
unescapeToken = T.replace "~1" "/" . T.replace "~0" "~"

-- | 按 JSON Pointer 在文档里取值。
pointerInto :: JsonSchema -> Text -> Maybe JsonSchema
pointerInto document fragment =
  List.foldl' step (Just document) (map unescapeToken (T.splitOn "/" (T.drop 1 fragment)))
 where
  step (Just (Object obj)) token = field (fromText token) obj
  step (Just (Array vector)) token
    | not (T.null token) && T.all (`elem` ['0' .. '9']) token = vector Vector.!? read (T.unpack token)
    | otherwise = Nothing
  step Nothing _ = Nothing
  step _ _ = Nothing

-- | 指针里的一段转义：@~@ 变 @~0@，@/@ 变 @~1@。
escape :: Text -> Text
escape = T.replace "~" "~0" . T.replace "/" "~1"

--------------------------------------------------------------------------------
-- 值
--------------------------------------------------------------------------------

-- | 值的 JSON 类型名；整数的数值记作 @integer@。
jsonType :: Value -> Text
jsonType = \case
  Object _ -> "object"
  Array _ -> "array"
  String _ -> "string"
  Number number -> if Scientific.isInteger number then "integer" else "number"
  Bool _ -> "boolean"
  Null -> "null"

-- | @type@ 关键字声明的类型名。
typeNames :: Value -> [Text]
typeNames = stringsOf

-- | 实际类型是否符合声明的类型之一；整数也是数。
typeMatches :: [Text] -> Text -> Bool
typeMatches expected actual = actual `elem` expected || (actual == "integer" && "number" `elem` expected)

-- | 正则是否在文本的某处匹配（搜索，不是整串匹配）。正则取自引擎在编译时准备好的那一份。
matchesPattern :: Engine -> Text -> Text -> Bool
matchesPattern engine source text = case Map.lookup source engine.patterns of
  Just regex -> matchTest regex text
  Nothing -> False

-- | 值的紧凑 JSON 文本，用于错误信息。
render :: Value -> Text
render = LT.toStrict . LTE.decodeUtf8 . encode

-- | 一处失败。
failure :: Text -> Text -> Text -> ValidationError
failure path keyword message = ValidationError{path, keyword, message}
