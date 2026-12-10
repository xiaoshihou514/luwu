{- | 把宽松的输入向模式靠拢，供模型给出的工具参数使用。

模型常把数字写成 @"42"@、把单个值写成数组、给可缺省的字段填 @null@。这里按上游 pi-schema 的
README 所述的三遍规则依次处理：

1. 可缺省属性里的 @null@：属性的模式不接受 @null@ 时，把它当作省略；
2. 按关键字的转换：@\$ref@ 跟随引用；@const@ 与 @enum@ 取值能转换成的那个成员；
   @anyOf@ 与 @oneOf@ 保留某个分支接受的值，否则取第一个让整个模式接受的分支转换结果；
   @allOf@ 依次按每个成员转换；然后按 @type@（见 'convertByType'）；
3. 类型数组（例如 @["integer", "null"]@）的原始转换：数从数字字符串与布尔来，
   布尔从 @"true"@、@"false"@ 与 1、0 来，字符串从数与布尔来，@null@ 从 @""@、0、@false@ 来，
   @null@ 也可以变成 @""@、0 或 @false@。值已经具有类型数组里的某个类型时保持不变。

前两遍与第三遍意见不一致时以前两遍为准。没有规则适用的值原样保留。
-}
module Luwu.Schema.Coerce (coerceValue) where

import Data.Aeson (Value (..), decodeStrictText)
import Data.Aeson.Key (Key, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List qualified as List
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific qualified as Scientific
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as Vector
import Luwu.Schema.Engine
import Luwu.Schema.Explain (accepts)
import Luwu.Schema.Types (JsonSchema)
import Prelude

-- | 把值向模式靠拢后的结果。
coerceValue :: Engine -> JsonSchema -> Value -> Value
coerceValue engine schema value =
  coerceByTypeArray engine schema (convert engine schema (dropOptionalNulls engine schema value))

--------------------------------------------------------------------------------
-- 第一遍：可缺省的 null
--------------------------------------------------------------------------------

-- | 丢掉可缺省属性里的 @null@：该属性的模式不接受 @null@ 时，它相当于被省略。
dropOptionalNulls :: Engine -> JsonSchema -> Value -> Value
dropOptionalNulls engine schema value = case (schema, value) of
  (Object obj, Object members) ->
    Object (KeyMap.filterWithKey (\key propertyValue -> propertyValue /= Null || not (optionalAndRejectsNull obj key)) members)
  _ -> value
 where
  optionalAndRejectsNull obj key =
    toText key `notElem` required obj
      && maybe False (\propertySchema -> not (accepts engine propertySchema Null)) (governing engine obj key)

-- | 模式的 @required@ 列表。
required :: KeyMap Value -> [Text]
required obj = maybe [] stringsOf (field "required" obj)

-- | 管辖某个属性名的子模式：先看 @properties@，再看 @patternProperties@，最后是 @additionalProperties@。
governing :: Engine -> KeyMap Value -> Key -> Maybe JsonSchema
governing engine obj key
  | Just (Object properties) <- field "properties" obj
  , Just propertySchema <- KeyMap.lookup key properties =
      Just propertySchema
  | Just (Object patterns) <- field "patternProperties" obj
  , (patternSchema : _) <- [item | (source, item) <- KeyMap.toList patterns, matchesPattern engine (toText source) (toText key)] =
      Just patternSchema
  | Just additional@(Object _) <- field "additionalProperties" obj = Just additional
  | otherwise = Nothing

--------------------------------------------------------------------------------
-- 第二遍：按关键字转换
--------------------------------------------------------------------------------

-- | 按模式里最先出现的关键字转换。
convert :: Engine -> JsonSchema -> Value -> Value
convert engine schema value = case schema of
  Object obj
    | Just (String ref) <- field "$ref" obj
    , Right target <- resolveRef engine ref ->
        convert engine target value
    | Just members <- constOrEnum obj ->
        case mapMaybe (convertToMember value) members of
          (converted : _) -> converted
          [] -> value
    | Just branches <- branchesOf obj ->
        convertThroughBranches engine schema branches value
    | Just (Array members) <- field "allOf" obj ->
        List.foldl' (\current item -> convert engine item current) value (Vector.toList members)
    -- 第二遍只看单一的 type；类型数组留给第三遍。
    | Just (String declared) <- field "type" obj ->
        convertByType engine obj [declared] value
    -- 没有声明 type 的数组与对象模式（例如元组）同样转换它们的元素与属性。
    | hasAny ["items", "prefixItems"] obj, Array _ <- value -> fromMaybe value (toArray engine obj value)
    | hasAny ["properties", "patternProperties", "additionalProperties"] obj, Object _ <- value -> fromMaybe value (toObject engine obj value)
  _ -> value
 where
  hasAny keywords obj = any (\keyword -> member keyword obj) keywords

-- | @const@ 的一个成员，或 @enum@ 的全部成员。
constOrEnum :: KeyMap Value -> Maybe [Value]
constOrEnum obj = case field "const" obj of
  Just constant -> Just [constant]
  Nothing -> case field "enum" obj of
    Just (Array members) -> Just (Vector.toList members)
    _ -> Nothing

-- | @anyOf@ 或 @oneOf@ 的分支。
branchesOf :: KeyMap Value -> Maybe [Value]
branchesOf obj = case field "anyOf" obj of
  Just (Array branches) -> Just (Vector.toList branches)
  _ -> case field "oneOf" obj of
    Just (Array branches) -> Just (Vector.toList branches)
    _ -> Nothing

-- | 某个分支已经接受这个值时保留它；否则取第一个让整个模式接受的分支转换结果，没有则原样保留。
convertThroughBranches :: Engine -> JsonSchema -> [Value] -> Value -> Value
convertThroughBranches engine schema branches value
  | any (\branch -> accepts engine branch value) branches = value
  | otherwise = case filter (accepts engine schema) (map (\branch -> convert engine branch value) branches) of
      (candidate : _) -> candidate
      [] -> value

-- | 值按某个成员的类型转换之后是否正好是该成员；是则取该成员。
convertToMember :: Value -> Value -> Maybe Value
convertToMember value target = case primitiveTo (jsonType target) value of
  Just converted | converted == target -> Just target
  _ -> Nothing

-- | 按 @type@ 声明的类型依次尝试，取第一个适用的转换。
convertByType :: Engine -> KeyMap Value -> [Text] -> Value -> Value
convertByType engine obj names value = case mapMaybe (byTypeName engine obj value) names of
  (converted : _) -> converted
  [] -> value

byTypeName :: Engine -> KeyMap Value -> Value -> Text -> Maybe Value
byTypeName engine obj value = \case
  "string" -> primitiveTo "string" value
  "number" -> primitiveTo "number" value
  "integer" -> primitiveTo "integer" value
  "boolean" -> primitiveTo "boolean" value
  "null" -> primitiveTo "null" value
  "array" -> toArray engine obj value
  "object" -> toObject engine obj value
  _ -> Nothing

-- | 按单个类型名做的原始转换。
primitiveTo :: Text -> Value -> Maybe Value
primitiveTo = \case
  "string" -> \case
    Number number -> Just (String (render (Number number)))
    Bool flag -> Just (String (if flag then "true" else "false"))
    Null -> Just (String "null")
    _ -> Nothing
  "number" -> numberFrom
  "integer" -> fmap truncateNumber . numberFrom
  "boolean" -> \case
    String text -> case T.toLower text of
      "true" -> Just (Bool True)
      "false" -> Just (Bool False)
      "1" -> Just (Bool True)
      "0" -> Just (Bool False)
      _ -> Nothing
    Number number
      | number == 1 -> Just (Bool True)
      | number == 0 -> Just (Bool False)
    Null -> Just (Bool False)
    _ -> Nothing
  "null" -> \case
    String text
      | text `elem` ["null", "undefined", "", "0"] -> Just Null
    Number number | number == 0 -> Just Null
    Bool False -> Just Null
    _ -> Nothing
  _ -> const Nothing

-- | 数字字符串（空串是 0）、@"true"@、@"false"@、布尔与 @null@ 转成数。
numberFrom :: Value -> Maybe Value
numberFrom = \case
  String text
    | T.null text -> Just (Number 0)
    | text == "true" -> Just (Number 1)
    | text == "false" -> Just (Number 0)
    | otherwise -> case decodeStrictText text :: Maybe Value of
        Just number@(Number _) -> Just number
        _ -> Nothing
  Bool flag -> Just (Number (if flag then 1 else 0))
  Null -> Just (Number 0)
  Number number -> Just (Number number)
  _ -> Nothing

-- | 向零截断。
truncateNumber :: Value -> Value
truncateNumber (Number number)
  | Scientific.isInteger number = Number number
  | otherwise =
      Number (fromInteger (Scientific.coefficient number `quot` 10 ^ negate (Scientific.base10Exponent number)))
truncateNumber other = other

{- | 单个值变成一项的数组，然后各项按 @items@（或 @prefixItems@）转换。
元组形式（@prefixItems@，或 draft 7 的 @items@ 数组）只转换各项，不包装。
-}
toArray :: Engine -> KeyMap Value -> Value -> Maybe Value
toArray engine obj value
  | isTuple && not (isArray value) = Nothing
  | otherwise = Just (Array (Vector.fromList (zipWith convertItem [0 ..] items)))
 where
  isArray (Array _) = True
  isArray _ = False
  items = case value of
    Array vector -> Vector.toList vector
    single -> [single]
  prefix = case field "prefixItems" obj of
    Just (Array schemas) -> Vector.toList schemas
    _ -> case field "items" obj of
      Just (Array schemas) -> Vector.toList schemas
      _ -> []
  isTuple = not (null prefix)
  rest = case field "items" obj of
    Just itemSchema@(Object _) -> Just itemSchema
    Just itemSchema@(Bool _) -> Just itemSchema
    Just (Array _) -> field "additionalItems" obj
    _ -> Nothing
  schemaAt index = if index < length prefix then Just (prefix !! index) else rest
  convertItem index item = maybe item (\itemSchema -> convert engine itemSchema item) (schemaAt index)

-- | 各属性按 @properties@、@patternProperties@ 或 @additionalProperties@ 转换。
toObject :: Engine -> KeyMap Value -> Value -> Maybe Value
toObject engine obj value = case value of
  Object members -> Just (Object (KeyMap.mapWithKey convertMember members))
  _ -> Nothing
 where
  convertMember key propertyValue =
    maybe propertyValue (\memberSchema -> convert engine memberSchema propertyValue) (governing engine obj key)

--------------------------------------------------------------------------------
-- 第三遍：类型数组
--------------------------------------------------------------------------------

-- | @type@ 是类型数组时的原始转换；值已经是其中某个类型时保持不变。
coerceByTypeArray :: Engine -> JsonSchema -> Value -> Value
coerceByTypeArray _ schema value = case schema of
  Object obj
    | Just (Array declared) <- field "type" obj
    , names <- mapMaybe asStringOf (Vector.toList declared)
    , length names >= 2
    , not (typeMatches names (jsonType value)) ->
        -- 按类型数组给出的顺序尝试，取第一个能转换到的类型。
        case filter (\candidate -> typeMatches names (jsonType candidate)) (mapMaybe (`primitiveTo` value) names) of
          (converted : _) -> converted
          [] -> value
  _ -> value
 where
  asStringOf (String name) = Just name
  asStringOf _ = Nothing
