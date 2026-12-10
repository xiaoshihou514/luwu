{- | 解释一个值为什么不符合模式：每一处失败的关键字给出一条带位置的说明。

错误的位置是实例值上的 JSON Pointer（@""@ 表示值本身），关键字是失败的那一个，
所以嵌套的失败（例如某个属性的 @lowerBound@）报告在那个属性的位置上。
-}
module Luwu.Schema.Explain (
  explain,
  accepts,
  evaluatedProperties,
) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (nub)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Scientific (Scientific)
import Data.Scientific qualified as Scientific
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as Vector
import Luwu.Schema.Engine
import Luwu.Schema.Types (CompileOptions (..), Draft (..), JsonSchema, ValidationError (..))
import Prelude

-- | 模式是否接受这个值。
accepts :: Engine -> JsonSchema -> Value -> Bool
accepts engine schema value = null (explain engine schema value)

-- | 值不符合模式时的全部失败。
explain :: Engine -> JsonSchema -> Value -> [ValidationError]
explain engine schema value = explainAt engine "" schema value

explainAt :: Engine -> Text -> JsonSchema -> Value -> [ValidationError]
explainAt engine path schema value = case schema of
  Bool ok -> [failure path "false" "nothing is valid here" | not ok]
  Object obj
    | engine.options.draft == Draft7 && member "$ref" obj -> refErrors engine path obj value
    | otherwise ->
        concat
          [ refErrors engine path obj value
          , typeErrors path obj value
          , enumErrors path obj value
          , numberErrors path obj value
          , stringErrors engine path obj value
          , arrayErrors engine path obj value
          , objectErrors engine path obj value
          , combinatorErrors engine path obj value
          ]
  other -> [failure path "schema" ("malformed schema: " <> render other)]

-- | 在给定位置上，模式是否接受值。
acceptsAt :: Engine -> Text -> JsonSchema -> Value -> Bool
acceptsAt engine path schema value = null (explainAt engine path schema value)

--------------------------------------------------------------------------------
-- 单个关键字
--------------------------------------------------------------------------------

-- | draft 7 的 @\\$ref@ 盖过同一对象里的其他关键字，所以单独处理。
refErrors :: Engine -> Text -> KeyMap Value -> Value -> [ValidationError]
refErrors engine path obj value = case field "$ref" obj of
  Just (String ref) -> case resolveRef engine ref of
    Right target -> explainAt engine path target value
    Left _ -> [failure path "$ref" ("unresolved reference " <> ref)]
  _ -> []

typeErrors :: Text -> KeyMap Value -> Value -> [ValidationError]
typeErrors path obj value = case field "type" obj of
  Nothing -> []
  Just declared ->
    let expected = typeNames declared
        actual = jsonType value
     in [failure path "type" (typeMessage expected actual) | not (typeMatches expected actual)]

typeMessage :: [Text] -> Text -> Text
typeMessage [one] actual = "expected " <> one <> ", got " <> actual
typeMessage expected actual = "expected one of " <> T.intercalate ", " expected <> ", got " <> actual

enumErrors :: Text -> KeyMap Value -> Value -> [ValidationError]
enumErrors path obj value =
  [ failure path "enum" ("expected one of " <> render (Array items))
  | Just (Array items) <- [field "enum" obj]
  , value `notElem` Vector.toList items
  ]
    ++ [ failure path "const" ("expected " <> render constant)
       | Just constant <- [field "const" obj]
       , value /= constant
       ]

numberErrors :: Text -> KeyMap Value -> Value -> [ValidationError]
numberErrors path obj value = case value of
  Number number -> mapMaybe (check number) (bounds obj) ++ multipleErrors number
  _ -> []
 where
  check number (keyword, bound, relation) =
    if relation number then Nothing else Just (failure path keyword (expectation keyword bound))
  expectation keyword bound = case keyword of
    "minimum" -> "expected >= " <> render (Number bound)
    "maximum" -> "expected <= " <> render (Number bound)
    "exclusiveMinimum" -> "expected > " <> render (Number bound)
    _ -> "expected < " <> render (Number bound)
  multipleErrors number = case field "multipleOf" obj of
    Just (Number divisor)
      | divisor > 0 ->
          [failure path "multipleOf" ("expected a multiple of " <> render (Number divisor)) | not (isMultiple number divisor)]
    _ -> []

-- | 数值关键字及其比较关系。
bounds :: KeyMap Value -> [(Text, Scientific, Scientific -> Bool)]
bounds obj =
  catMaybes
    [ (\bound -> ("minimum", bound, (>= bound))) <$> numberField "minimum"
    , (\bound -> ("maximum", bound, (<= bound))) <$> numberField "maximum"
    , (\bound -> ("exclusiveMinimum", bound, (> bound))) <$> exclusive "exclusiveMinimum" "minimum"
    , (\bound -> ("exclusiveMaximum", bound, (< bound))) <$> exclusive "exclusiveMaximum" "maximum"
    ]
 where
  numberField keyword = case field keyword obj of
    Just (Number number) -> Just number
    _ -> Nothing
  -- 2020-12 的 exclusiveMinimum 是数值；draft 7 里它是布尔，与同名的 lowerBound 合用。
  exclusive flagKeyword boundKeyword = case field flagKeyword obj of
    Just (Number number) -> Just number
    Just (Bool True) -> numberField boundKeyword
    _ -> Nothing

-- | 整数之间按整除判断；涉及小数时容许浮点误差。
isMultiple :: Scientific -> Scientific -> Bool
isMultiple number divisor
  | Scientific.isInteger number && Scientific.isInteger divisor =
      toInteger' number `mod` toInteger' divisor == 0
  | otherwise =
      let quotient = Scientific.toRealFloat number / Scientific.toRealFloat divisor :: Double
       in abs (quotient - fromIntegral (round quotient :: Int)) < 1e-9

stringErrors :: Engine -> Text -> KeyMap Value -> Value -> [ValidationError]
stringErrors engine path obj value = case value of
  String text -> lengthErrors text ++ patternErrors text ++ formatErrors text
  _ -> []
 where
  lengthErrors text =
    [ failure path "minLength" ("expected length >= " <> T.pack (show lowerBound))
    | Just lowerBound <- [intField "minLength" obj]
    , T.length text < lowerBound
    ]
      ++ [ failure path "maxLength" ("expected length <= " <> T.pack (show upperBound))
         | Just upperBound <- [intField "maxLength" obj]
         , T.length text > upperBound
         ]
  patternErrors text =
    [ failure path "pattern" ("expected to match " <> source)
    | Just (String source) <- [field "pattern" obj]
    , not (matchesPattern engine source text)
    ]
  formatErrors text =
    [ failure path "format" ("expected " <> name)
    | Just (String name) <- [field "format" obj]
    , Just checkFormat <- [Map.lookup name engine.options.formats]
    , not (checkFormat text)
    ]

arrayErrors :: Engine -> Text -> KeyMap Value -> Value -> [ValidationError]
arrayErrors engine path obj value = case value of
  Array items -> prefixErrors items ++ restErrors items ++ countErrors items ++ uniqueErrors items ++ containsErrors items
  _ -> []
 where
  prefixErrors items =
    concat
      [ explainAt engine (at index) schemaFor item
      | (index, item) <- zip [0 :: Int ..] (Vector.toList items)
      , Just schemaFor <- [prefixSchema index]
      ]
  restErrors items =
    concat
      [ explainAt engine (at index) restSchema item
      | (index, item) <- zip [0 :: Int ..] (Vector.toList items)
      , Just restSchema <- [restItemSchema]
      , index >= prefixLength
      ]
  -- 前若干项各自的模式：2020-12 的 prefixItems，或 draft 7 的 items 数组形式。
  prefixSchema index = case field "prefixItems" obj of
    Just (Array schemas) -> schemas Vector.!? index
    _ -> case field "items" obj of
      Just (Array schemas) -> schemas Vector.!? index
      _ -> Nothing
  -- 其余各项的模式：2020-12 的 items，或 draft 7 的 additionalItems。
  restItemSchema = case field "items" obj of
    Just itemSchema@(Object _) -> Just itemSchema
    Just itemSchema@(Bool _) -> Just itemSchema
    Just (Array _) -> field "additionalItems" obj
    _ -> Nothing
  prefixLength = case field "prefixItems" obj of
    Just (Array schemas) -> Vector.length schemas
    _ -> case field "items" obj of
      Just (Array schemas) -> Vector.length schemas
      _ -> 0
  countErrors items =
    [ failure path "minItems" ("expected length >= " <> T.pack (show lowerBound))
    | Just lowerBound <- [intField "minItems" obj]
    , Vector.length items < lowerBound
    ]
      ++ [ failure path "maxItems" ("expected length <= " <> T.pack (show upperBound))
         | Just upperBound <- [intField "maxItems" obj]
         , Vector.length items > upperBound
         ]
  uniqueErrors items =
    [ failure path "uniqueItems" "expected unique items"
    | fromMaybe False (boolField "uniqueItems" obj)
    , length (nub (Vector.toList items)) < Vector.length items
    ]
  containsErrors items = case field "contains" obj of
    Nothing -> []
    Just containsSchema ->
      let matching = Vector.length (Vector.filter (acceptsAt engine path containsSchema) items)
          lowerBound = fromMaybe 1 (intField "minContains" obj)
       in [ failure path "contains" ("expected at least " <> T.pack (show lowerBound) <> " matching items")
          | matching < lowerBound
          ]
            ++ [ failure path "contains" ("expected at most " <> T.pack (show limit) <> " matching items")
               | Just limit <- [intField "maxContains" obj]
               , matching > limit
               ]
  at index = path <> "/" <> T.pack (show index)

objectErrors :: Engine -> Text -> KeyMap Value -> Value -> [ValidationError]
objectErrors engine path obj value = case value of
  Object members ->
    propertyErrors members
      ++ requiredErrors members
      ++ patternErrors members
      ++ additionalErrors members
      ++ propertyNamesErrors members
      ++ countErrors members
      ++ dependentErrors members
      ++ unevaluatedErrors members
  _ -> []
 where
  propertyErrors members =
    concat
      [ explainAt engine (at key) propertySchema (memberValue members key)
      | (key, propertySchema) <- entriesOf (fromMaybe Null (field "properties" obj))
      , key `KeyMap.member` members
      ]
  requiredErrors members =
    [ failure (at (fromText name)) "required" "missing"
    | Just required <- [field "required" obj]
    , name <- stringsOf required
    , not (fromText name `KeyMap.member` members)
    ]
  patternErrors members =
    concat
      [ explainAt engine (at key) patternSchema (memberValue members key)
      | (source, patternSchema) <- entriesOf (fromMaybe Null (field "patternProperties" obj))
      , key <- KeyMap.keys members
      , matchesPattern engine (toText source) (toText key)
      ]
  additionalErrors members =
    concat
      [ case field "additionalProperties" obj of
          Just (Bool False) -> [failure (at key) "additionalProperties" "unknown field"]
          Just additionalSchema@(Object _) -> explainAt engine (at key) additionalSchema (memberValue members key)
          _ -> []
      | key <- KeyMap.keys members
      , not (isDeclared engine obj key)
      ]
  propertyNamesErrors members =
    concat
      [ explainAt engine (at key) namesSchema (String (toText key))
      | Just namesSchema <- [field "propertyNames" obj]
      , key <- KeyMap.keys members
      ]
  countErrors members =
    [ failure path "minProperties" ("expected >= " <> T.pack (show lowerBound) <> " properties")
    | Just lowerBound <- [intField "minProperties" obj]
    , KeyMap.size members < lowerBound
    ]
      ++ [ failure path "maxProperties" ("expected <= " <> T.pack (show upperBound) <> " properties")
         | Just upperBound <- [intField "maxProperties" obj]
         , KeyMap.size members > upperBound
         ]
  dependentErrors members =
    let
      missingErrors =
        [ failure (at (fromText missing)) "dependentRequired" "missing"
        | (name, requirement) <- dependenciesOf obj
        , Array required <- [requirement]
        , fromText name `KeyMap.member` members
        , String missing <- Vector.toList required
        , not (fromText missing `KeyMap.member` members)
        ]
      schemaErrors =
        concat
          [ explainAt engine path dependentSchema value
          | (name, dependentSchema) <- dependenciesOf obj
          , Object _ <- [dependentSchema]
          , fromText name `KeyMap.member` members
          ]
     in
      missingErrors ++ schemaErrors
  unevaluatedErrors members = case field "unevaluatedProperties" obj of
    Nothing -> []
    Just unevaluatedSchema ->
      let unevaluated =
            Set.toList (Set.fromList (map toText (KeyMap.keys members)) `Set.difference` evaluatedProperties engine path obj value)
       in concat
            [ case unevaluatedSchema of
                Bool False -> [failure (path <> "/" <> escape name) "unevaluatedProperties" "unknown field"]
                Bool True -> []
                _ -> explainAt engine (path <> "/" <> escape name) unevaluatedSchema (memberValue members (fromText name))
            | name <- unevaluated
            ]
  at key = path <> "/" <> escape (toText key)

-- | 这个属性名是否已被 @properties@ 或 @patternProperties@ 声明。
isDeclared :: Engine -> KeyMap Value -> Key -> Bool
isDeclared engine obj key =
  any ((== key) . fst) (entriesOf (fromMaybe Null (field "properties" obj)))
    || case field "patternProperties" obj of
      Just (Object patterns) ->
        any (\(source, _) -> matchesPattern engine (toText source) (toText key)) (KeyMap.toList patterns)
      _ -> False

-- | 2020-12 的 dependentSchemas 与 draft 7 的 dependencies 合并起来：名字到子模式或必需属性列表。
dependenciesOf :: KeyMap Value -> [(Text, JsonSchema)]
dependenciesOf obj =
  [ (toText name, requirement)
  | (name, requirement) <- entriesOf (fromMaybe Null (field "dependentSchemas" obj)) ++ entriesOf (fromMaybe Null (field "dependencies" obj))
  ]

combinatorErrors :: Engine -> Text -> KeyMap Value -> Value -> [ValidationError]
combinatorErrors engine path obj value =
  concat
    [ concat [explainAt engine path item value | item <- listOf "allOf"]
    , [ failure path "anyOf" "expected to match at least one branch"
      | not (null anyBranches)
      , not (any (\item -> acceptsAt engine path item value) anyBranches)
      ]
    , case oneBranches of
        [] -> []
        branches ->
          let matching = length (filter (\item -> acceptsAt engine path item value) branches)
           in [ failure path "oneOf" (if matching == 0 then "expected to match exactly one branch" else "expected to match exactly one branch, but matched " <> T.pack (show matching))
              | matching /= 1
              ]
    , [failure path "not" "expected not to match" | Just item <- [field "not" obj], acceptsAt engine path item value]
    , conditional
    ]
 where
  listOf keyword = case field keyword obj of
    Just (Array items) -> Vector.toList items
    _ -> []
  anyBranches = listOf "anyOf"
  oneBranches = listOf "oneOf"
  conditional = case field "if" obj of
    Just condition
      | acceptsAt engine path condition value -> maybe [] (\item -> explainAt engine path item value) (field "then" obj)
      | otherwise -> maybe [] (\item -> explainAt engine path item value) (field "else" obj)
    Nothing -> []

--------------------------------------------------------------------------------
-- 已求值的属性
--------------------------------------------------------------------------------

-- | 这个模式对象对实例对象求值过的属性名，供 @unevaluatedProperties@ 使用。
evaluatedProperties :: Engine -> Text -> KeyMap Value -> Value -> Set Text
evaluatedProperties engine path obj value = case value of
  Object members ->
    Set.unions
      [ Set.fromList [toText key | (key, _) <- entriesOf (fromMaybe Null (field "properties" obj)), key `KeyMap.member` members]
      , Set.fromList [toText key | (source, _) <- entriesOf (fromMaybe Null (field "patternProperties" obj)), key <- KeyMap.keys members, matchesPattern engine (toText source) (toText key)]
      , if additionalEvaluates then Set.fromList [toText key | key <- KeyMap.keys members, not (isDeclared engine obj key)] else Set.empty
      , Set.unions [evaluatedSchema engine path dependency value | (name, dependency) <- dependenciesOf obj, Object _ <- [dependency], fromText name `KeyMap.member` members]
      , Set.unions [evaluatedSchema engine path item value | item <- listOf "allOf"]
      , case filter (\item -> acceptsAt engine path item value) (listOf "anyOf") of
          [] -> Set.unions [evaluatedSchema engine path item value | item <- listOf "anyOf"]
          accepting -> Set.unions [evaluatedSchema engine path item value | item <- accepting]
      , case filter (\item -> acceptsAt engine path item value) (listOf "oneOf") of
          [only] -> evaluatedSchema engine path only value
          _ -> Set.empty
      , case field "if" obj of
          Just condition ->
            evaluatedSchema
              engine
              path
              (if acceptsAt engine path condition value then fromMaybe alwaysSchema (field "then" obj) else fromMaybe alwaysSchema (field "else" obj))
              value
          Nothing -> Set.empty
      , case field "$ref" obj of
          Just (String ref)
            | Right target <- resolveRef engine ref -> evaluatedSchema engine path target value
          _ -> Set.empty
      ]
  _ -> Set.empty
 where
  listOf keyword = case field keyword obj of
    Just (Array items) -> Vector.toList items
    _ -> []
  -- additionalProperties 是模式或 true 时，它覆盖到的属性算已求值；false 时没有属性能通过它。
  additionalEvaluates = case field "additionalProperties" obj of
    Just (Bool False) -> False
    Just _ -> True
    Nothing -> False
  alwaysSchema = Object KeyMap.empty

-- | 子模式对实例对象求值过的属性名；布尔模式什么都不求值。
evaluatedSchema :: Engine -> Text -> JsonSchema -> Value -> Set Text
evaluatedSchema engine path schema value = case schema of
  Object obj -> evaluatedProperties engine path obj value
  _ -> Set.empty

--------------------------------------------------------------------------------
-- 读取关键字
--------------------------------------------------------------------------------

-- | 取整数关键字的值。
intField :: Key -> KeyMap Value -> Maybe Int
intField keyword obj = case field keyword obj of
  Just (Number number) | Scientific.isInteger number -> Scientific.toBoundedInteger number
  _ -> Nothing

-- | 取布尔关键字的值。
boolField :: Key -> KeyMap Value -> Maybe Bool
boolField keyword obj = case field keyword obj of
  Just (Bool flag) -> Just flag
  _ -> Nothing

-- | 整数的 Scientific 对应的整数。
toInteger' :: Scientific -> Integer
toInteger' number = Scientific.coefficient number * 10 ^ Scientific.base10Exponent number

-- | 实例对象里该属性的值；调用之前已经确认它存在。
memberValue :: KeyMap Value -> Key -> Value
memberValue members key = fromMaybe Null (KeyMap.lookup key members)
