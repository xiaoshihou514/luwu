-- | 构造器测试：产出 JSON 的部分移植自上游 test/builders.test.ts（静态类型与编译的部分不在此列）。
module Luwu.Schema.BuildersSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Foldable (forM_)
import Data.Text (Text)
import Luwu.Schema.Builders
import Test.Hspec

-- | 按名字比较，失败时报出是哪个构造器。
forSchemas :: Text -> Value -> Value -> Expectation
forSchemas name actual expected = (name, actual) `shouldBe` (name, expected)

spec :: Spec
spec = describe "构造器" $ do
  it "产出普通的 JSON Schema" $ do
    let schema =
          obj
            [
              ( "path"
              , Required (str defaultStrOptions{strAnnotations = described, minLength = Just 1})
              )
            , ("offset", Optional (int defaultNumberOptions{minimum = Just 1}))
            , ("mode", Required (oneOf [String "read", String "write"] defaultAnnotations))
            ]
            defaultObjectOptions
    schema
      `shouldBe` object
        [ "type" .= String "object"
        , "properties"
            .= object
              [ "path" .= object ["type" .= String "string", "description" .= String "File path", "minLength" .= (1 :: Int)]
              , "offset" .= object ["type" .= String "integer", "minimum" .= (1 :: Int)]
              , "mode" .= object ["enum" .= [String "read", String "write"]]
              ]
        , "required" .= [String "path", String "mode"]
        , "additionalProperties" .= False
        ]
    -- 上游用 JSON.parse(JSON.stringify(schema)) 核对：结果是普通的 JSON 数据。
    eitherDecode (encode schema) `shouldBe` Right schema

  it "产出每个叶子" $ do
    let string = object ["type" .= String "string"]
        number = object ["type" .= String "number"]
    forSchemas "str" (str defaultStrOptions) string
    forSchemas "num" (num defaultNumberOptions) number
    forSchemas "int" (int defaultNumberOptions) (object ["type" .= String "integer"])
    forSchemas "bool" (bool defaultAnnotations) (object ["type" .= String "boolean"])
    forSchemas "nul" (nul defaultAnnotations) (object ["type" .= String "null"])
    forSchemas "unknown" (unknown defaultAnnotations) (object [])
    forSchemas "lit" (lit (Number 3) defaultAnnotations) (object ["const" .= Number 3])
    forSchemas "arr" (arr (str defaultStrOptions) defaultArrOptions{maxItems = Just 2}) $
      object ["type" .= String "array", "items" .= string, "maxItems" .= (2 :: Int)]
    forSchemas "mapOf" (mapOf (num defaultNumberOptions) defaultAnnotations) $
      object ["type" .= String "object", "additionalProperties" .= number]
    forSchemas "tuple" (tuple [str defaultStrOptions, num defaultNumberOptions] defaultAnnotations) $
      object
        [ "type" .= String "array"
        , "prefixItems" .= [string, number]
        , "items" .= False
        , "minItems" .= (2 :: Int)
        ]
    forSchemas "nullable" (nullable (str defaultStrOptions) defaultAnnotations) $
      object ["anyOf" .= [string, object ["type" .= String "null"]]]
    forSchemas "obj" (obj [("a", Required (str defaultStrOptions))] defaultObjectOptions{open = Just True}) $
      object
        [ "type" .= String "object"
        , "properties" .= object ["a" .= string]
        , "required" .= [String "a"]
        ]

  it "union 产出 anyOf" $ do
    let text =
          obj
            [ ("kind", Required (lit (String "text") defaultAnnotations))
            , ("text", Required (str defaultStrOptions))
            ]
            defaultObjectOptions
        image =
          obj
            [ ("kind", Required (lit (String "image") defaultAnnotations))
            , ("url", Required (str defaultStrOptions))
            , ("alt", Optional (str defaultStrOptions))
            ]
            defaultObjectOptions
    union [text, image] defaultAnnotations `shouldBe` object ["anyOf" .= [text, image]]

  it "enumOf 生成枚举值，保留旧 oneOf 的结果" $ do
    let values = [String "read", Number 2]
        expected = object ["enum" .= values, "description" .= String "模式"]
        annotations = defaultAnnotations{description = Just "模式"}
    enumOf values annotations `shouldBe` expected
    oneOf values annotations `shouldBe` expected

  it "说明简写保留现有约束，也可以给布尔模式加说明" $ do
    strDesc "路径" `shouldBe` object ["type" .= String "string", "description" .= String "路径"]
    withDescription "新说明" (str defaultStrOptions{strAnnotations = described, minLength = Just 1})
      `shouldBe` object ["type" .= String "string", "minLength" .= (1 :: Int), "description" .= String "新说明"]
    withDescription "允许" (Bool True) `shouldBe` object ["description" .= String "允许"]
    withDescription "拒绝" (Bool False) `shouldBe` object ["not" .= object [], "description" .= String "拒绝"]
    withDescription "错误值" Null `shouldBe` Null

  it "构造逐层校验的递归 Schema" $ do
    let tree =
          recursive
            "Tree"
            ( \self ->
                obj
                  [ ("name", Required (str defaultStrOptions))
                  , ("children", Required (arr self defaultArrOptions))
                  ]
                  defaultObjectOptions
            )
    tree
      `shouldBe` object
        [ "type" .= String "object"
        , "properties"
            .= object
              [ "name" .= object ["type" .= String "string"]
              , "children" .= object ["type" .= String "array", "items" .= object ["$ref" .= String "Tree"]]
              ]
        , "required" .= [String "name", String "children"]
        , "additionalProperties" .= False
        , "$id" .= String "Tree"
        ]

  it "递归 Schema 的内层收到对自身的引用" $ do
    recursive "Tree" (\self -> self) `shouldBe` object ["$ref" .= String "Tree", "$id" .= String "Tree"]
    recursive "Tree" (const (String "不是对象")) `shouldBe` object ["$id" .= String "Tree"]

  it "在同一个 Schema 里嵌套 id 不同的递归 Schema" $ do
    let tree =
          recursive
            "Tree"
            ( \self ->
                obj
                  [ ("name", Required (str defaultStrOptions))
                  , ("children", Required (arr self defaultArrOptions))
                  ]
                  defaultObjectOptions
            )
        list =
          recursive
            "List"
            ( \self ->
                obj
                  [ ("value", Required (num defaultNumberOptions))
                  , ("next", Required (nullable self defaultAnnotations))
                  ]
                  defaultObjectOptions
            )
    obj [("tree", Required tree), ("list", Optional list)] defaultObjectOptions
      `shouldBe` object
        [ "type" .= String "object"
        , "properties" .= object ["tree" .= tree, "list" .= list]
        , "required" .= [String "tree"]
        , "additionalProperties" .= False
        ]

  it "str 带长度界限、模式与格式" $ do
    str defaultStrOptions
      `shouldBe` object ["type" .= String "string"]
    str
      defaultStrOptions
        { minLength = Just 1
        , maxLength = Just 64
        , pattern = Just "^[a-z]+$"
        , format = Just "email"
        }
      `shouldBe` object
        [ "type" .= String "string"
        , "minLength" .= (1 :: Int)
        , "maxLength" .= (64 :: Int)
        , "pattern" .= String "^[a-z]+$"
        , "format" .= String "email"
        ]

  it "num 与 int 带上下界与倍数" $ do
    let options =
          defaultNumberOptions
            { minimum = Just 0
            , maximum = Just 10
            , exclusiveMinimum = Just (-0.5)
            , exclusiveMaximum = Just 10.5
            , multipleOf = Just 0.25
            }
        bounds =
          [ "minimum" .= (0 :: Int)
          , "maximum" .= (10 :: Int)
          , "exclusiveMinimum" .= (-0.5 :: Double)
          , "exclusiveMaximum" .= (10.5 :: Double)
          , "multipleOf" .= (0.25 :: Double)
          ]
    num options `shouldBe` object (["type" .= String "number"] <> bounds)
    int options `shouldBe` object (["type" .= String "integer"] <> bounds)
    num defaultNumberOptions `shouldBe` object ["type" .= String "number"]
    int defaultNumberOptions `shouldBe` object ["type" .= String "integer"]

  it "arr 带长度界限与元素是否唯一" $ do
    arr
      (str defaultStrOptions)
      defaultArrOptions{minItems = Just 1, maxItems = Just 3, uniqueItems = Just True}
      `shouldBe` object
        [ "type" .= String "array"
        , "items" .= object ["type" .= String "string"]
        , "minItems" .= (1 :: Int)
        , "maxItems" .= (3 :: Int)
        , "uniqueItems" .= True
        ]

  describe "obj" $ do
    it "没有必填属性时不写 required" $
      obj [("a", Optional (str defaultStrOptions))] defaultObjectOptions
        `shouldBe` object
          [ "type" .= String "object"
          , "properties" .= object ["a" .= object ["type" .= String "string"]]
          , "additionalProperties" .= False
          ]

    it "没有属性时" $
      obj [] defaultObjectOptions
        `shouldBe` object
          [ "type" .= String "object"
          , "properties" .= object []
          , "additionalProperties" .= False
          ]

    it "required 按给出属性的顺序列出必填者" $
      obj
        [ ("a", Optional (str defaultStrOptions))
        , ("b", Required (num defaultNumberOptions))
        , ("c", Required (bool defaultAnnotations))
        , ("d", Optional (bool defaultAnnotations))
        ]
        defaultObjectOptions
        `shouldBe` object
          [ "type" .= String "object"
          , "properties"
              .= object
                [ "a" .= object ["type" .= String "string"]
                , "b" .= object ["type" .= String "number"]
                , "c" .= object ["type" .= String "boolean"]
                , "d" .= object ["type" .= String "boolean"]
                ]
          , "required" .= [String "b", String "c"]
          , "additionalProperties" .= False
          ]

    it "open 为 Just False 与缺省相同，都写 additionalProperties: false" $ do
      let closed =
            object
              [ "type" .= String "object"
              , "properties" .= object []
              , "additionalProperties" .= False
              ]
      obj [] defaultObjectOptions{open = Just False} `shouldBe` closed
      obj [] defaultObjectOptions{open = Nothing} `shouldBe` closed

  it "opt 标记的属性不改变它的 Schema" $ do
    propertySchema (opt (String "a")) `shouldBe` String "a"
    opt (String "a") `shouldBe` Optional (String "a")
    propertySchema (Required (String "a")) `shouldBe` String "a"

  describe "注解" $ do
    let annotated =
          defaultAnnotations
            { title = Just "标题"
            , description = Just "说明"
            , examples = Just [String "a", Number 1]
            , deprecated = Just True
            , defaultValue = Just (String "a")
            }
        pairs =
          [ "title" .= String "标题"
          , "description" .= String "说明"
          , "examples" .= [String "a", Number 1]
          , "deprecated" .= True
          , "default" .= String "a"
          ]
        string = object ["type" .= String "string"]
        number = object ["type" .= String "number"]
    it "只带注解的构造器都写出注解，缺省时一个也不写" $ do
      let cases :: [(Text, Annotations -> Value, [Pair])]
          cases =
            [ ("bool", bool, ["type" .= String "boolean"])
            , ("nul", nul, ["type" .= String "null"])
            , ("unknown", unknown, [])
            , ("lit", lit (Number 3), ["const" .= Number 3])
            , ("oneOf", oneOf [String "a"], ["enum" .= [String "a"]])
            , ("union", union [string], ["anyOf" .= [string]])
            , ("nullable", nullable string, ["anyOf" .= [string, object ["type" .= String "null"]]])
            , ("tuple", tuple [string], ["type" .= String "array", "prefixItems" .= [string], "items" .= False, "minItems" .= (1 :: Int)])
            , ("mapOf", mapOf string, ["type" .= String "object", "additionalProperties" .= string])
            ]
      forM_ cases $ \(name, build, core) -> do
        (name, build annotated) `shouldBe` (name, object (core <> pairs))
        (name, build defaultAnnotations) `shouldBe` (name, object core)

    it "带约束的构造器在约束之外写出注解" $ do
      let cases :: [(Text, Value, [Pair])]
          cases =
            [
              ( "str"
              , str defaultStrOptions{strAnnotations = annotated, minLength = Just 1}
              , ["type" .= String "string", "minLength" .= (1 :: Int)]
              )
            ,
              ( "num"
              , num defaultNumberOptions{numberAnnotations = annotated, minimum = Just 1}
              , ["type" .= String "number", "minimum" .= (1 :: Int)]
              )
            ,
              ( "arr"
              , arr string defaultArrOptions{arrAnnotations = annotated, minItems = Just 1}
              , ["type" .= String "array", "items" .= string, "minItems" .= (1 :: Int)]
              )
            ,
              ( "obj"
              , obj [("a", Optional string)] defaultObjectOptions{objAnnotations = annotated}
              ,
                [ "type" .= String "object"
                , "properties" .= object ["a" .= string]
                , "additionalProperties" .= False
                ]
              )
            ]
      forM_ cases $ \(name, schema, core) -> do
        (name, schema) `shouldBe` (name, object (core <> pairs))
      num defaultNumberOptions `shouldBe` number

  it "选项记录可以比较" $ do
    defaultStrOptions{minLength = Just 1} `shouldNotBe` (defaultStrOptions :: StrOptions)
    defaultNumberOptions `shouldBe` defaultNumberOptions
    Required (object []) `shouldNotBe` (Optional (object []) :: Property)
 where
  described = defaultAnnotations{description = Just "File path"}
