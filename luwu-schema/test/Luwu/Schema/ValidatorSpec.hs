module Luwu.Schema.ValidatorSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO)
import Data.Aeson (Value (..), decodeStrictText)
import Data.Either (isLeft)
import Data.List (sort)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Luwu.Schema
import Test.Hspec

-- | 从 Either 里取值；Left 让用例失败并中止。
orFail :: (Show e) => Either e a -> IO a
orFail = either (throwIO . ErrorCall . show) pure

-- | 从 JSON 文本读取一个值；测试里的文本都是合法的 JSON。
json :: Text -> Value
json text = fromJust (decodeStrictText text)

-- | 用缺省选项编译一个模式；编译失败让用例失败。
compiled :: Text -> IO Validator
compiled text = orFail (compile defaultCompileOptions (json text))

-- | 用工具参数所用的选项编译：标准格式检查，落空的引用只让它所在之处失败。
coercing :: Text -> IO CoercingValidator
coercing text =
  orFail
    ( compileCoercing
        defaultCompileOptions{formats = standardFormats, unresolvedRefs = RejectUnresolved}
        (json text)
    )

-- | 模式对值的全部错误，按位置排序。
errorsOf :: Validator -> Text -> [(Text, Text, Text)]
errorsOf validator value = sort [(err.path, err.keyword, err.message) | err <- errors validator (json value)]

-- | 带格式检查的选项。
withFormats :: CompileOptions
withFormats = defaultCompileOptions{formats = standardFormats}

readSchema :: Text
readSchema =
  "{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\",\"minLength\":1},\"offset\":{\"type\":\"integer\",\"minimum\":1},\
  \\"mode\":{\"enum\":[\"text\",\"binary\"]}},\"required\":[\"path\",\"mode\"],\"additionalProperties\":false}"

spec :: Spec
spec = do
  describe "compile" $ do
    it "接受对象与布尔模式" $ do
      validator <- compiled "{\"type\":\"integer\"}"
      check validator (json "3") `shouldBe` True
      validatorFalse <- compiled "false"
      check validatorFalse (json "3") `shouldBe` False

    it "子模式位置上不是对象或布尔时编译失败" $
      either (Just . compileErrorMessage) (const Nothing) (compile defaultCompileOptions (json "{\"properties\":{\"a\":5}}"))
        `shouldBe` Just "模式必须是对象或布尔值，实际为 5"

    it "无法编译的正则让编译失败" $
      isLeft (compile defaultCompileOptions (json "{\"pattern\":\"a(?=b)\"}")) `shouldBe` True

  describe "check 与 errors" $ do
    it "README 的例子：缺字段、下界与多余字段各报一条" $ do
      validator <- compiled readSchema
      errorsOf validator "{\"offset\":0,\"extra\":true}"
        `shouldBe` [ ("/extra", "additionalProperties", "不允许此字段")
                   , ("/mode", "required", "缺少必填字段")
                   , ("/offset", "minimum", "数值不能小于 1")
                   , ("/path", "required", "缺少必填字段")
                   ]
      check validator (json "{\"path\":\"a.txt\",\"mode\":\"text\",\"offset\":3}") `shouldBe` True

    it "类型不符时报告期望的类型与实际的类型" $ do
      validator <- compiled "{\"type\":\"integer\"}"
      errorsOf validator "\"3\"" `shouldBe` [("", "type", "需要整数，实际为字符串")]
      check validator (json "3.0") `shouldBe` True
      check validator (json "3.5") `shouldBe` False

    it "类型数组接受其中任何一种；整数也是数" $ do
      validator <- compiled "{\"type\":[\"string\",\"null\"]}"
      check validator (json "null") `shouldBe` True
      check validator (json "\"x\"") `shouldBe` True
      check validator (json "1") `shouldBe` False
      validatorNumber <- compiled "{\"type\":\"number\"}"
      check validatorNumber (json "1") `shouldBe` True

    it "enum 与 const 按 JSON 语义比较" $ do
      validator <- compiled "{\"enum\":[1,\"a\"]}"
      check validator (json "1.0") `shouldBe` True
      check validator (json "\"a\"") `shouldBe` True
      check validator (json "2") `shouldBe` False
      validatorConstant <- compiled "{\"const\":{\"a\":[1,2]}}"
      check validatorConstant (json "{\"a\":[1.0,2.0]}") `shouldBe` True
      check validatorConstant (json "{}") `shouldBe` False

    it "数值的上下界、排他上下界与整除" $ do
      validator <- compiled "{\"minimum\":1,\"maximum\":10,\"exclusiveMaximum\":10,\"multipleOf\":3}"
      check validator (json "3") `shouldBe` True
      check validator (json "10") `shouldBe` False
      check validator (json "0") `shouldBe` False
      check validator (json "4") `shouldBe` False
      validatorDoubles <- compiled "{\"multipleOf\":0.01}"
      check validatorDoubles (json "0.3") `shouldBe` True

    it "draft 7 的排他上下界是布尔" $ do
      validator <-
        orFail
          (compile defaultCompileOptions{draft = Draft7} (json "{\"minimum\":1,\"exclusiveMinimum\":true}"))
      check validator (json "1") `shouldBe` False
      check validator (json "2") `shouldBe` True

    it "字符串长度按码点计" $ do
      validator <- compiled "{\"minLength\":2,\"maxLength\":3}"
      check validator (json "\"日本\"") `shouldBe` True
      check validator (json "\"日\"") `shouldBe` False
      check validator (json "\"日本語\"") `shouldBe` True
      check validator (json "\"abcd\"") `shouldBe` False

    it "pattern 是搜索，不是整串匹配" $ do
      validator <- compiled "{\"pattern\":\"b+\"}"
      check validator (json "\"abbbc\"") `shouldBe` True
      check validator (json "\"ac\"") `shouldBe` False

    it "format 没有登记检查时只是注解" $ do
      validator <- compiled "{\"format\":\"email\"}"
      check validator (json "\"not an email\"") `shouldBe` True
      validatorFormats <-
        orFail (compile withFormats (json "{\"format\":\"email\"}"))
      check validatorFormats (json "\"a@b.co\"") `shouldBe` True
      check validatorFormats (json "\"not an email\"") `shouldBe` False

    it "数组的 items、prefixItems、长度、唯一与 contains" $ do
      validator <- compiled "{\"items\":{\"type\":\"integer\"},\"minItems\":1,\"uniqueItems\":true}"
      check validator (json "[1,2]") `shouldBe` True
      check validator (json "[]") `shouldBe` False
      check validator (json "[1,1]") `shouldBe` False
      check validator (json "[1,\"a\"]") `shouldBe` False
      validatorTuple <- compiled "{\"prefixItems\":[{\"type\":\"integer\"},{\"type\":\"string\"}],\"items\":false}"
      check validatorTuple (json "[1,\"a\"]") `shouldBe` True
      check validatorTuple (json "[1,\"a\",\"extra\"]") `shouldBe` False
      validatorContains <- compiled "{\"contains\":{\"const\":2},\"minContains\":2}"
      check validatorContains (json "[2,2]") `shouldBe` True
      check validatorContains (json "[2]") `shouldBe` False

    it "draft 7 的 items 数组形式与 additionalItems" $ do
      validator <-
        orFail
          ( compile
              defaultCompileOptions{draft = Draft7}
              (json "{\"items\":[{\"type\":\"integer\"},{\"type\":\"string\"}],\"additionalItems\":false}")
          )
      check validator (json "[1,\"a\"]") `shouldBe` True
      check validator (json "[1,\"a\",3]") `shouldBe` False

    it "对象的 patternProperties、propertyNames 与依赖" $ do
      validator <- compiled "{\"patternProperties\":{\"^x-\":{\"type\":\"integer\"}}}"
      check validator (json "{\"x-a\":1}") `shouldBe` True
      check validator (json "{\"x-a\":\"1\"}") `shouldBe` False
      check validator (json "{\"y\":\"anything\"}") `shouldBe` True
      validatorNames <- compiled "{\"propertyNames\":{\"pattern\":\"^[a-z]+$\"},\"minProperties\":1,\"maxProperties\":2}"
      check validatorNames (json "{\"abc\":1}") `shouldBe` True
      check validatorNames (json "{\"abc\":1,\"d\":2,\"e\":3}") `shouldBe` False
      check validatorNames (json "{\"Abc\":1}") `shouldBe` False
      validatorDependent <- compiled "{\"dependentRequired\":{\"a\":[\"b\"]},\"dependentSchemas\":{\"a\":{\"required\":[\"c\"]}}}"
      check validatorDependent (json "{\"b\":1}") `shouldBe` True
      check validatorDependent (json "{\"a\":1}") `shouldBe` False
      check validatorDependent (json "{\"a\":1,\"b\":2,\"c\":3}") `shouldBe` True

    it "draft 7 的 dependencies：数组是必需属性，对象是子模式" $ do
      validator <-
        orFail
          (compile draft7Options (json "{\"dependencies\":{\"a\":[\"b\"],\"c\":{\"required\":[\"d\"]}}}"))
      check validator (json "{}") `shouldBe` True
      check validator (json "{\"a\":1}") `shouldBe` False
      check validator (json "{\"c\":1}") `shouldBe` False
      check validator (json "{\"c\":1,\"d\":2}") `shouldBe` True

    it "unevaluatedProperties 只约束没有被任何关键字求值过的属性" $ do
      validator <- compiled "{\"properties\":{\"a\":{}},\"unevaluatedProperties\":false}"
      check validator (json "{\"a\":1}") `shouldBe` True
      check validator (json "{\"b\":1}") `shouldBe` False
      validatorAllOf <- compiled "{\"allOf\":[{\"properties\":{\"a\":{}}}],\"unevaluatedProperties\":false}"
      check validatorAllOf (json "{\"a\":1}") `shouldBe` True

    it "组合关键字" $ do
      validatorAllOf <- compiled "{\"allOf\":[{\"type\":\"integer\"},{\"minimum\":2}]}"
      check validatorAllOf (json "3") `shouldBe` True
      check validatorAllOf (json "1") `shouldBe` False
      validatorAnyOf <- compiled "{\"anyOf\":[{\"type\":\"integer\"},{\"type\":\"string\"}]}"
      check validatorAnyOf (json "\"a\"") `shouldBe` True
      check validatorAnyOf (json "true") `shouldBe` False
      validatorOneOf <- compiled "{\"oneOf\":[{\"type\":\"integer\"},{\"minimum\":2}]}"
      check validatorOneOf (json "3") `shouldBe` False
      check validatorOneOf (json "1") `shouldBe` True
      validatorNot <- compiled "{\"not\":{\"type\":\"string\"}}"
      check validatorNot (json "\"a\"") `shouldBe` False
      validatorIf <- compiled "{\"if\":{\"type\":\"integer\"},\"then\":{\"minimum\":2},\"else\":{\"type\":\"string\"}}"
      check validatorIf (json "1") `shouldBe` False
      check validatorIf (json "3") `shouldBe` True
      check validatorIf (json "\"a\"") `shouldBe` True
      check validatorIf (json "true") `shouldBe` False

    it "$ref：本地指针、锚点、递归" $ do
      validator <-
        compiled "{\"properties\":{\"a\":{\"$ref\":\"#/$defs/x\"}},\"$defs\":{\"x\":{\"type\":\"integer\"}}}"
      check validator (json "{\"a\":1}") `shouldBe` True
      check validator (json "{\"a\":\"1\"}") `shouldBe` False
      validatorAnchor <-
        compiled "{\"properties\":{\"a\":{\"$anchor\":\"pos\",\"type\":\"integer\"},\"b\":{\"$ref\":\"#pos\"}}}"
      check validatorAnchor (json "{\"a\":1,\"b\":2}") `shouldBe` True
      check validatorAnchor (json "{\"a\":1,\"b\":\"2\"}") `shouldBe` False
      validatorTree <-
        compiled "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"children\":{\"type\":\"array\",\"items\":{\"$ref\":\"#\"}}},\"required\":[\"name\"]}"
      check validatorTree (json "{\"name\":\"a\",\"children\":[{\"name\":\"b\"}]}") `shouldBe` True
      check validatorTree (json "{\"name\":\"a\",\"children\":[{\"children\":[]}]}") `shouldBe` False

    it "落空的 $ref：缺省让编译失败，RejectUnresolved 只让它所在之处失败" $ do
      let reason = "无法解析 $ref “#/nope”：找不到位置“#/nope”"
      either (Just . compileErrorMessage) (const Nothing) (compile defaultCompileOptions (json "{\"$ref\":\"#/nope\"}"))
        `shouldBe` Just reason
      validator <-
        orFail
          (compile defaultCompileOptions{unresolvedRefs = RejectUnresolved} (json "{\"type\":\"object\",\"properties\":{\"a\":{\"$ref\":\"#/nope\"}}}"))
      check validator (json "{\"b\":1}") `shouldBe` True
      errorsOf validator "{\"a\":1}" `shouldBe` [("/a", "$ref", reason)]

  describe "coerce 与 parse" $ do
    it "README 的例子：数字字符串转成数；转不了的留在原地并报告" $ do
      validator <- coercing readSchema
      coerce validator (json "{\"path\":\"a.txt\",\"offset\":\"10\",\"mode\":\"text\"}")
        `shouldBe` json "{\"path\":\"a.txt\",\"offset\":10,\"mode\":\"text\"}"
      case parse validator (json "{\"path\":\"a.txt\",\"offset\":\"ten\",\"mode\":\"text\"}") of
        Invalid errs -> sort (map (\err -> err.path) errs) `shouldBe` ["/offset"]
        Parsed value -> expectationFailure ("期望校验失败，实际通过：" ++ show value)

    it "可缺省属性里的 null 被丢弃；必需的不丢" $ do
      -- 模式不接受 null：枚举的两个成员都不是 null 能转换成的。
      validator <- coercing "{\"properties\":{\"a\":{\"enum\":[\"x\",\"y\"]}}}"
      coerce validator (json "{\"a\":null}") `shouldBe` json "{}"
      validatorRequired <- coercing "{\"properties\":{\"a\":{\"enum\":[\"x\",\"y\"]}},\"required\":[\"a\"]}"
      coerce validatorRequired (json "{\"a\":null}") `shouldBe` json "{\"a\":null}"

    it "必需的字符串属性里的 null 转成字符串，而不是被丢弃" $ do
      validator <- coercing "{\"properties\":{\"a\":{\"type\":\"string\"}},\"required\":[\"a\"]}"
      coerce validator (json "{\"a\":null}") `shouldBe` json "{\"a\":\"null\"}"

    it "各类型的原始转换" $ do
      let converts schema value expected = do
            validator <- coercing schema
            coerce validator (json value) `shouldBe` json expected
      converts "{\"type\":\"string\"}" "42" "\"42\""
      converts "{\"type\":\"string\"}" "true" "\"true\""
      converts "{\"type\":\"string\"}" "null" "\"null\""
      converts "{\"type\":\"number\"}" "\"\"" "0"
      converts "{\"type\":\"number\"}" "\"3.5\"" "3.5"
      converts "{\"type\":\"number\"}" "\"false\"" "0"
      converts "{\"type\":\"number\"}" "null" "0"
      converts "{\"type\":\"integer\"}" "\"3.9\"" "3"
      converts "{\"type\":\"integer\"}" "-2.5" "-2"
      converts "{\"type\":\"boolean\"}" "\"TRUE\"" "true"
      converts "{\"type\":\"boolean\"}" "\"0\"" "false"
      converts "{\"type\":\"boolean\"}" "1" "true"
      converts "{\"type\":\"boolean\"}" "null" "false"
      converts "{\"type\":\"null\"}" "\"undefined\"" "null"
      converts "{\"type\":\"null\"}" "false" "null"
      converts "{\"type\":\"number\"}" "\"abc\"" "\"abc\""

    it "数组：单个值包装成数组并转换各项；元组形式不包装" $ do
      validator <- coercing "{\"type\":\"array\",\"items\":{\"type\":\"integer\"}}"
      coerce validator (json "\"3\"") `shouldBe` json "[3]"
      coerce validator (json "[\"1\",2]") `shouldBe` json "[1,2]"
      validatorTuple <- coercing "{\"prefixItems\":[{\"type\":\"integer\"}]}"
      coerce validatorTuple (json "\"3\"") `shouldBe` json "\"3\""
      coerce validatorTuple (json "[\"3\"]") `shouldBe` json "[3]"

    it "对象：各属性按自己的模式转换" $ do
      validator <- coercing "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"integer\"}},\"additionalProperties\":{\"type\":\"boolean\"}}"
      coerce validator (json "{\"a\":\"2\",\"b\":\"true\",\"c\":1,\"d\":5}")
        `shouldBe` json "{\"a\":2,\"b\":true,\"c\":true,\"d\":5}"

    it "const 与 enum 取值能转换成的那个成员；anyOf 优先保留已被接受的值" $ do
      validatorConstant <- coercing "{\"const\":\"1\"}"
      coerce validatorConstant (json "1") `shouldBe` json "\"1\""
      coerce validatorConstant (json "2") `shouldBe` json "2"
      validatorEnum <- coercing "{\"enum\":[10,20]}"
      coerce validatorEnum (json "\"20\"") `shouldBe` json "20"
      validatorAny <- coercing "{\"anyOf\":[{\"type\":\"integer\"},{\"type\":\"string\"}]}"
      coerce validatorAny (json "\"kept\"") `shouldBe` json "\"kept\""
      -- 没有分支接受时取第一个分支（整数）的转换结果。
      coerce validatorAny (json "true") `shouldBe` json "1"

    it "类型数组：值已是其中一种类型时不变，否则按数组顺序做原始转换" $ do
      validator <- coercing "{\"type\":[\"integer\",\"null\"]}"
      coerce validator (json "null") `shouldBe` json "null"
      coerce validator (json "\"5\"") `shouldBe` json "5"
      validatorNullFirst <- coercing "{\"type\":[\"null\",\"integer\"]}"
      coerce validatorNullFirst (json "\"\"") `shouldBe` json "null"
      validatorAny <- coercing "{}"
      coerce validatorAny (json "{\"untouched\":[1,2]}") `shouldBe` json "{\"untouched\":[1,2]}"

-- | draft 7 的缺省选项。
draft7Options :: CompileOptions
draft7Options = defaultCompileOptions{draft = Draft7}
