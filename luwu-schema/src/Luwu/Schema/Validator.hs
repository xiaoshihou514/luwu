-- | 编译好的校验器：检查一个值，解释失败，以及可选地把宽松的输入向模式靠拢。
module Luwu.Schema.Validator (
  -- * 校验器
  Validator,
  CoercingValidator,
  compile,
  compileCoercing,
  validatorOf,

  -- * 检查
  check,
  errors,
  validate,

  -- * 强制转换
  coerce,
  parse,
) where

import Data.Aeson (Value (..))
import Luwu.Schema.Coerce (coerceValue)
import Luwu.Schema.Engine (Engine (..), compileEngine)
import Luwu.Schema.Explain (accepts, explain)
import Luwu.Schema.Types (CompileError, CompileOptions, JsonSchema, ParseResult (..), ValidationError)
import Prelude

-- | 编译好的模式。只检查，不改变值。
newtype Validator = Validator Engine

-- | 'compileCoercing' 得到的校验器：在检查之外，还把宽松的输入向模式靠拢。
newtype CoercingValidator = CoercingValidator Validator

-- | 编译一份模式。模式残缺、@\\$ref@ 落空（选项要求报错时）或正则无法编译时返回 'CompileError'。
compile :: CompileOptions -> JsonSchema -> Either CompileError Validator
compile options schema = Validator <$> compileEngine options schema

-- | 编译一份模式，得到可以强制转换的校验器。
compileCoercing :: CompileOptions -> JsonSchema -> Either CompileError CoercingValidator
compileCoercing options schema = CoercingValidator <$> compile options schema

-- | 强制转换校验器里那个只做检查的校验器。
validatorOf :: CoercingValidator -> Validator
validatorOf (CoercingValidator validator) = validator

-- | 值是否有效。纯函数。
check :: Validator -> Value -> Bool
check (Validator engine) value = accepts engine engine.root value

-- | 值为什么无效：每一处失败的关键字一条；有效值为空。
errors :: Validator -> Value -> [ValidationError]
errors (Validator engine) value = explain engine engine.root value

-- | 值本身（有效时），或它的错误；不做转换。
validate :: Validator -> Value -> ParseResult Value
validate validator value
  | check validator value = Parsed value
  | otherwise = Invalid (errors validator value)

{- | 值向模式靠拢之后的结果：数字字符串变成数，单个值变成数组，可缺省的 @null@ 被丢弃。
无法转换的值原样保留。
-}
coerce :: CoercingValidator -> Value -> Value
coerce (CoercingValidator (Validator engine)) value = coerceValue engine engine.root value

-- | 先强制转换，再检查。
parse :: CoercingValidator -> Value -> ParseResult Value
parse coercing value = validate (validatorOf coercing) (coerce coercing value)
