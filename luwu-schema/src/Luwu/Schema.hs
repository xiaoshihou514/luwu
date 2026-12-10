{- | JSON Schema 校验：把模式编译成纯函数校验器，解释失败，并把宽松的输入向模式靠拢。

这是 @earendil-works/pi-schema@ 的简化移植，服务于 luwu 对工具参数的校验。它覆盖工具参数模式
常用的关键字（类型、枚举、数值与字符串约束、对象与数组的关键字、组合关键字、本地的 @\\$ref@），
支持两版草案，并实现上游的强制转换规则；没有移植的部分与已知差异见仓库的 README。
-}
module Luwu.Schema (
  -- * 模式与选项
  module Luwu.Schema.Types,

  -- * 校验
  Validator,
  CoercingValidator,
  compile,
  compileCoercing,
  validatorOf,
  check,
  errors,
  validate,
  coerce,
  parse,

  -- * 格式
  standardFormats,

  -- * 构造器
  module Luwu.Schema.Builders,
) where

import Luwu.Schema.Builders
import Luwu.Schema.Formats (standardFormats)
import Luwu.Schema.Types
import Luwu.Schema.Validator
