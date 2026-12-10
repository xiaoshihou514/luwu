{- | 标准格式的检查函数，供 'Luwu.Schema.compile' 的 @formats@ 选项使用。

2020-12 定义的全部格式，外加 @url@ 与 @json-pointer-uri-fragment@（TypeBox 与 ajv-formats 也检查这两个）。
这里的实现是简化的：每个格式用一条正则判断，不做 @date@、@time@ 的取值范围检查；
@idn-email@、@idn-hostname@ 依赖的国际化域名规则没有移植，按普通电子邮件与主机名的形状检查。
-}
module Luwu.Schema.Formats (standardFormats) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Schema.Types (FormatCheck, FormatChecks)
import Text.Regex.TDFA (Regex, defaultCompOpt, defaultExecOpt, makeRegexOptsM, matchTest)
import Prelude

-- | 格式名到它的检查。
standardFormats :: FormatChecks
standardFormats =
  Map.fromList
    [ ("date-time", matches "^\\d{4}-\\d{2}-\\d{2}[Tt ]\\d{2}:\\d{2}:\\d{2}(?:\\.\\d+)?(?:[Zz]|[+-]\\d{2}:\\d{2})$")
    , ("date", matches "^\\d{4}-\\d{2}-\\d{2}$")
    , ("time", matches "^\\d{2}:\\d{2}:\\d{2}(?:\\.\\d+)?(?:[Zz]|[+-]\\d{2}:\\d{2})?$")
    , ("duration", matches durationPattern)
    , ("email", matches emailPattern)
    , ("idn-email", matches emailPattern)
    , ("hostname", matches hostnamePattern)
    , ("idn-hostname", matches hostnamePattern)
    , ("ipv4", matches ipv4Pattern)
    , ("ipv6", matches ipv6Pattern)
    , ("uri", matches uriPattern)
    , ("uri-reference", matches uriReferencePattern)
    , ("iri", matches uriPattern)
    , ("iri-reference", matches uriReferencePattern)
    , ("url", matches uriPattern)
    , ("uuid", matches "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$")
    , ("json-pointer", matches "^(?:/(?:[^~/]|~0|~1)*)*$")
    , ("relative-json-pointer", matches "^(?:0|[1-9][0-9]*)(?:#|(?:/(?:[^~/]|~0|~1)*)*)$")
    , ("json-pointer-uri-fragment", matches "^(?:%[0-9A-Fa-f]{2}|~[01]|/)*$")
    , ("uri-template", matches uriTemplatePattern)
    , ("regex", isRegex)
    ]

{- | 预先编译的正则。
| 预先编译的正则。
-}
matches :: Text -> FormatCheck
matches source value = not (T.null value) && matchTest (compiled source) value

compiled :: Text -> Regex
compiled source = case makeRegexOptsM defaultCompOpt defaultExecOpt (T.unpack source) :: Maybe Regex of
  Just regex -> regex
  Nothing -> error ("Luwu.Schema.Formats 里有一条无法编译的正则：" ++ T.unpack source)

-- | @regex@ 格式：字符串本身能作为正则编译。
isRegex :: FormatCheck
isRegex source = case makeRegexOptsM defaultCompOpt defaultExecOpt (T.unpack source) :: Maybe Regex of
  Just _ -> True
  Nothing -> False

durationPattern :: Text
durationPattern =
  "^P(\\d+Y)?(\\d+M)?(\\d+D)?(W(\\d+W)?)?(T(\\d+H)?(\\d+M)?(\\d+S)?(\\.\\d+)?(Z|([+-])(\\d{2}):(\\d{2}))?)?$"

emailPattern :: Text
emailPattern = "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$"

hostnamePattern :: Text
hostnamePattern =
  "^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?(\\.[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?)*\\.?$"

ipv4Pattern :: Text
ipv4Pattern = "^(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)(?:\\.(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)){3}$"

ipv6Pattern :: Text
ipv6Pattern =
  "^(([0-9a-fA-F]{1,4}:){7}[0-9a-fA-F]{1,4}|([0-9a-fA-F]{1,4}:){1,7}:|([0-9a-fA-F]{1,4}:){1,6}:[0-9a-fA-F]{1,4}|([0-9a-fA-F]{1,4}:){1,5}(:[0-9a-fA-F]{1,4}){1,2}|([0-9a-fA-F]{1,4}:){1,4}(:[0-9a-fA-F]{1,4}){1,3}|([0-9a-fA-F]{1,4}:){1,3}(:[0-9a-fA-F]{1,4}){1,4}|([0-9a-fA-F]{1,4}:){1,2}(:[0-9a-fA-F]{1,4}){1,5}|[0-9a-fA-F]{1,4}:((:[0-9a-fA-F]{1,4}){1,6})|:((:[0-9a-fA-F]{1,4}){1,7}|:)|fe80:(:[0-9a-fA-F]{0,4}){0,4}%[0-9a-zA-Z]+|::(ffff(:0{1,4})?:)?((25[0-5]|(2[0-4]|1?[0-9])?[0-9])\\.){3}(25[0-5]|(2[0-4]|1?[0-9])?[0-9])|([0-9a-fA-F]{1,4}:){1,4}:((25[0-5]|(2[0-4]|1?[0-9])?[0-9])\\.){3}(25[0-5]|(2[0-4]|1?[0-9])?[0-9]))$"

uriPattern :: Text
uriPattern = "^[a-zA-Z][a-zA-Z0-9+.-]*:\\S*$"

uriReferencePattern :: Text
uriReferencePattern = "^([a-zA-Z][a-zA-Z0-9+.-]*:)?(//[^/?#]*)?[^?#]*(\\?[^#]*)?(#.*)?$"

uriTemplatePattern :: Text
uriTemplatePattern = "^(?:[^\\x00-\\x20\\x7f\"'%<>\\\\^`{|}]|%[0-9A-Fa-f]{2}|\\{[+#./;?&=,!@|]?[\\w.%]*(?::[1-9]\\d{0,3}|\\*)?(?:,[\\w.%]*(?::[1-9]\\d{0,3}|\\*)?)*\\})*$"
