{- | 按工具的 JSON Schema 校验模型的工具调用参数。

上游（pi-ai 的 utils/validation.ts）先按模式强制转换参数（pi-schema 的 parse：模型常把数字写成
@"42"@、把单个值写成数组、给可缺省的字段填 @null@），再校验；失败时抛出带路径的说明。
这里把失败作为值返回。
-}
module Luwu.Ai.Validation (
  validateToolArguments,
  validationFailedMessage,
  formatValidationErrors,
  formatValidationPath,
  prettyJson,
) where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Vector qualified as Vector
import Luwu.Ai.Content (ToolCall (..))
import Luwu.Ai.Json (JsonValue)
import Luwu.Ai.Tool (Tool (..))
import Luwu.Schema (CoercingValidator, ParseResult (..), ValidationError (..), parse)
import Prelude

{- | 校验工具调用的参数：@Right@ 是强制转换之后、通过模式校验的参数；@Left@ 是给模型看的说明。

参数用哪个模式校验由调用方决定：它应当是用这个工具的参数模式编译出的校验器。
-}
validateToolArguments :: CoercingValidator -> Tool -> ToolCall -> Either Text JsonValue
validateToolArguments validator _tool toolCall
  | Just argumentsError <- toolCall.argumentsError =
      Left ("工具“" <> toolCall.toolCallName <> "”的参数解析失败：" <> argumentsError)
  | otherwise = case parse validator (Object toolCall.toolCallArguments) of
      Parsed value -> Right value
      Invalid errs -> Left (validationFailedMessage toolCall errs)

-- | 校验失败的说明：只列失败路径与原因，不回显模型已发出的参数。
validationFailedMessage :: ToolCall -> [ValidationError] -> Text
validationFailedMessage toolCall errs =
  "工具“"
    <> toolCall.toolCallName
    <> "”的参数校验失败：\n"
    <> formatValidationErrors errs

-- | 把各条校验错误排成一份带路径的清单。
formatValidationErrors :: [ValidationError] -> Text
formatValidationErrors errs =
  T.intercalate "\n" ["  - " <> formatValidationPath err.path <> "：" <> err.message | err <- errs]

{- | 把错误路径（JSON Pointer，@""@ 表示值本身）转成模型看到的点分路径：@/edits/0/oldText@ 变成
@edits.0.oldText@。
-}
formatValidationPath :: Text -> Text
formatValidationPath pointer
  | T.null pointer = "根值"
  | otherwise = T.intercalate "." (map unescape (T.splitOn "/" (T.drop 1 pointer)))
 where
  unescape = T.replace "~0" "~" . T.replace "~1" "/"

{- | 两空格缩进的 JSON（类似 JavaScript 的 @JSON.stringify(value, null, 2)@）。
对象的键按名字排序，数字的写法也可能略有不同（例如 @1.0@ 不会变成 @1@）。
-}
prettyJson :: Value -> Text
prettyJson = go ""
 where
  -- @indent@ 是当前层的缩进。
  go :: Text -> Value -> Text
  go indent value = case value of
    Array items
      | Vector.null items -> "[]"
      | otherwise -> "[" <> T.intercalate ", " (map (go indent) (Vector.toList items)) <> "]"
    Object members
      | null pairs -> "{}"
      | otherwise ->
          "{\n"
            <> T.intercalate
              ",\n"
              [ indent <> "  " <> encode (String (toText key)) <> ": " <> go (indent <> "  ") item
              | (key, item) <- pairs
              ]
            <> "\n"
            <> indent
            <> "}"
     where
      pairs = KeyMap.toList members
    other -> encode other
  encode = decodeUtf8 . LBS.toStrict . Aeson.encode
