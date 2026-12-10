{- | 修复模型发来的 JSON 文本里的字符串字面量，以及解析一次工具调用的完整参数。

对应上游 pi-ai 的 json-parse.ts 里的 repairJson 与 parseToolCallArguments。流式过程中的部分解析见
"Luwu.Ai.StreamingJson"。
-}
module Luwu.Ai.JsonRepair (
  repairJson,
  parseToolCallArguments,
) where

import Data.Aeson (Value (..), eitherDecodeStrictText)
import Data.Char (GeneralCategory (Space), generalCategory, intToDigit, isHexDigit, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.Json (JsonObject, emptyObject)
import Prelude

{- | 修复 JSON 文本里的字符串字面量：把字符串内的原始控制字符转义，把非法转义前的反斜杠加倍。
字符串之外的内容原样保留；没有闭合的字符串修到文本末尾为止。
-}
repairJson :: Text -> Text
repairJson = T.pack . outside . T.unpack
 where
  outside :: String -> String
  outside [] = []
  outside ('"' : rest) = '"' : inside rest
  outside (char : rest) = char : outside rest

  inside :: String -> String
  inside [] = []
  inside ('"' : rest) = '"' : outside rest
  inside ('\\' : rest) = case rest of
    -- 文本在反斜杠处用完。
    [] -> "\\\\"
    ('u' : afterU)
      | (hex, rest') <- splitAt 4 afterU
      , isHexQuad hex ->
          '\\' : 'u' : hex ++ inside rest'
    (next : rest')
      | next `elem` validEscapes -> ['\\', next] ++ inside rest'
      -- 非法转义：只加倍反斜杠，下一个字符照常处理。
      | otherwise -> "\\\\" ++ inside rest
  inside (char : rest)
    | isControl char = escapeControl char ++ inside rest
    | otherwise = char : inside rest

  isHexQuad :: String -> Bool
  isHexQuad hex = length hex == 4 && all isHexDigit hex

  validEscapes :: String
  validEscapes = "\"\\/bfnrt"

  isControl :: Char -> Bool
  isControl char = char <= '\x1f'

  escapeControl :: Char -> String
  escapeControl '\b' = "\\b"
  escapeControl '\f' = "\\f"
  escapeControl '\n' = "\\n"
  escapeControl '\r' = "\\r"
  escapeControl '\t' = "\\t"
  escapeControl char = "\\u00" ++ [intToDigit (ord char `div` 16), intToDigit (ord char `mod` 16)]

{- | 解析一次工具调用的完整参数。

空文本或全是空白得到空对象；合法的 JSON 对象得到它本身，字符串字面量先按 @repairJson@ 修复。不是对象
（数组、字符串、null 等）或解析失败时得到空对象和一段说明，供校验层报告给模型：错误信息、一个空行、
@Received arguments:@ 这一行、模型发来的原文。
-}
parseToolCallArguments :: Maybe Text -> (JsonObject, Maybe Text)
parseToolCallArguments Nothing = (emptyObject, Nothing)
parseToolCallArguments (Just text)
  | T.all isTrimSpace text = (emptyObject, Nothing)
  | otherwise = case parseJsonWithRepair text of
      Right (Object members) -> (members, Nothing)
      Right _ -> rejected "Tool arguments must be a JSON object"
      Left message -> rejected (T.pack message)
 where
  rejected message = (emptyObject, Just (message <> "\n\nReceived arguments:\n" <> text))

{- | 先按原文解析，失败时再按修复后的文本解析一次。修复没有改动文本时保留原来的错误，改动之后仍然解析
失败时报告修复后文本的错误，与上游的 parseJsonWithRepair 一致。
-}
parseJsonWithRepair :: Text -> Either String Value
parseJsonWithRepair text = case eitherDecodeStrictText text of
  Right value -> Right value
  Left message
    | repaired <- repairJson text
    , repaired /= text ->
        eitherDecodeStrictText repaired
    | otherwise -> Left message

{- | ECMAScript 的 @trim()@ 去掉的字符：制表符、换行类字符、空白分隔符（含不换行空格）与 BOM。上游用
@json.trim()@ 判断模型是否没有发参数，这里保持同一个集合，它比 Unicode 空白多出 BOM、少出 U+0085。
-}
isTrimSpace :: Char -> Bool
isTrimSpace char =
  char `elem` ['\t', '\n', '\v', '\f', '\r', '\x2028', '\x2029', '\xfeff']
    || generalCategory char == Space
