module Luwu.Ai.StreamingJsonSpec (spec) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_)
import Data.Aeson (Value (..), decodeStrictText)
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Either (isRight)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.StreamingJson
import Luwu.Ai.Time (Milliseconds (..), monotonicMilliseconds)
import Test.Hspec

-- | 从 JSON 文本读取一个值；测试里的文本都是合法的 JSON。
json :: Text -> Value
json text = fromJust (decodeStrictText text)

-- | 按 @size@ 把文本切成片。
chunksOf :: Int -> Text -> [Text]
chunksOf size text
  | T.null text = []
  | otherwise = T.take size text : chunksOf size (T.drop size text)

-- | 把文本按给定大小的片依次喂给解析器，返回每片之后的快照。
snapshotsAt :: Int -> Text -> [Maybe Value]
snapshotsAt size text = go newStreamingJsonParser (chunksOf size text)
 where
  go _ [] = []
  go parser (chunk : rest) =
    let parser' = appendText chunk parser
     in snapshotOf parser' : go parser' rest

-- | 最后一片之后的快照。
finalSnapshotAt :: Int -> Text -> Maybe Value
finalSnapshotAt size text = case reverse (snapshotsAt size text) of
  (lastSnapshot : _) -> lastSnapshot
  [] -> Nothing

-- | 在从 1 到文本长度的每一种片的大小下都成立。
atEveryChunkSize :: Text -> (Maybe Value -> Expectation) -> Expectation
atEveryChunkSize text assertion = forM_ [1 .. T.length text] (assertion . (`finalSnapshotAt` text))

-- | 最后的快照正是这段 JSON 的值。
yields :: Maybe Value -> Text -> Expectation
snapshot `yields` text = snapshot `shouldBe` Just (json text)

-- | 一个对象值里某个键的值。
memberOf :: Text -> Value -> Maybe Value
memberOf name (Object members) = KeyMap.lookup (fromText name) members
memberOf _ _ = Nothing

spec :: Spec
spec = do
  describe "增量解析" $ do
    it "完整的文档读完后与一次性解析完全一致，与分片方式无关" $ do
      let text = "{\"a\":[1,2.5,\"x\",true,null],\"b\":{\"c\":{}},\"d\":\"caf\\u00e9 \\n\",\"e\":\"\"}"
      atEveryChunkSize text (`shouldBe` decodeStrictText text)

    it "未结束的字符串显示已读到的字符；未结束的转义先扣住" $ do
      finalSnapshotAt 3 "{\"a\":1,\"b\":\"ab" `yields` "{\"a\":1,\"b\":\"ab\"}"
      finalSnapshotAt 2 "{\"a\":1,\"b\":\"ab\\u00" `yields` "{\"a\":1,\"b\":\"ab\"}"
      finalSnapshotAt 5 "{\"a\":\"caf\\u00e9 \\u" `yields` "{\"a\":\"caf\\u00e9 \"}"

    it "未结束的容器显示已读到的成员与元素" $ do
      finalSnapshotAt 1 "[1,2,3" `yields` "[1,2,3]"
      finalSnapshotAt 2 "{\"a\":{\"b\":1},\"c\":[{\"d\":2" `yields` "{\"a\":{\"b\":1},\"c\":[{\"d\":2}]}"

    it "未结束的字面量是前缀时显示其值；没有数字的指数被忽略" $ do
      finalSnapshotAt 2 "{\"a\":tr" `yields` "{\"a\":true}"
      finalSnapshotAt 3 "{\"a\":nu" `yields` "{\"a\":null}"
      finalSnapshotAt 2 "{\"a\":123" `yields` "{\"a\":123}"
      finalSnapshotAt 2 "{\"a\":1.5e" `yields` "{\"a\":1.5}"

    it "容忍缺失的逗号与冒号，丢弃根值之后的文本与容器外的闭合符" $ do
      finalSnapshotAt 1 "{\"a\" 1 \"b\" 2}" `yields` "{\"a\":1,\"b\":2}"
      finalSnapshotAt 2 "{\"a\":1 \"b\":2}" `yields` "{\"a\":1,\"b\":2}"
      finalSnapshotAt 1 "{\"a\":1} [2,3]" `yields` "{\"a\":1}"
      finalSnapshotAt 1 "]}" `shouldBe` Nothing

    it "重复的键保留最后的值" $
      finalSnapshotAt 1 "{\"a\":1,\"a\":2}" `yields` "{\"a\":2}"

    it "非法的转义保持字面文本，原始控制字符保留" $ do
      finalSnapshotAt 1 "{\"text\":\"\\url{x}\"}" `yields` "{\"text\":\"\\\\url{x}\"}"
      finalSnapshotAt 1 "{\"a\":\"x\ty\"}" `yields` "{\"a\":\"x\\ty\"}"

    it "残缺的文本从不抛异常，快照是普通的 JSON 值" $
      forM_ corruptTexts $ \text ->
        forM_ [1 .. 7] $ \size -> do
          outcome <- try (evaluate (force (snapshotsAt size text))) :: IO (Either SomeException [Maybe Value])
          outcome `shouldSatisfy` isRight

  describe "代价" $ do
    it "很长的字符串字段线性读入，预览不落后于已读的文本" $ do
      let content = T.replicate 20000 "line \"quoted\" \\ end\n"
          text = "{\"path\":\"a.ts\",\"content\":\"" <> T.replace "\"" "\\\"" content <> "\"}"
          snapshots = snapshotsAt 32 text
          -- 每 500 片看一次预览的长度。
          previews =
            [ T.length (stringOf preview)
            | (index, Just snapshot) <- zip [0 :: Int ..] snapshots
            , index `mod` 500 == 0
            , Just preview <- [memberOf "content" snapshot]
            ]
          finalContent = stringOf <$> (last snapshots >>= memberOf "content")
          stringOf (String string) = string
          stringOf _ = T.empty
      started <- monotonicMilliseconds
      -- 预览是最终内容的前缀，且长度不减。
      previews `shouldSatisfy` \sizes -> and (zipWith (<=) sizes (drop 1 sizes))
      forM_ previews $ \size -> T.take size content `shouldSatisfy` (`T.isPrefixOf` content)
      (T.length <$> finalContent) `shouldBe` Just (T.length content)
      finalContent `shouldSatisfy` (== Just content)
      elapsed <- monotonicMilliseconds
      (elapsed - started) `shouldSatisfy` (< Milliseconds 10000)

  describe "工具参数流" $ do
    it "边读边显示部分参数，结束时对完整文本做一次完整的解析" $ do
      let (stream, partial) = appendArguments "{\"path\":\"a.ts\",\"content\":\"hel" newToolCallArgumentsStream
      Object partial `shouldBe` json "{\"path\":\"a.ts\",\"content\":\"hel\"}"
      let (stream', _) = appendArguments "lo\"}" stream
      finishArguments stream' `shouldBe` (argumentsOf (json "{\"path\":\"a.ts\",\"content\":\"hello\"}"), Nothing)

    it "非对象的根值显示为还没有参数" $ do
      KeyMap.null (snd (appendArguments "[1,2" newToolCallArgumentsStream)) `shouldBe` True
      KeyMap.null (snd (appendArguments "\"str" newToolCallArgumentsStream)) `shouldBe` True

    it "replaceArguments：接续已有文本时返回缺的那一片，否则从头开始" $ do
      let (stream, _) = appendArguments "{\"a\":1" newToolCallArgumentsStream
          (delta, stream', partial) = replaceArguments "{\"a\":1,\"b\":2}" stream
      delta `shouldBe` Just ",\"b\":2}"
      Object partial `shouldBe` json "{\"a\":1,\"b\":2}"
      let (delta', _, partial') = replaceArguments "[1]" stream'
      delta' `shouldBe` Nothing
      KeyMap.null partial' `shouldBe` True

-- | 一个对象值的成员。
argumentsOf :: Value -> KeyMap Value
argumentsOf (Object members) = members
argumentsOf _ = KeyMap.empty

-- | 各种残缺与损坏的文本。
corruptTexts :: [Text]
corruptTexts =
  [ "{"
  , "["
  , "\""
  , "{[}"
  , "{\"a\":"
  , "}"
  , "{}}"
  , "[,"
  , "\"\\"
  , "{\"a\":\"\\u"
  , "tru"
  , "-"
  , "{\"a\":1e"
  , "{}"
  , "{\"a\":[1,{\"b\":tru"
  ]
