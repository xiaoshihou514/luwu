{- | 对话记录规范化与重放的测试。

移植自上游 test/system-message-replay.test.ts 里测对话记录的用例，以及
test/transcript-tool-changes.test.ts 里直接测 utils/transcript.ts 的那一条；后一份文件里
其余用例测的是各提供方的传输层，不在此列。
-}
module Luwu.Ai.TranscriptSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.Text (Text)
import Luwu.Ai.Content (TextContent (..), mkText)
import Luwu.Ai.Message (
  Message (..),
  PlainMessage,
  SectionUpdates (..),
  SystemContent (..),
  SystemMessage (..),
  assistantMessage,
  userMessage,
 )
import Luwu.Ai.Model (Api (..), ProviderId (..))
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Tool (
  ConstrainedSampling (..),
  SamplingStrictness (..),
  Tool (..),
  ToolReference (..),
  declaration,
 )
import Luwu.Ai.Transcript (
  Context (..),
  HasSystemMessage (..),
  ToolStateChanges (..),
  TranscriptContext (messages),
  TranscriptToolSupport (..),
  TranscriptTools (..),
  collapseSystemMessages,
  createInitialSystemMessage,
  declarationsEqual,
  getCurrentSystemMessage,
  getCurrentSystemPrompt,
  getCurrentTools,
  getDeclaredTools,
  getInitialSystemMessage,
  getToolStateChanges,
  hasNonAdditiveToolChanges,
  normalizeContext,
  resolveTranscript,
  resolveTranscriptTools,
  toToolDeclaration,
  withoutInitialSystemMessage,
 )
import Test.Hspec

-- | 上游用例里的工具：没有参数，描述是 @"<name> tool"@。
tool :: Text -> Tool
tool name = declaration name (name <> " tool") (object ["type" .= String "object"])

-- | 同名工具换一段描述。
described :: Text -> Text -> Tool
described name description = (tool name){description = description}

-- | 参数 Schema 的三个键，各写成一对，便于按不同的键序拼出对象。
schemaType, schemaProperties, schemaRequired :: Pair
schemaType = "type" .= String "object"
schemaProperties = "properties" .= object ["q" .= String "string"]
schemaRequired = "required" .= [String "q"]

-- | 只有指令文本的系统消息：没有小节，也没有工具变化。
systemOf :: Int -> Text -> SystemMessage
systemOf at text =
  SystemMessage
    { systemContent = PromptText text
    , sections = Nothing
    , toolsAdded = Nothing
    , toolsRemoved = Nothing
    , timestamp = Timestamp at
    }

-- | 给系统消息加上小节更新，按给出的顺序；@Nothing@ 表示删除该小节。
withSections :: [(Text, Maybe Text)] -> SystemMessage -> SystemMessage
withSections updates message = message{sections = Just (SectionUpdates updates)}

-- 下面的辅助函数用记录模式取出系统消息的各字段再重新构造，而不用记录更新：@toolsAdded@ 与
-- @toolsRemoved@ 也是 'ToolStateChanges' 的字段名，记录更新只能靠按类型消歧（-Wambiguous-fields）。

-- | 给系统消息加上新增的工具。
adding :: [Tool] -> SystemMessage -> SystemMessage
adding added SystemMessage{systemContent = content, sections, toolsRemoved, timestamp} =
  SystemMessage{systemContent = content, sections, toolsAdded = Just added, toolsRemoved, timestamp}

-- | 给系统消息加上移除的工具，按名字。
removing :: [Text] -> SystemMessage -> SystemMessage
removing names SystemMessage{systemContent = content, sections, toolsAdded, timestamp} =
  SystemMessage
    { systemContent = content
    , sections
    , toolsAdded
    , toolsRemoved = Just (map ToolReference names)
    , timestamp
    }

-- | 文本内容的用户消息。
userOf :: Int -> Text -> PlainMessage
userOf at = userMessage (Timestamp at)

-- | 一句文本回复的助手消息。提供方与模型随便填一个，重放不读它们。
reply :: Int -> Text -> Message c
reply at text =
  MAssistant (assistantMessage (Timestamp at) (Api "test") (ProviderId "test") "test" [mkText text])

-- | 只有提示词、工具与对话记录这三项的请求上下文。
contextOf :: Maybe Text -> Maybe [Tool] -> [PlainMessage] -> Context
contextOf systemPrompt tools messages = Context{systemPrompt, tools, messages}

-- | 上游用例共用的开头消息：基础提示词，带小节 @a@、@b@ 与工具 @first@。
leading :: SystemMessage
leading =
  adding [tool "first"]
    . withSections [("a", Just "<a>1</a>"), ("b", Just "<b>1</b>")]
    $ systemOf 10 "base"

-- | 上游用例共用的中途更新：替换小节 @a@、删除 @b@、新增 @c@，把工具 @first@ 换成 @second@。
update :: SystemMessage
update =
  adding [tool "second"]
    . removing ["first"]
    . withSections [("a", Just "<a>2</a>"), ("b", Nothing), ("c", Just "<c>1</c>")]
    $ systemOf 14 ""

-- | 上游用例共用的对话记录：@leading@ 之后是一条用户消息、一句追加指令、一条助手消息与 @update@。
transcript :: TranscriptContext
transcript =
  normalizeContext
    Context
      { systemPrompt = Nothing
      , tools = Nothing
      , messages =
          [ MSystem leading
          , userOf 11 "hello"
          , MSystem (systemOf 12 "also do this")
          , reply 13 "ok"
          , MSystem update
          ]
      }

{- | 重放 @transcript@ 的结果：两段指令用空行拼接；小节 @a@ 原位替换、@b@ 已删除、@c@ 追加在末尾；
工具只剩 @second@；时间戳取第一条系统消息的。
-}
replayed :: SystemMessage
replayed =
  adding [tool "second"]
    . withSections [("a", Just "<a>2</a>"), ("c", Just "<c>1</c>")]
    $ systemOf 10 "base\n\nalso do this"

-- | 对话记录的测试。
spec :: Spec
spec = describe "对话记录" $ do
  describe "请求上下文" $ do
    it "提示词与工具都为空时不产生开头的系统消息，空的对话记录保持为空" $ do
      createInitialSystemMessage Nothing Nothing `shouldBe` Nothing
      createInitialSystemMessage (Just "") Nothing `shouldBe` Nothing
      createInitialSystemMessage Nothing (Just []) `shouldBe` Nothing
      createInitialSystemMessage (Just "") (Just []) `shouldBe` Nothing
    it "只有提示词时开头消息只带指令文本" $
      createInitialSystemMessage (Just "be brief") Nothing `shouldBe` Just (systemOf 0 "be brief")
    it "只有工具时开头消息的指令文本为空" $
      createInitialSystemMessage Nothing (Just [tool "a"])
        `shouldBe` Just (adding [tool "a"] (systemOf 0 ""))
    it "提示词与工具都有时开头消息两者都带" $
      createInitialSystemMessage (Just "be brief") (Just [tool "a"])
        `shouldBe` Just (adding [tool "a"] (systemOf 0 "be brief"))
    it "normalizeContext 把旧的提示词与工具字段折叠成开头的系统消息" $ do
      let messages = [userOf 1 "hi"]
          bare = normalizeContext (contextOf Nothing Nothing messages)
          empty = normalizeContext (contextOf (Just "") (Just []) messages)
          full = normalizeContext (contextOf (Just "be brief") (Just [tool "a"]) messages)
      bare.messages `shouldBe` messages
      empty.messages `shouldBe` messages
      full.messages `shouldBe` MSystem (adding [tool "a"] (systemOf 0 "be brief")) : messages
    it "normalizeContext 把提示词放在已有的系统消息之前" $
      (normalizeContext (contextOf (Just "extra") Nothing [MSystem (systemOf 5 "base")])).messages
        `shouldBe` [MSystem (systemOf 0 "extra"), MSystem (systemOf 5 "base")]

  describe "开头的系统消息" $ do
    it "第一条是系统消息时返回它，否则为 Nothing" $ do
      getInitialSystemMessage transcript.messages `shouldBe` Just leading
      getInitialSystemMessage [userOf 1 "hi", MSystem (systemOf 2 "late")] `shouldBe` Nothing
      getInitialSystemMessage ([] :: [PlainMessage]) `shouldBe` Nothing
    it "只去掉开头的系统消息，开头不是系统消息时原样返回" $ do
      let late = [userOf 1 "hi", MSystem (systemOf 2 "late")]
      withoutInitialSystemMessage (MSystem (systemOf 0 "base") : late) `shouldBe` late
      withoutInitialSystemMessage late `shouldBe` late

  describe "重放系统消息" $ do
    it "getCurrentTools 按声明顺序追加工具，跳过非系统消息" $ do
      getCurrentTools
        [ MSystem (adding [tool "first"] (systemOf 0 "base"))
        , userOf 1 "hello"
        , MSystem (adding [tool "second"] (systemOf 2 ""))
        , reply 3 "ok"
        ]
        `shouldBe` [tool "first", tool "second"]
      getCurrentTools [userOf 1 "hi"] `shouldBe` []
    it "getCurrentTools 按名字移除工具，其余工具保持原有顺序" $
      getCurrentTools
        [ MSystem (adding [tool "first", tool "second", tool "third"] (systemOf 0 ""))
        , MSystem (removing ["second"] (systemOf 1 ""))
        ]
        `shouldBe` [tool "first", tool "third"]
    it "getCurrentTools 同名重新声明时采用新定义，位置不变" $
      getCurrentTools
        [ MSystem (adding [tool "a", tool "b", tool "c"] (systemOf 0 ""))
        , MSystem (adding [described "b" "changed"] (systemOf 1 ""))
        ]
        `shouldBe` [tool "a", described "b" "changed", tool "c"]
    it "getCurrentTools 移除后再声明的工具排到末尾" $
      getCurrentTools
        [ MSystem (adding [tool "a", tool "b"] (systemOf 0 ""))
        , MSystem (removing ["a"] (systemOf 1 ""))
        , MSystem (adding [tool "a"] (systemOf 2 ""))
        ]
        `shouldBe` [tool "b", tool "a"]

    it "getCurrentSystemMessage 把指令、小节与工具重放成一条开头的消息" $ do
      getCurrentSystemMessage transcript.messages `shouldBe` Just replayed
      getCurrentSystemPrompt transcript.messages `shouldBe` "base\n\nalso do this\n\n<a>2</a>\n\n<c>1</c>"
    it "没有系统消息的对话记录重放为空" $ do
      let bare = normalizeContext (contextOf Nothing Nothing [userOf 1 "hi"])
      getCurrentSystemMessage bare.messages `shouldBe` Nothing
      getCurrentSystemPrompt bare.messages `shouldBe` ""
      collapseSystemMessages bare `shouldBe` bare
    it "开头不是系统消息时，中途的一条更新照样重放成提示词" $ do
      let patch =
            adding [tool "x"]
              . withSections [("preamble", Just "You are pi.")]
              $ systemOf 2 ""
          patched = normalizeContext (contextOf Nothing Nothing [userOf 1 "old session", MSystem patch])
      getCurrentSystemPrompt patched.messages `shouldBe` "You are pi."
      (collapseSystemMessages patched).messages `shouldBe` [MSystem patch, userOf 1 "old session"]
    it "getCurrentSystemMessage 替换小节时保持原位，删除后再出现则排到末尾" $ do
      let base = withSections [("a", Just "1"), ("b", Just "2")] (systemOf 0 "base")
      getCurrentSystemMessage
        [MSystem base, MSystem (withSections [("a", Just "9")] (systemOf 1 ""))]
        `shouldBe` Just (withSections [("a", Just "9"), ("b", Just "2")] (systemOf 0 "base"))
      getCurrentSystemMessage
        [ MSystem base
        , MSystem (withSections [("a", Nothing)] (systemOf 1 ""))
        , MSystem (withSections [("a", Just "3")] (systemOf 2 ""))
        ]
        `shouldBe` Just (withSections [("b", Just "2"), ("a", Just "3")] (systemOf 0 "base"))
    it "getCurrentSystemMessage 在小节全部删除后不再带小节，空的指令不参与拼接" $ do
      getCurrentSystemMessage
        [ MSystem (withSections [("a", Just "1")] (systemOf 0 "base"))
        , MSystem (withSections [("a", Nothing)] (systemOf 1 ""))
        ]
        `shouldBe` Just (systemOf 0 "base")
      getCurrentSystemMessage
        [MSystem (systemOf 0 ""), MSystem (systemOf 1 ""), MSystem (systemOf 2 "late")]
        `shouldBe` Just (systemOf 0 "late")
    it "getCurrentSystemMessage 把文本块按换行拼接成指令，带签名的块也一样" $ do
      let blocks = (systemOf 0 ""){systemContent = PromptBlocks [TextContent "line 1" Nothing, TextContent "line 2" (Just "sig")]}
      getCurrentSystemMessage [MSystem blocks, MSystem (systemOf 1 "more")]
        `shouldBe` Just (systemOf 0 "line 1\nline 2\n\nmore")
    it "collapseSystemMessages 只在重放出的开头消息之后保留非系统消息，再折叠一次结果不变" $ do
      let collapsed = collapseSystemMessages transcript
      collapsed.messages `shouldBe` [MSystem replayed, userOf 11 "hello", reply 13 "ok"]
      collapseSystemMessages collapsed `shouldBe` collapsed
    it "resolveTranscript 在模型接受中途系统消息时原样保留，否则折叠" $ do
      resolveTranscript True transcript `shouldBe` transcript
      resolveTranscript False transcript `shouldBe` collapseSystemMessages transcript

  describe "工具声明" $ do
    it "toToolDeclaration 原样给出名称、描述、参数与受限采样配置" $ do
      toToolDeclaration (tool "a") `shouldBe` tool "a"
      let sampled = (described "a" "sampled"){constrainedSampling = Just (JsonSchemaSampling Require)}
      toToolDeclaration sampled `shouldBe` sampled
    it "declarationsEqual 比较的是声明：描述不同或受限采样配置不同就不相等" $ do
      -- 上游多出的可执行字段与 undefined 的 constrainedSampling 在这里无处安放：Tool 只有四个字段，
      -- 没有受限采样配置就是 Nothing。
      declarationsEqual (tool "a") (tool "a") `shouldBe` True
      declarationsEqual (tool "a") (described "a" "changed") `shouldBe` False
      declarationsEqual (tool "a") ((tool "a"){constrainedSampling = Just SamplingDisabled})
        `shouldBe` False
    it "declarationsEqual 按结构比较，对象键的顺序无关" $ do
      let forward = (tool "a"){parameters = object [schemaType, schemaProperties, schemaRequired]}
          backward = (tool "a"){parameters = object [schemaRequired, schemaProperties, schemaType]}
          other = (tool "a"){parameters = object [schemaType, schemaRequired, ("properties" .= object ["q" .= String "integer"])]}
      -- 上游比较的是序列化后的字符串，键序不同就不相等；这里有意不同。
      declarationsEqual forward backward `shouldBe` True
      declarationsEqual forward other `shouldBe` False
    it "getToolStateChanges 把变了的定义算作先移除后新增" $ do
      getToolStateChanges [tool "a", tool "b"] [described "b" "changed", tool "c"]
        `shouldBe` ToolStateChanges
          { toolsAdded = [described "b" "changed", tool "c"]
          , toolsRemoved = map ToolReference ["a", "b"]
          }
      getToolStateChanges [tool "a"] [tool "a"]
        `shouldBe` ToolStateChanges{toolsAdded = [], toolsRemoved = []}
    it "getToolStateChanges 分别报告新增与移除，顺序沿用各自的输入" $ do
      -- a 被移除；b 的定义变了，两边都出现；c 没变，两边都不出现；d 是新增的。
      getToolStateChanges [tool "a", tool "b", tool "c"] [tool "d", described "b" "changed", tool "c"]
        `shouldBe` ToolStateChanges
          { toolsAdded = [tool "d", described "b" "changed"]
          , toolsRemoved = map ToolReference ["a", "b"]
          }
      getToolStateChanges [] [tool "a", tool "b"]
        `shouldBe` ToolStateChanges{toolsAdded = [tool "a", tool "b"], toolsRemoved = []}
      getToolStateChanges [tool "a", tool "b"] []
        `shouldBe` ToolStateChanges{toolsAdded = [], toolsRemoved = map ToolReference ["a", "b"]}
    it "getDeclaredTools 按首次声明的顺序给出全部定义，同名取最后一次，移除不影响" $ do
      getDeclaredTools
        [ MSystem (adding [tool "a", tool "b"] (systemOf 0 ""))
        , userOf 1 "hi"
        , MSystem (removing ["a"] (systemOf 1 ""))
        , MSystem (adding [described "b" "changed", tool "c"] (systemOf 2 ""))
        ]
        `shouldBe` [tool "a", described "b" "changed", tool "c"]
      getDeclaredTools [userOf 1 "hi"] `shouldBe` []

  describe "传输层能表达的工具变化" $ do
    it "hasNonAdditiveToolChanges 发现移除与同名重新声明" $ do
      hasNonAdditiveToolChanges transcript.messages `shouldBe` True
      let additive =
            [MSystem (adding [tool "a"] (systemOf 1 "")), MSystem (adding [tool "b"] (systemOf 2 ""))]
          redeclared =
            [MSystem (adding [tool "a"] (systemOf 1 "")), MSystem (adding [described "a" "changed"] (systemOf 2 ""))]
          sameAgain = [MSystem (adding [tool "a"] (systemOf 1 "")), MSystem (adding [tool "a"] (systemOf 2 ""))]
      hasNonAdditiveToolChanges additive `shouldBe` False
      hasNonAdditiveToolChanges redeclared `shouldBe` True
      -- 定义没变的重新声明同样算：只看名字，不看定义。
      hasNonAdditiveToolChanges sameAgain `shouldBe` True
      -- 移除一个从未声明过的名字也是移除。
      hasNonAdditiveToolChanges [MSystem (removing ["ghost"] (systemOf 1 ""))] `shouldBe` True
      hasNonAdditiveToolChanges [userOf 1 "hi"] `shouldBe` False
    it "resolveTranscriptTools 按传输层划分顶层工具的边界" $ do
      let baseTool = tool "base_tool"
          dropTool = tool "drop_tool"
          history =
            [ MSystem (adding [baseTool, dropTool] (systemOf 0 "base prompt"))
            , MSystem (removing ["drop_tool"] (systemOf 1 ""))
            , MSystem (adding [dropTool] (systemOf 2 ""))
            , MSystem (adding [described "late_tool" "x"] (systemOf 3 ""))
            , MSystem (adding [described "late_tool" "y"] (systemOf 4 ""))
            ]
      resolveTranscriptTools AdditionsOnly (take 2 history)
        `shouldBe` TranscriptTools{requestTools = [baseTool], foldedSystemMessages = 2}
      -- Kimi K3 会忽略一条被移除的工具在之后的工具消息里再次声明的工具，所以重新加回的 drop_tool 会移动边界；
      -- 它之后新声明的 late_tool 保持原位。
      resolveTranscriptTools AdditionsOnly (take 4 history)
        `shouldBe` TranscriptTools{requestTools = [baseTool, dropTool], foldedSystemMessages = 3}
      -- late_tool 的重新定义把边界移到它那条消息。
      resolveTranscriptTools AdditionsOnly history
        `shouldBe` TranscriptTools
          { requestTools = [baseTool, dropTool, described "late_tool" "y"]
          , foldedSystemMessages = 5
          }
      resolveTranscriptTools ChangesInPlace history
        `shouldBe` TranscriptTools{requestTools = [], foldedSystemMessages = 0}
      resolveTranscriptTools NoToolChanges history
        `shouldBe` TranscriptTools
          { requestTools = [baseTool, dropTool, described "late_tool" "y"]
          , foldedSystemMessages = 5
          }
    it "resolveTranscriptTools 在纯追加的历史里只折叠开头的系统消息" $ do
      let additive =
            [ MSystem (adding [tool "base_tool"] (systemOf 0 "base prompt"))
            , userOf 1 "before"
            , MSystem (adding [tool "late_tool"] (systemOf 2 "updated guidance"))
            ]
      resolveTranscriptTools AdditionsOnly additive
        `shouldBe` TranscriptTools{requestTools = [tool "base_tool"], foldedSystemMessages = 1}
      resolveTranscriptTools NoToolChanges additive
        `shouldBe` TranscriptTools{requestTools = [tool "base_tool", tool "late_tool"], foldedSystemMessages = 2}
      resolveTranscriptTools ChangesInPlace additive
        `shouldBe` TranscriptTools{requestTools = [], foldedSystemMessages = 0}
    it "resolveTranscriptTools 在开头不是系统消息时没有可折叠的前缀" $ do
      let late = [userOf 1 "old", MSystem (adding [tool "x"] (systemOf 2 ""))]
      resolveTranscriptTools AdditionsOnly late
        `shouldBe` TranscriptTools{requestTools = [], foldedSystemMessages = 0}
      resolveTranscriptTools NoToolChanges late
        `shouldBe` TranscriptTools{requestTools = [tool "x"], foldedSystemMessages = 1}
    it "resolveTranscriptTools 在没有系统消息时三种模式都不给出工具" $
      for_ [NoToolChanges, AdditionsOnly, ChangesInPlace] $ \support ->
        resolveTranscriptTools support [userOf 1 "hi"]
          `shouldBe` TranscriptTools{requestTools = [], foldedSystemMessages = 0}

  describe "自定义消息类型" $ do
    let base = adding [tool "first"] . withSections [("a", Just "<a>1</a>")] $ systemOf 10 "base"
        -- 自定义消息夹在系统消息之间。
        annotated =
          [ MSystem base
          , MCustom (Note "a side remark")
          , MSystem (systemOf 12 "also do this")
          , userMessage (Timestamp 13) "hello"
          , MCustom (Note "another remark")
          , MSystem (adding [tool "second"] . removing ["first"] $ systemOf 14 "")
          ]
        currentPrompt = "base\n\nalso do this\n\n<a>1</a>"
    it "Message c 的列表带着自定义消息也能直接重放，自定义条目原样跳过" $ do
      getInitialSystemMessage annotated `shouldBe` Just base
      getCurrentTools annotated `shouldBe` [tool "second"]
      getCurrentSystemMessage annotated
        `shouldBe` Just (adding [tool "second"] . withSections [("a", Just "<a>1</a>")] $ systemOf 10 "base\n\nalso do this")
      getCurrentSystemPrompt annotated `shouldBe` currentPrompt
      getDeclaredTools annotated `shouldBe` [tool "first", tool "second"]
      hasNonAdditiveToolChanges annotated `shouldBe` True
      resolveTranscriptTools AdditionsOnly annotated
        `shouldBe` TranscriptTools{requestTools = [tool "second"], foldedSystemMessages = 3}
    it "自定义消息排在最前面时不算开头的系统消息" $
      getInitialSystemMessage (MCustom (Note "first") : annotated) `shouldBe` Nothing
    it "自己给出 HasSystemMessage 实例的对话记录同样可以直接传入" $ do
      let entries =
            [ EntryNote "memo"
            , EntrySystem base
            , EntryPlain (userOf 13 "hello")
            , EntrySystem (systemOf 12 "also do this")
            , EntrySystem (adding [tool "second"] . removing ["first"] $ systemOf 14 "")
            ]
      getInitialSystemMessage entries `shouldBe` Nothing
      getCurrentSystemPrompt entries `shouldBe` currentPrompt
      getCurrentTools entries `shouldBe` [tool "second"]
      getDeclaredTools entries `shouldBe` [tool "first", tool "second"]
      hasNonAdditiveToolChanges entries `shouldBe` True

-- | 测试用的应用自定义消息：对话记录里一条带自定义角色的备注。
newtype Note = Note Text

{- | 自己给出实例的对话记录，对应上游"接受任何带 @role@ 的消息列表"的 @TranscriptMessages@：
系统消息、普通的非系统消息与自定义条目混在一起。
-}
data Entry
  = EntrySystem SystemMessage
  | EntryPlain PlainMessage
  | EntryNote Text

instance HasSystemMessage Entry where
  asSystemMessage (EntrySystem message) = Just message
  asSystemMessage _ = Nothing
