{- | 对话记录的规范化与重放。

一次请求的提示词与工具声明都由对话记录里的系统消息携带：开头那条是基础提示词，之后的系统消息
追加指令、按名字替换提示词小节、增删工具。面向提供方的函数需要把这份记录折叠成接口能接受的形式，
本模块给出这些折叠规则，对应上游 pi-ai 的 @utils/transcript.ts@。

上游这些函数接受任何带 @role@ 的消息列表（@TranscriptMessages@），因为它们只读取角色为 @system@ 的条目，
含自定义角色的智能体对话记录可以原样传入；这里用 'HasSystemMessage' 表达同一约束。
-}
module Luwu.Ai.Transcript (
  -- * 请求上下文
  Context (..),
  TranscriptContext (messages),
  normalizeContext,

  -- * 开头的系统消息
  createInitialSystemMessage,
  getInitialSystemMessage,
  withoutInitialSystemMessage,
  HasSystemMessage (..),

  -- * 重放系统消息
  getCurrentTools,
  getCurrentSystemMessage,
  getCurrentSystemPrompt,
  collapseSystemMessages,
  resolveTranscript,

  -- * 工具声明
  toToolDeclaration,
  declarationsEqual,
  ToolStateChanges (..),
  getToolStateChanges,
  getDeclaredTools,

  -- * 传输层能表达的工具变化
  hasNonAdditiveToolChanges,
  TranscriptToolSupport (..),
  TranscriptTools (..),
  resolveTranscriptTools,
) where

import Control.Monad (guard)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withObject, (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.Message (Message (..), PlainMessage, SectionUpdates (..), SystemContent (..), SystemMessage (..))
import Luwu.Ai.Text (getSystemMessageText, sectionUpdates, systemContentText)
import Luwu.Ai.Time (Timestamp (..))
import Luwu.Ai.Tool (Tool (..), ToolReference (..))
import Prelude

--------------------------------------------------------------------------------
-- 请求上下文
--------------------------------------------------------------------------------

{- | 流式请求入口接受的输入。@systemPrompt@ 与 @tools@ 是开头那条系统消息的简写，
由 'normalizeContext' 折叠成一条系统消息。
-}
data Context = Context
  { systemPrompt :: Maybe Text
  , messages :: [PlainMessage]
  , tools :: Maybe [Tool]
  }
  deriving stock (Eq, Show)

{- | 规范化之后的请求上下文，传给提供方与接口实现：提示词与工具声明都由对话记录里的系统消息携带。
只有 'normalizeContext' 产生它，所以未经规范化的 'Context' 不会误传到提供方代码。
构造器不导出，只能经 @messages@ 读取。
-}
newtype TranscriptContext = TranscriptContext {messages :: [PlainMessage]}
  deriving newtype (Eq, Show)

-- | JSON 形态是 @{"messages": [...]}@。
instance ToJSON TranscriptContext where
  toJSON context = Object (KeyMap.singleton "messages" (toJSON context.messages))
  toEncoding = toEncoding . toJSON

-- | 只读 @messages@ 字段；其余字段忽略。
instance FromJSON TranscriptContext where
  parseJSON = withObject "TranscriptContext" $ \obj ->
    TranscriptContext . fromMaybe [] <$> obj .:? "messages"

{- | 把 @systemPrompt@ 与 @tools@ 折叠成开头的系统消息。这是产生 'TranscriptContext' 的唯一入口，
面向提供方的函数都要求传入它的结果。
-}
normalizeContext :: Context -> TranscriptContext
normalizeContext context =
  TranscriptContext case createInitialSystemMessage context.systemPrompt context.tools of
    Nothing -> context.messages
    Just initial -> MSystem initial : context.messages

--------------------------------------------------------------------------------
-- 开头的系统消息
--------------------------------------------------------------------------------

-- | 由提示词与工具集构造开头的系统消息。两者都为空时返回 @Nothing@，空的对话记录保持为空。
createInitialSystemMessage :: Maybe Text -> Maybe [Tool] -> Maybe SystemMessage
createInitialSystemMessage systemPrompt tools = do
  guard (hasPrompt || hasTools)
  pure
    SystemMessage
      { systemContent = PromptText (fromMaybe "" systemPrompt)
      , sections = Nothing
      , toolsAdded = if hasTools then tools else Nothing
      , toolsRemoved = Nothing
      , timestamp = Timestamp 0
      }
 where
  hasPrompt = maybe False (not . T.null) systemPrompt
  hasTools = maybe False (not . null) tools

{- | 可能是系统消息的消息。重放对话记录的函数只读取系统消息，其余消息原样跳过。
应用自定义的消息类型给出实例后，自己的对话记录就能直接传给这些函数。
-}
class HasSystemMessage m where
  asSystemMessage :: m -> Maybe SystemMessage

instance HasSystemMessage SystemMessage where
  asSystemMessage = Just

instance HasSystemMessage (Message c) where
  asSystemMessage (MSystem message) = Just message
  asSystemMessage _ = Nothing

-- | 开头的系统消息：对话记录的第一条是系统消息时返回它。
getInitialSystemMessage :: (HasSystemMessage m) => [m] -> Maybe SystemMessage
getInitialSystemMessage = (>>= asSystemMessage) . listToMaybe

-- | 去掉开头的系统消息，供把提示词放在消息列表之外的接口使用。
withoutInitialSystemMessage :: [PlainMessage] -> [PlainMessage]
withoutInitialSystemMessage = \case
  (MSystem _ : rest) -> rest
  messages -> messages

--------------------------------------------------------------------------------
-- 重放系统消息
--------------------------------------------------------------------------------

-- | 按顺序应用对话记录里的每一次工具变化之后，当前可用的工具。保持首次声明的顺序。
getCurrentTools :: (HasSystemMessage m) => [m] -> [Tool]
getCurrentTools = List.foldl' apply [] . mapMaybe asSystemMessage
 where
  apply tools message =
    List.foldl' (flip (setBy (\tool -> tool.name))) removed (fromMaybe [] message.toolsAdded)
   where
    removed = List.foldl' (flip forget) tools (fromMaybe [] message.toolsRemoved)
  forget reference = filter (\tool -> tool.name /= reference.name)

{- | 把全部系统消息重放成开头的系统消息，给出当前的提示词与工具集。
后面的 @content@ 追加到基础提示词之后，@sections@ 按名字替换或删除，工具由 'getCurrentTools' 求得。
没有系统消息时返回 @Nothing@。
-}
getCurrentSystemMessage :: (HasSystemMessage m) => [m] -> Maybe SystemMessage
getCurrentSystemMessage messages = case mapMaybe asSystemMessage messages of
  [] -> Nothing
  first : _ ->
    Just
      SystemMessage
        { systemContent = PromptText (T.intercalate "\n\n" (reverse promptParts))
        , sections = SectionUpdates . map (fmap Just) <$> present liveSections
        , toolsAdded = present tools
        , toolsRemoved = Nothing
        , timestamp = first.timestamp
        }
 where
  Replay{promptParts, liveSections} = List.foldl' replay emptyReplay systemMessages
  systemMessages = mapMaybe asSystemMessage messages
  tools = getCurrentTools systemMessages

-- | 重放过程中累积的状态。
data Replay = Replay
  { promptParts :: [Text]
  -- ^ 各条系统消息的非空 @content@，倒序。
  , liveSections :: [(Text, Text)]
  -- ^ 当前仍保留的小节，按首次出现的顺序。
  }

emptyReplay :: Replay
emptyReplay = Replay{promptParts = [], liveSections = []}

-- | 重放一条系统消息：记下它的指令文本，并按顺序应用它的小节更新。
replay :: Replay -> SystemMessage -> Replay
replay Replay{promptParts, liveSections} message =
  Replay
    { promptParts = if T.null text then promptParts else text : promptParts
    , liveSections = List.foldl' applySection liveSections (sectionUpdates message)
    }
 where
  text = systemContentText message.systemContent
  applySection current (name, Nothing) = filter ((/= name) . fst) current
  applySection current (name, Just value) = setBy fst (name, value) current

-- | 重放全部系统消息之后的提示词文本。
getCurrentSystemPrompt :: (HasSystemMessage m) => [m] -> Text
getCurrentSystemPrompt = maybe "" getSystemMessageText . getCurrentSystemMessage

{- | 为不接受对话中途系统消息的接口重建对话记录：重放得到的系统消息放在开头，
之后的系统消息全部去掉。没有系统消息时原样返回。
-}
collapseSystemMessages :: TranscriptContext -> TranscriptContext
collapseSystemMessages context = case getCurrentSystemMessage context.messages of
  Nothing -> TranscriptContext nonSystem
  Just replayed -> TranscriptContext (MSystem replayed : nonSystem)
 where
  nonSystem = filter (not . isSystem) context.messages

-- | 模型接受对话中途的系统消息时保留它们，否则折叠（'collapseSystemMessages'）。
resolveTranscript :: Bool -> TranscriptContext -> TranscriptContext
resolveTranscript supportsMidConvoSystemMessages context
  | supportsMidConvoSystemMessages = context
  | otherwise = collapseSystemMessages context

-- | 这条消息是否为系统消息。
isSystem :: (HasSystemMessage m) => m -> Bool
isSystem = isJust . asSystemMessage

--------------------------------------------------------------------------------
-- 工具声明
--------------------------------------------------------------------------------

{- | 工具的声明部分：名称、描述、参数 Schema 与受限采样配置，用于对话记录的比较与持久化。
上游在这里做一次 JSON 往返来去掉不可枚举的元数据与 @undefined@ 字段；Haskell 的 @Tool@ 只有这四个字段，
所以这就是它本身。
-}
toToolDeclaration :: Tool -> Tool
toToolDeclaration Tool{name, description, parameters, constrainedSampling} =
  Tool{name, description, parameters, constrainedSampling}

{- | 两个工具是否向模型声明了同一个接口。

上游先各自经 'toToolDeclaration' 再比较序列化后的字符串。这里改为结构相等：对象键的顺序不影响结果
（aeson 的 @Value@ 之 @Eq@ 不关心键序），这是有意与上游不同。
-}
declarationsEqual :: Tool -> Tool -> Bool
declarationsEqual left right = toToolDeclaration left == toToolDeclaration right

-- | 两个工具状态之间的差异。
data ToolStateChanges = ToolStateChanges
  { toolsAdded :: [Tool]
  -- ^ 新出现或定义变了的工具。
  , toolsRemoved :: [ToolReference]
  -- ^ 不再可用或定义变了的工具。
  }
  deriving stock (Eq, Show)

-- | 比较两个完整的工具状态。定义变了算作先移除后新增：两个列表里都出现。
getToolStateChanges :: [Tool] -> [Tool] -> ToolStateChanges
getToolStateChanges previous current =
  ToolStateChanges
    { toolsAdded = map toToolDeclaration [tool | tool <- current, differsFrom previous tool]
    , toolsRemoved = [ToolReference tool.name | tool <- previous, differsFrom current tool]
    }
 where
  -- @tool@ 相对 @others@ 里的同名工具是新增或改写过的定义。同名重复声明时后者生效。
  differsFrom others tool = case lastDeclared tool.name others of
    Nothing -> True
    Just declared -> not (declarationsEqual declared tool)

-- | 列表中最后一次声明的名为 @name@ 的工具。
lastDeclared :: Text -> [Tool] -> Maybe Tool
lastDeclared name = foldl (\found tool -> if tool.name == name then Just tool else found) Nothing

-- | 对话记录的工具状态引用过的全部定义，按首次声明的顺序；同名工具取最后一次的声明。
getDeclaredTools :: (HasSystemMessage m) => [m] -> [Tool]
getDeclaredTools =
  List.foldl'
    (\declared message -> List.foldl' (flip (setBy (\tool -> tool.name))) declared (fromMaybe [] message.toolsAdded))
    []
    . mapMaybe asSystemMessage

--------------------------------------------------------------------------------
-- 传输层能表达的工具变化
--------------------------------------------------------------------------------

{- | 传输层在首次请求之后如何表达工具变化。

  * @NoToolChanges@：只有顶层工具列表，它始终是当前的工具集。
  * @AdditionsOnly@：之后的系统消息可以追加工具，但不能移除或重新定义。
  * @ChangesInPlace@：每个工具（包括最初的）都在使用它的地方就地声明，同名的后一次声明替换前一次。
    线路上无法表达移除，所以传输层用文字告知，被移除的工具保持已声明。
-}
data TranscriptToolSupport = NoToolChanges | AdditionsOnly | ChangesInPlace
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 工具声明在顶层请求字段与就地变更之间的划分。
data TranscriptTools = TranscriptTools
  { requestTools :: [Tool]
  -- ^ 放在顶层请求字段里的工具。
  , foldedSystemMessages :: Int
  -- ^ 工具变化已经折进 @requestTools@ 的开头系统消息的条数。之后的每条系统消息就地携带自己的工具变化。
  }
  deriving stock (Eq, Show)

-- | 工具历史里是否有移除或同名重新声明。只能按名字引用先前声明过的工具的传输层无法重放这样的历史。
hasNonAdditiveToolChanges :: (HasSystemMessage m) => [m] -> Bool
hasNonAdditiveToolChanges messages = findLastNonAdditiveToolChange (mapMaybe asSystemMessage messages) >= 0

{- | 划分工具声明：哪些放进顶层请求字段，哪些就地留在系统消息里。

  * @ChangesInPlace@：顶层列表为空，每条系统消息（包括开头那条）就地声明自己的工具。就地声明能替换
    先前的就地声明，但替换不了顶层的。
  * @AdditionsOnly@：移除与重新定义无法就地表达，所以顶层列表是最后一次这类变化之后的工具状态；
    之后的追加保持原位。缓存的前缀只在每次移除时作废一次，而不是之后的每次追加都作废。
  * @NoToolChanges@：顶层列表就是当前的工具集。
-}
resolveTranscriptTools :: (HasSystemMessage m) => TranscriptToolSupport -> [m] -> TranscriptTools
resolveTranscriptTools support messages = case support of
  NoToolChanges -> TranscriptTools{requestTools = getCurrentTools systemMessages, foldedSystemMessages = length systemMessages}
  ChangesInPlace -> TranscriptTools{requestTools = [], foldedSystemMessages = 0}
  AdditionsOnly -> TranscriptTools{requestTools = getCurrentTools (take folded systemMessages), foldedSystemMessages = folded}
 where
  systemMessages = mapMaybe asSystemMessage messages
  folded = max (maybe 0 (const 1) (getInitialSystemMessage messages)) (lastNonAdditive + 1)
  lastNonAdditive = findLastNonAdditiveToolChange systemMessages

{- | 最后一条带移除或同名重新声明的系统消息的下标，没有则为 -1。
之前声明过的名字即使已被移除，再声明仍算重新声明：Kimi K3 会忽略一条被移除的工具在之后的
工具消息里再次声明的工具（2026 年 10 月验证）。
-}
findLastNonAdditiveToolChange :: [SystemMessage] -> Int
findLastNonAdditiveToolChange =
  fst . List.foldl' step (-1, Set.empty) . zip [0 ..]
 where
  step (lastIndex, declared) (index, message) =
    List.foldl' (declare index) (afterRemoval, declared) (fromMaybe [] message.toolsAdded)
   where
    -- 带移除的消息本身就是非追加式的变更。
    afterRemoval = if null (fromMaybe [] message.toolsRemoved) then lastIndex else index
  declare index (lastIndex, declared) tool =
    (if Set.member tool.name declared then index else lastIndex, Set.insert tool.name declared)

--------------------------------------------------------------------------------
-- 内部辅助
--------------------------------------------------------------------------------

-- | 按 JavaScript @Map.set@ 的规则登记一项：键已存在时原位替换，保持首次插入的位置；否则追加到末尾。
setBy :: (Eq k) => (v -> k) -> v -> [v] -> [v]
setBy keyOf item items = case break ((== keyOf item) . keyOf) items of
  (before, _ : after) -> before ++ item : after
  (others, []) -> others ++ [item]

-- | 列表非空时才给出 @Just@：上游只在有内容时写入这些可选字段。
present :: [a] -> Maybe [a]
present [] = Nothing
present items = Just items
