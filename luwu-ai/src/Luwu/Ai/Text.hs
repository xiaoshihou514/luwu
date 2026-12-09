-- | 系统消息的文本渲染。
module Luwu.Ai.Text (
  systemContentText,
  sectionUpdates,
  getSystemMessageText,
  renderSystemMessageUpdate,
) where

import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Ai.Content (TextContent (..))
import Luwu.Ai.Message (SystemContent (..), SystemMessage (..))
import Prelude

-- | 系统消息内容的文本：文本块用换行连接。
systemContentText :: SystemContent -> Text
systemContentText = \case
  PromptText t -> t
  PromptBlocks blocks -> T.intercalate "\n" (map text blocks)

-- | 系统消息的小节更新，按插入顺序：@Just@ 是替换后的文本，@Nothing@ 是删除。
sectionUpdates :: SystemMessage -> [(Text, Maybe Text)]
sectionUpdates message = [(toText key, value) | (key, value) <- maybe [] KeyMap.toList message.sections]

-- | 把系统消息渲染成完整的提示词：内容在前，其后是各个保留的小节。
getSystemMessageText :: SystemMessage -> Text
getSystemMessageText message =
  T.intercalate "\n\n" . filter (not . T.null) $
    systemContentText message.content : [value | (_, Just value) <- sectionUpdates message]

{- | 渲染对话中途的一条系统消息，供原样接受中途系统消息的接口使用。
小节的增删按名字说明，便于模型把它与最初的提示词对应起来。这种措辞只在请求时使用，版本间可能变化。
-}
renderSystemMessageUpdate :: SystemMessage -> Text
renderSystemMessageUpdate message =
  T.intercalate "\n\n" $
    filter (not . T.null) [systemContentText message.content]
      ++ [ case value of
             Nothing -> "Removed system prompt section \"" <> name <> "\"."
             Just text -> "Updated system prompt section \"" <> name <> "\":\n\n" <> text
         | (name, value) <- sectionUpdates message
         ]
