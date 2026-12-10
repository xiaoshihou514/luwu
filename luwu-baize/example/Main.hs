module Main (main) where

import Baize.AI qualified as Baize
import Data.Foldable (traverse_)
import Data.Text.IO qualified as Text
import Data.Void (Void)
import Luwu qualified as L
import Luwu.Ai.Content (AssistantContent, Content (..), TextContent (..))
import Luwu.Ai.Message (AssistantMessage (assistantContent), Message (..))
import Luwu.Baize (streamWithBaize, toLuwuModel)

main :: IO ()
main = do
  models <- Baize.builtinModels Baize.defaultCreateModelsOptions
  selected <- Baize.getModel models "anthropic" "claude-sonnet-4-6"
  model <- maybe (fail "白泽目录中没有这个聊天模型") pure selected
  let options :: L.AgentOptions Void
      options =
        (L.defaultOptions (streamWithBaize models))
          { L.initialState = L.emptyInitialState{L.initialModel = Just (toLuwuModel model)}
          }
  agent <- L.newAgent options
  L.prompt agent (L.TextPrompt "用一句中文打招呼。" [])
  state <- L.agentState agent
  case state.errorMessage of
    Just problem -> fail (show problem)
    Nothing -> traverse_ printReply state.messages
 where
  printReply (MAssistant reply) = traverse_ printBlock reply.assistantContent
  printReply _ = pure ()

  printBlock :: AssistantContent -> IO ()
  printBlock (TextBlock block) = Text.putStrLn block.text
  printBlock _ = pure ()
