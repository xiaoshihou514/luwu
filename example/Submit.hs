{-# LANGUAGE DeriveAnyClass #-}

{- | 交卷式任务：先尝试，再催一次；仍未交卷时用新智能体换模型。

示例使用内存流函数，不联网。实际接入时可换成 @streamWithBaize models@ 和目录中的模型。
-}
module Main (main) where

import Control.Monad (when)
import Data.Aeson (FromJSON, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import GHC.Generics (Generic)
import Luwu qualified as L
import Luwu.Ai qualified as AI
import Luwu.Ai.Model qualified as Model (Model (modelId))
import Luwu.Schema.Builders qualified as S
import System.Timeout (timeout)

newtype Draft = Draft {title :: Text}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

submit :: IORef (Maybe Draft) -> L.AgentTool Draft
submit receipt =
  L.agentTool "submit_draft" "提交正式稿件" (L.jsonParams @Draft schema) \_ draft _ _ -> do
    writeIORef receipt (Just draft)
    pure (L.terminating (L.toolResult [AI.mkText "已收稿"]))
 where
  schema = S.obj [("title", S.Required (S.strDesc "稿件标题"))] S.defaultObjectOptions

-- 每次尝试用独立智能体和交卷记录；备用模型不接收主模型的失败对话。
attempt :: L.StreamFn -> AI.Model -> IO (Maybe Draft)
attempt stream model = do
  receipt <- newIORef Nothing
  tool <- either (fail . show) pure (L.compileTool (submit receipt))
  agent <-
    L.newAgent
      (L.defaultOptions stream)
        { L.initialState =
            L.emptyInitialState
              { L.initialModel = Just model
              , L.initialTools = Just [tool]
              }
        } ::
      IO (L.Agent ())
  _ <- L.subscribe agent \event _ -> case event of
    L.RequestStart provider identifier -> TIO.putStrLn ("请求模型：" <> provider.providerName <> "/" <> identifier)
    _ -> pure ()
  -- 即使同一轮还读了资料，确认已交卷就不再请求下一轮。
  L.setFinishTurn agent $ Just \_ _ -> do
    submitted <- readIORef receipt
    pure (L.EndTurn <$ submitted)
  -- 整体时限包括第一次运行、工具调用和催交；它不同于单次 HTTP 的超时。
  _ <- timeout 5_000_000 do
    L.setTurnLimit agent (Just 6)
    L.prompt agent (L.TextPrompt "拟一个简洁的标题，调用 submit_draft 交卷。" [])
    submitted <- readIORef receipt
    when (isNothing submitted) do
      L.setTurnLimit agent (Just 2)
      L.prompt agent (L.TextPrompt "请现在调用 submit_draft 提交。" [])
  readIORef receipt

main :: IO ()
main = do
  let primary = L.defaultModel{Model.modelId = "主模型"}
      backup = L.defaultModel{Model.modelId = "备用模型"}
  first <- attempt script primary
  result <- maybe (attempt script backup) (pure . Just) first
  case result of
    Nothing -> fail "在时限内没有收到交卷"
    Just draft -> TIO.putStrLn ("收到：" <> draft.title)
 where
  script :: L.StreamFn
  script model _ _ = do
    let (reason, content) =
          if model.modelId == "备用模型"
            then
              ( AI.ToolUse
              , [AI.mkToolCall (AI.toolCall "call-1" "submit_draft" arguments)]
              )
            else (AI.Stop, [AI.mkText "主模型没有调用交卷工具。"])
        arguments = KeyMap.singleton "title" (String "离线交卷示例")
        message =
          (AI.assistantMessage (AI.Timestamp 0) model.api model.provider model.modelId content)
            { AI.stopReason = AI.Completed reason
            }
    stream <- AI.newAssistantMessageEventStream
    AI.push stream (AI.Done reason message)
    pure stream
