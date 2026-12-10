{- | luwu 所需的 pi-ai 契约：消息、模型、流事件、对话记录的重放、事件流与参数校验。

这是临时契约层：baize（pi-ai 的 Haskell 移植）完成后整体替换本包。各模块的说明见模块本身。

> Luwu.Ai.Json        JSON 记法与通用的实例辅助
> Luwu.Ai.Time        Unix 时间戳与时长
> Luwu.Ai.Usage       词元用量与费用
> Luwu.Ai.Content     消息内容块（按角色索引的 GADT）
> Luwu.Ai.Message     系统消息、用户消息、助手消息、工具结果消息与 Message c
> Luwu.Ai.Model       模型目录条目与思考强度
> Luwu.Ai.Tool        发给模型的工具声明
> Luwu.Ai.Event       助手响应的事件协议
> Luwu.Ai.EventStream 事件流与助手消息事件流
> Luwu.Ai.Options     流式请求的选项
> Luwu.Ai.Identity    请求标识
> Luwu.Ai.Abort       中止信号
> Luwu.Ai.Http        可注入的 HTTP 实现
> Luwu.Ai.Text        系统消息的文本渲染
> Luwu.Ai.Transcript  对话记录的规范化与重放
> Luwu.Ai.Validation  按模式校验工具参数
> Luwu.Ai.StreamingJson 分片到达的 JSON 的增量解析与工具参数流
> Luwu.Ai.JsonRepair  JSON 文本的修复与工具参数的完整解析
-}
module Luwu.Ai (
  module Luwu.Ai.Abort,
  module Luwu.Ai.Content,
  module Luwu.Ai.Event,
  module Luwu.Ai.EventStream,
  module Luwu.Ai.Http,
  module Luwu.Ai.Identity,
  module Luwu.Ai.Json,
  module Luwu.Ai.JsonRepair,
  module Luwu.Ai.Message,
  module Luwu.Ai.Model,
  module Luwu.Ai.Options,
  module Luwu.Ai.StreamingJson,
  module Luwu.Ai.Text,
  module Luwu.Ai.Time,
  module Luwu.Ai.Tool,
  module Luwu.Ai.Transcript,
  module Luwu.Ai.Usage,
  module Luwu.Ai.Validation,
) where

import Luwu.Ai.Abort
import Luwu.Ai.Content
import Luwu.Ai.Event
import Luwu.Ai.EventStream
import Luwu.Ai.Http
import Luwu.Ai.Identity
import Luwu.Ai.Json
import Luwu.Ai.JsonRepair
import Luwu.Ai.Message
import Luwu.Ai.Model
import Luwu.Ai.Options
import Luwu.Ai.StreamingJson
import Luwu.Ai.Text
import Luwu.Ai.Time
import Luwu.Ai.Tool
import Luwu.Ai.Transcript
import Luwu.Ai.Usage
import Luwu.Ai.Validation
