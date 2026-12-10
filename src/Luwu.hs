{- | 陆吾：@earendil-works/pi-agent-core@ 的 Haskell 移植。

带工具执行与事件流的有状态智能体，建立在 pi-ai 的消息与模型契约（"Luwu.Ai"）之上。

> Luwu.Agent         有状态的 Agent：状态、事件订阅、转向与追加队列、中止
> Luwu.Agent.Loop    低层的智能体循环，以及单独运行一次工具调用
> Luwu.Agent.Config  循环的配置、钩子与轮次的类型
> Luwu.Agent.Tool    类型化的工具：模式、解码器与执行函数绑在一起
> Luwu.Agent.Event   智能体事件
> Luwu.Agent.State   智能体的状态与初始状态
> Luwu.Proxy         经由代理服务器的流函数，HTTP 由调用方注入

代理的 HTTP 传输在子库 @luwu:proxy@ 的 "Luwu.Proxy.Http"。
-}
module Luwu (
  module Luwu.Agent,
  module Luwu.Agent.Config,
  module Luwu.Agent.Event,
  module Luwu.Agent.Loop,
  module Luwu.Agent.State,
  module Luwu.Agent.Tool,
  module Luwu.Proxy,
) where

import Luwu.Agent
import Luwu.Agent.Config
import Luwu.Agent.Event
import Luwu.Agent.Loop
import Luwu.Agent.State
import Luwu.Agent.Tool
import Luwu.Proxy
