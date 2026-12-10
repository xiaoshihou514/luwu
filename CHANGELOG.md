# 更新日志

本文件记录各版本的变化，格式遵照 [Keep a Changelog](https://keepachangelog.com/zh-CN/1.1.0/)。

## [0.1.0] - 未发布

`@earendil-works/pi-agent-core` 1.9.0 的首次移植。

### 新增

- **智能体循环**（`Luwu.Agent.Loop`）：向模型请求、执行工具调用、发出工具结果，直到模型不再调用工具。
  支持转向消息与追加消息的队列、每轮结束与每次请求之前的钩子、顺序或并发执行工具、提前中止。
- **有状态的 `Agent`**（`Luwu.Agent`）：提示与续跑、事件订阅、运行期间的状态快照、转向与追加队列、
  重置、`waitForIdle`。
- **类型化的工具**（`Luwu.Agent.Tool`）：参数模式与解码器绑在 `Params p` 上，`SomeTool` 在擦掉参数类型
  之后仍带着校验器；`compileTool`、`prepareSome`、`executeSomePrepared`，以及单独运行一次调用的 `runToolCall`。
- **经由代理服务器的流函数**（`Luwu.Proxy`）与基于 http-client 的传输（子库 `luwu:proxy`）。
- **`luwu-ai`**：pi-ai 的契约层（消息、模型、事件流、中止信号、对话记录的重放、流式 JSON 解析与修补）。
- **`luwu-schema`**：JSON Schema 的校验、强制转换与构造器。
- 示例程序 `luwu-example`。

### 相对上游的设计决定

- 内容块按能否出现图片、思考、工具调用做类型索引；`Message c` 用类型参数承载应用自己的消息类型。
- 停止原因分为"仍在生成""正常结束""失败结束"三种；循环内部的失败成为一条助手消息，不向外抛。
- 上游用字符串区分的联合（队列模式、执行模式、钩子的决定）改为代数数据类型。
- `beforeToolCall` 改写参数的方式从就地修改 `ctx.args` 改为返回 `RewriteArguments`；改写后的值须通过同一模式。
- 去掉全局缺省流函数（`setDefaultStreamFn`）：流函数必须显式给出。
- 四种消息的内容字段各有专名（`systemContent` 等），JSON 键与上游一致，都是 `content`。
- `Agent` 的错误用 `AgentError` 报告，不抛 `Error`。

### 修复与构建

- 并发续跑时，未取得运行权的调用不会消费队列；线程取消时清理状态并通知 `waitForIdle`。
- `runToolCall` 从独立的工具表解析调用；工具更新在执行期间交付；收尾钩子的错误标记在结果和事件中一致。
- 采用 GHC 9.14.2、Cabal 3.18.2.0 和 `GHC2024`，持续集成也验证 GHC 9.12.4；清理未使用的直接依赖。

### 已知差距

- 模式引擎不支持 `$dynamicRef`，正则不支持前瞻、后顾等 ECMAScript 特性，没有运行 pi-schema 的官方测试集。
- 系统消息分段的顺序只在内存里保留，序列化之后按键排序。
- 上游需要模拟提供方的端到端测试、TypeBox 专项测试没有移植。
- `luwu-ai` 与 `luwu-schema` 是临时契约层，计划由 baize 替换。
