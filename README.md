# 陆吾（luwu）

[`@earendil-works/pi-agent-core`](https://github.com/earendil-works/pi) 的 Haskell 移植：一个带工具执行与事件流的
智能体循环，以及建立在它之上的有状态的 `Agent`。除了把功能搬过来，还针对 Haskell 的类型系统重新设计了
核心类型：能在编译期排除的状态，不留到运行期判断。

- **上游版本**：`pi-agent-core` 1.9.0
- **工具链**：推荐 GHC 9.14.2 和 Cabal 3.18.2.0；持续集成也测试 GHC 9.12.4。源码采用 `GHC2024`。
- **许可**：MIT（保留上游的版权声明）

## 仓库结构

本仓库是一个 Cabal 多包项目：

| 目录 | 包 | 对应的上游 | 说明 |
| --- | --- | --- | --- |
| `.` | `luwu` | `packages/agent` | 本仓库的主体：智能体循环、`Agent`、代理流函数 |
| `luwu-ai/` | `luwu-ai` | `packages/ai` 的子集 | 智能体和代理使用的消息、模型、流事件等类型 |
| `luwu-schema/` | `luwu-schema` | `packages/schema` | JSON Schema 的校验、强制转换与构造器 |
| `luwu-baize/` | `luwu-baize` | — | 把[白泽](https://github.com/xiaoshihou514/baize)的模型、认证和流式请求接入陆吾；只使用代理或自定义流时不必依赖此包 |

代理的 HTTP 传输（依赖 `http-client-tls`）是 `luwu` 的子库 `luwu:proxy`。核心库不直接依赖 TLS。

## 通过 Git 引入 0.2.1

陆吾 `0.2.1` 从 [Git 标签 `v0.2.1`](https://github.com/xiaoshihou514/luwu/tree/v0.2.1) 分发。把下面一段加到你项目的 `cabal.project`，保留原有的 `packages` 字段。`.` 指仓库根目录的 `luwu` 包：

```cabal
source-repository-package
  type: git
  location: https://github.com/xiaoshihou514/luwu.git
  tag: v0.2.1
  subdir: . luwu-ai luwu-schema
```

在你项目的 `.cabal` 文件中添加 `build-depends: luwu ^>=0.2.1`，然后运行 `cabal update` 和 `cabal build`。
如果要直接导入 `Luwu.Proxy.Http`，也声明 `luwu:proxy ^>=0.2.1`；直接导入 `luwu-ai` 或 `luwu-schema` 的模块时，同样需要声明对应的包。
需要锁定到具体提交时，可把 `tag` 的值换成该标签所指提交的完整哈希。

推荐 GHC 9.12.4，无需额外的项目设置。使用 GHC 9.14 时，TLS 所需的
`cborg` 和 `serialise` 仍未在 Hackage 声明支持 `base-4.22`。Cabal 求解时会检查公开的代理子库，即使
只依赖 `luwu` 的核心库，也要在你自己的 `cabal.project` 中加入这两条针对具体版本的例外：

```cabal
if impl(ghc == 9.14.*)
  allow-newer: cborg-0.2.10.0:base, serialise-0.2.6.1:base
```

## 用白泽驱动智能体

把上文陆吾条目的 `subdir` 改为 `. luwu-ai luwu-schema luwu-baize`，再在同一个 `cabal.project` 中加入：

```cabal
source-repository-package
  type: git
  location: https://github.com/xiaoshihou514/baize.git
  tag: v0.2.1
  subdir: baize-core baize-ai
```

在应用的 `build-depends` 中声明 `luwu`、`luwu-baize` 和 `baize-ai`；直接导入陆吾消息模块时再声明 `luwu-ai`。用白泽查模型，用 `toLuwuModel` 设置陆吾的初始模型，把 `streamWithBaize models` 传给 `defaultOptions` 即可：

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Baize.AI qualified as Baize
import Luwu qualified as L
import Luwu.Baize (streamWithBaize, toLuwuModel)

main :: IO ()
main = do
  models <- Baize.builtinModels Baize.defaultCreateModelsOptions
  selected <- Baize.getModel models "anthropic" "claude-sonnet-4-6"
  model <- maybe (fail "白泽目录中没有这个聊天模型") pure selected
  agent <- L.newAgent (L.defaultOptions (streamWithBaize models))
    { L.initialState = L.emptyInitialState { L.initialModel = Just (toLuwuModel model) } }
  L.prompt agent (L.TextPrompt "用一句中文打招呼。" [])
```

完整示例见 [`luwu-baize/example/Main.hs`](luwu-baize/example/Main.hs)。从仓库运行 `cabal run luwu-baize-example` 会向 Anthropic 发送真实请求，需先按白泽说明设置认证，例如 `ANTHROPIC_API_KEY`。测试使用内存提供方，不访问模型服务。

两边不必共用同一种记录才能一起工作：陆吾仍持有对话、工具执行和代理协议，白泽仍负责带接口类型的模型、认证和传输。转换层会保留内容块、实时事件、工具调用及其结果，并把中止转发给白泽。模型的真实请求配置以白泽目录为准；要修改提供方地址或接口选项，应修改白泽侧的模型。旧的陆吾 HTTP 注入与 JSON 遥测跨度没有可直接对应的白泽接口，此接入会明确报错，不会静默忽略。

白泽返回延迟响应时，陆吾会收到终止状态与句柄；接入层不自动轮询。

两个库的默认语言均为 `GHC2024`。用户自己的默认扩展仍由应用的包配置决定；记录字段没有改名，从两边直接导入同名类型时建议用限定导入。

如果要同时使用陆吾的核心和对话类型，可以用 `import Luwu qualified as L`、`import Luwu.Ai qualified as AI` 两条导入，不必逐个导入消息、用量和时间模块；直接导入 `Luwu.Ai` 时仍需依赖 `luwu-ai`。若给模块写了导入列表，点号读取的字段也必须在作用域中，例如读取 `reply.usage.output` 要导入 `AssistantMessage (usage)` 和 `Usage (output)`。只导入类型名或写 `import … ()` 不会导入字段。

## 从仓库构建与测试

```sh
git clone https://github.com/xiaoshihou514/luwu
cd luwu
cabal update
cabal build all
cabal test all
```

## 快速开始

完整程序见 [`example/Main.hs`](example/Main.hs)，编译后运行：

```sh
cabal run luwu-example
```

核心部分：

```haskell
import Control.Exception (ErrorCall (..), throw)
import Data.Text.IO qualified as TIO

-- | 工具的参数。类型决定执行函数拿到什么，解码器也从它派生。
newtype GreetParams = GreetParams {name :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

-- | 参数的 JSON Schema，交给模型的工具声明由它生成。
greetSchema :: Value
greetSchema = obj [("name", Required (str defaultStrOptions))] defaultObjectOptions

-- | 工具：名字、描述、参数模式与执行函数绑在一起。
greetTool :: AgentTool GreetParams
greetTool =
  agentTool
    "greet"
    "按名字打招呼"
    (jsonParams greetSchema)
    (\_toolCallId params _signal _onUpdate -> pure (toolResult [mkText ("你好，" <> params.name)]))

-- | 编译工具。模式是自己写的，编译失败就是编程错误。
compiled :: AgentTool p -> SomeTool
compiled tool = either (throw . ErrorCall . show) id (compileTool tool)

main :: IO ()
main = do
  agent <-
    newAgent
      (defaultOptions streamFn)              -- streamFn :: StreamFn，见下文
        { initialState =
            emptyInitialState
              { initialSystemPrompt = Just "你是一个简洁的助手。"
              , initialTools = Just [compiled greetTool]
              }
        }
  _ <- subscribe agent (\event _ -> TIO.putStrLn ("事件：" <> eventKind event))
  prompt agent (TextPrompt "跟小陆打招呼" [])
```

其余的导入与 `streamFn` 的写法见示例文件。

`StreamFn` 给定模型、对话记录和请求选项，返回助手消息的事件流。示例里用预先写好的回答代替真实提供方；接真实模型时，可以用 `Luwu.Baize.streamWithBaize`，也可以用 `Luwu.Proxy` 经由代理服务器转发。

## 类型上的设计

相对上游的 TypeScript，下面几处是重新设计的。

### 内容块按种类索引

上游的消息是一个可区分联合，`UserMessage` 与 `AssistantMessage` 等的 `content` 类型各不相同，但取出来之后
类型信息就丢了。这里用一个 GADT，三个类型参数分别说明这种内容里能不能出现图片、思考、工具调用：

```haskell
data Content (image :: Bool) (thinking :: Bool) (toolCall :: Bool) where
  TextBlock     :: TextContent     -> Content i t c
  ImageBlock    :: ImageContent    -> Content 'True t c
  ThinkingBlock :: ThinkingContent -> Content i 'True c
  ToolCallBlock :: ToolCall        -> Content i t 'True
```

用户消息的内容是 `UserContent = Content 'True 'False 'False`，助手消息的内容是
`AssistantContent = Content 'False 'True 'True`：工具调用和思考只能出现在助手消息里，用户消息里放不进去，
也不用在运行期过滤。`ImageBlock` 的类型参数是 `'True t c`，所以凡是接受 `Content 'True …` 的函数
一定处理了图片。

### 消息的类型参数

```haskell
data Message c = MUser UserMessage | MAssistant AssistantMessage | MSystem SystemMessage
               | MToolResult ToolResultMessage | MCustom c
```

`c` 是应用自己的消息类型。`PlainMessage = Message Void` 是只能装标准消息的对话记录，`toPlain` 是唯一的
出口：自定义消息在这里被转换或丢弃，之后交给模型的内容一定是标准消息。`Void` 保证 `MCustom` 在
`PlainMessage` 里构造不出来。

### 停止原因

上游是 `StopReason = "stop" | "length" | "toolUse" | "aborted" | "error"`，以及一个只用来显示的 `"pending"`。
这里把"有没有结束"放进类型：

```haskell
data StopReason = Pending | Completed DoneReason | Failed ErrorReason
```

正在流式生成的部分消息是 `Pending`，结束之后要么 `Completed`，要么 `Failed`。判断一次响应是否让循环停下，
就是对这个类型做一次模式匹配。

### 工具

```haskell
data Params p = Params { paramsSchema :: JsonValue, paramsDecode :: JsonValue -> Either Text p }

data AgentTool p = AgentTool
  { name, label, description :: Text
  , params :: Params p
  , execute :: Text -> p -> AbortSignal -> ToolUpdate -> IO ToolResult   -- …等
  }

data SomeTool = forall p. SomeTool (AgentTool p) CoercingValidator

data Prepared p = Prepared
  { preparedTool :: AgentTool p
  , preparedCall :: ToolCall
  , preparedArguments :: JsonValue    -- 强制转换并通过模式校验的参数
  }
```

`p` 是参数类型。`Params p` 把 JSON Schema 与解码器绑在一起（`jsonParams`、`paramsWithSchema`、`anyParams`），
执行函数拿到的 `p` 由它从通过校验的 JSON 解码而来，不必再写"运行期检查 + 断言"。

一批工具的类型各不相同，放进同一个列表时用 `compileTool :: AgentTool p -> Either CompileError SomeTool`
隐藏各自的参数类型。模式在 `compileTool` 里编译，模式有问题当场报告，而不是等到第一次调用。调用按以下步骤运行：

```haskell
prepareSome :: SomeTool -> ToolCall -> IO (Either Text SomePrepared)
rewriteSomeArguments :: JsonValue -> SomePrepared -> Either Text SomePrepared
executeSomePrepared :: SomePrepared -> AbortSignal -> ToolUpdate -> IO ToolResult
```

`SomeTool` 和 `SomePrepared` 都不暴露构造器。调用名称必须与工具一致，模型的参数先修补、再转换和校验；
钩子给出的替换值也要用同一个模式校验，然后才由工具的解码器转换为 `p`。调用者不能单独传入一个与工具无关的
校验器，也不能伪造已校验的调用。`Params` 的 `Functor` 实例可复用模式和解码器，将解码成功的值映射到应用类型。
JSON Schema 和 `FromJSON` 是分别编写的，类型系统并不证明两者接受完全相同的输入；解码失败时执行函数不会运行。
如果执行函数只通过 `draft.title` 这类点号表达式读参数，GHC 可能推不出记录类型。可用 `jsonParams @Draft schema` 明确指定，或给参数标注类型。

以前直接调用 `prepare` 或构造 `Prepared` 的代码，请改用 `compileTool`、`prepareSome` 与 `executeSomePrepared`；
读取已编译工具的资料请使用 `someToolName`、`someToolDeclaration` 等查询，不再通过 `withSomeTool` 取出原始执行函数。

交稿一类的工具可以直接返回 `terminating (toolResult blocks)`，其中 `blocks` 是结果内容块，不必用同名的 `terminate` 字段做记录更新。只有**同一批的所有结果**都要求结束时，工具批次才不会触发下一次模型请求。若模型同时发出「读正文」和「提交」，仅提交结果带有标记不够；可让 `finishTurn` 在应用确认已提交后返回 `EndTurn`。批次结束提示不等于强制退出：排队消息或钩子仍可要求继续。

开发版的离线交卷示例可用 `cabal run luwu-submit-example` 运行：应用保管收稿结果，未交卷就催一次；整个尝试有总时限，再失败就用新智能体换备用模型。示例不调用在线模型，也不要求密钥。

### 运行与并发

智能体取得运行权、选择输入、消费续跑所需的队列，以及保存运行快照，发生在同一个内存事务里。
线程取消后同样会清理运行态并唤醒等待者。事件在事务外按顺序交付；工具的部分结果在执行期间交付，
不会攒到工具返回后才显示。事件回调可以排队或中止，但不能在当前运行的回调里等待该运行结束。

并行模式不会替应用限制工具预算。同一批可同时发起多个读取，严格预算应在每次接受调用时用同一个原子计数器扣减，并在余量不足时拒绝；需要有顺序地处理时可选 `Sequential`。

### 请求设置与轮数

`newAgentWithRequestOptions` 可在创建时提供设置；也可在后续运行前调用：

```haskell
import Luwu qualified as L

configure :: L.Agent c -> IO ()
configure agent = do
  L.setRequestOptions agent L.defaultAgentRequestOptions
    { L.requestMaxTokens = Just 4096
    , L.requestTemperature = Just 0.2
    , L.requestTimeoutMs = Just 30000
    , L.requestMaxRetries = Just 0
    }
  L.setTurnLimit agent (Just 6)
```

请求选项由实际流函数支持；`Nothing` 沿用提供方的默认值，重试次数 `Just 0` 表示不重试。轮数上限按每次提示或续跑重新计数；到达上限时，本轮的工具依然执行完，但不会再发下一次模型请求。`Nothing` 表示不限，非正数按一轮处理。两种设置都从下一次运行起生效，不会改变正在执行的运行。

### 事件与钩子

事件是位置参数的代数数据类型，例如 `ToolExecutionEnd callId toolName result isError durationMs`；
`eventKind` 给出与上游一致的类型名（`"tool_execution_end"`），便于对照日志和测试。
开发版额外提供 `RequestStart provider modelId`（`"request_start"`）：在准备钩子、对话转换和密钥解析之后，真正调用流函数之前发出。可以拿它记录哪一轮正在等模型；它不包含请求正文或密钥、不代表已经收到响应，也不是重试通知。逐一匹配所有事件的应用升级时应增加此分支。
提供方可能在同一次流函数调用内重试；用白泽时可以用 `setOnResponse` 记录实际收到的 HTTP 状态。如果连响应头都未收到，仍只能用请求开始时间和应用自己的计时来判断等待了多久。

钩子的返回值也都是代数数据类型，不返回结构松散的对象：

| 钩子 | 返回 | 含义 |
| --- | --- | --- |
| `beforeToolCall` | `Proceed`、`RewriteArguments …`、`Block …` | 放行、改写参数、拦截 |
| `afterToolCall` | `Maybe AfterToolCallResult` | 替换结果的部分字段，或要求停下 |
| `finishTurn` | `Maybe AgentTurnDecision`（`ContinueTurn`、`EndTurn`） | 再请求一次，或就此结束 |

### 错误

`Agent` 的操作用类型化的错误报告，不抛字符串：

```haskell
data AgentError = AgentBusy Text | NoMessagesToContinueFrom | CannotContinueFromAssistant
```

循环内部的失败（模型报错、被中止、工具抛出异常）不向外抛，而是成为一条停止原因为 `Failed` 的助手消息，
并照常发出 `turn_end` 与 `agent_end`。
开发版中，陆吾生成的错误说明使用中文，外部服务、应用工具、解码器和系统异常给出的细节保留原文。按异常类型、停止原因或校验路径处理错误，不要比较整句文案。工具参数已经在对话记录中；校验失败时只列失败路径和原因，不再把整份参数重复发回模型。

## 模块

| 模块 | 内容 |
| --- | --- |
| `Luwu` | 统一再导出核心入口；运行时工具、HTTP 子库与白泽接入包需单独导入 |
| `Luwu.Ai`（包 `luwu-ai`） | 统一再导出对话、内容块、模型、用量、时间戳和流式请求选项 |
| `Luwu.Agent` | `Agent`：状态、事件订阅、提示与续跑、转向与追加队列、中止 |
| `Luwu.Agent.Loop` | 智能体循环，以及单独运行一次工具调用的 `runToolCall` |
| `Luwu.Agent.Config` | 循环的配置、各类钩子及其上下文 |
| `Luwu.Agent.Tool` | 类型化的工具、参数模式、校验与执行 |
| `Luwu.Agent.Event` | 智能体事件 |
| `Luwu.Agent.State` | 智能体的状态与初始状态 |
| `Luwu.Agent.Runtime` | 供上面各模块共用的异常与并发小工具 |
| `Luwu.Proxy` | 经由代理服务器的流函数，传输由调用方注入 |
| `Luwu.Proxy.Http`（子库 `luwu:proxy`） | 基于 http-client 的传输，`httpFetch`、`streamProxyHttp` |
| `Luwu.Baize`（包 `luwu-baize`） | `streamWithBaize` 和 `toLuwuModel`，可直接接白泽目录与流式提供方 |

## 与上游的对照

名字沿用上游；只有与 Haskell 的约定冲突时才改。

| 上游 | 这里 |
| --- | --- |
| `new Agent(options)` | `newAgent :: AgentOptions c -> IO (Agent c)` |
| `agent.prompt(text \| message \| messages)` | `prompt :: Agent c -> Prompt c -> IO ()`，`Prompt` 是 `TextPrompt`、`SingleMessage`、`MessageBatch` |
| `agent.continue()` | `continueRun` |
| `agent.steer(m)`、`agent.followUp(m)` | `steer`、`followUp` |
| `agent.abort()`、`agent.waitForIdle()`、`agent.reset()` | `abort`、`waitForIdle`、`reset` |
| `agent.subscribe(listener)` | `subscribe :: Agent c -> AgentListener c -> IO (IO ())`，返回撤销订阅的动作 |
| `agent.state`、各 setter | `agentState`、`setModel`、`setTools`、`setThinkingLevel`、… |
| `agentLoop`、`agentLoopContinue` | 同名，外加带事件回调的 `runAgentLoop`、`runAgentLoopContinue` |
| `runToolCall` | `runToolCall` |
| `streamProxy(fetch, model, context, options)` | `streamProxy :: FetchFunction -> Model -> TranscriptContext -> ProxyStreamOptions -> IO AssistantMessageEventStream` |
| `QueueMode = "one-at-a-time" \| "all"` | `QueueMode = OneAtATime \| DrainAll` |
| `ToolExecutionMode = "sequential" \| "parallel"` | `Sequential`、`Parallel` |
| `{ action: "continue" }`、`{ action: "end" }` | `ContinueTurn`、`EndTurn` |
| `BeforeToolCallResult`（`block`、`reason`、`terminate`），不返回即放行 | `Proceed`、`RewriteArguments JsonValue`、`Block (Maybe Text) Bool` |

### 与上游不一致的地方

- **没有全局缺省流函数**。上游的 `setDefaultStreamFn` 与 `streamFn` 配置项被去掉，流函数必须显式传给
  `defaultOptions`（之后可以用 `setStreamFunction` 替换）。
- **`beforeToolCall` 改写参数的方式不同**。上游允许钩子就地修改 `ctx.args`，不再校验；陆吾要求钩子返回
  `RewriteArguments JsonValue`，并在执行前再次校验。若要修补或强制转换模型的原始输入，请用 `prepareArguments` 或模式本身。
- **模式引擎的边界不同**。`luwu-schema` 覆盖 draft-7 的常用关键字，但不支持 `$dynamicRef`；正则由
  regex-tdfa 执行，不支持前瞻、后顾和 `\p` 等 ECMAScript 特性；也没有运行 pi-schema 的官方测试集。
- **枚举和子模式不同**。`Luwu.Schema.Builders.enumOf` 生成 `enum`，其旧名 `oneOf` 仍可用；`union` 生成 `anyOf`，不是 JSON Schema 的 `oneOf`。字符串说明可用 `strDesc "正文标题"`，其他模式可用 `withDescription`。
- **系统消息分段的顺序只在内存里保留**。`SectionUpdates` 是有序关联列表；序列化成 JSON 对象之后，键是排序过的。
- **监听器总是被等到做完**。上游的监听器可以同步，也可以返回 Promise；这里 `AgentListener` 返回 `IO ()`，
  `prompt`、`waitForIdle` 会等所有监听器完成。
- **没有完整移植的测试**：上游的提供方端到端用例，以及 TypeBox 专项用例（这里用 `luwu-schema` 的构造器）。白泽接入另有独立的内存提供方测试。

## 测试

```sh
cabal test all
```

| 包 | 内容 |
| --- | --- |
| `luwu` | 智能体循环、有状态智能体、并发与中止、代理及 HTTP 传输 |
| `luwu-ai` | 事件流、流式 JSON 解析、JSON 修补、对话记录的重放与规范化 |
| `luwu-schema` | 构造器、校验器 |
| `luwu-baize` | 真实接入路径上的模型查找、流式反馈、工具调用及中止 |

参与开发见[贡献指南](https://github.com/xiaoshihou514/luwu/blob/main/CONTRIBUTING.md)，版本变化见[更新日志](CHANGELOG.md)。
