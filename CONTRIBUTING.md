# 参与开发

本仓库是 [`@earendil-works/pi`](https://github.com/earendil-works/pi) 中三个包的 Haskell 移植。
动手之前请读完本文件。

## 仓库结构

| 目录 | 包 | 对应的上游包 | 说明 |
| --- | --- | --- | --- |
| `.` | `luwu` | `packages/agent`（pi-agent-core） | 本仓库的主体：智能体循环、有状态的 Agent、代理流函数 |
| `luwu-ai/` | `luwu-ai` | `packages/ai`（pi-ai）的子集 | **临时契约层**：luwu 需要的消息、模型、流事件等类型。baize（pi-ai 的正式移植）就绪后整体替换 |
| `luwu-schema/` | `luwu-schema` | `packages/schema`（pi-schema） | JSON Schema 校验、强制转换与构造器 |

`luwu` 依赖 `luwu-ai`，`luwu-ai` 依赖 `luwu-schema`。模块统一在 `Luwu.*` 命名空间下，
按概念分模块（例如 `Luwu.Ai.Message`、`Luwu.Schema.Compiler`），大体与上游的源文件一一对应。

上游源码只作参照，不在本仓库之内。

## 构建与测试

需要 GHC 9.6 或 9.12、cabal 3.0 以上。

```sh
cabal build all          # 构建三个包
cabal test all           # 运行全部测试
cabal build luwu-ai      # 只构建一个包（会先构建它依赖的本地包）
cabal test luwu-schema   # 只跑一个包的测试
```

依赖 `http-client-tls` 的代理传输层是 `luwu` 的子库 `luwu:proxy`，不随核心库安装。

同时有几个构建在跑（或者不想到处留下 `dist-newstyle`）时，给每个构建指定自己的目录：

```sh
cabal build luwu -j2 --builddir=dist-luwu
```

## 代码风格

- **格式**由 [fourmolu](https://github.com/fourmolu/fourmolu) 统一，配置见 `fourmolu.yaml`。提交前运行
  `scripts/format.sh`（原地格式化；也可以带文件路径只处理几个文件）；`scripts/format.sh --check` 只检查。
- **编译警告当作错误**。默认启用的警告见各个 `.cabal` 文件里的 `common shared`，新增代码不得引入警告。
  常用的 GHC 扩展也在那里统一开启（`OverloadedRecordDot`、`DuplicateRecordFields`、`TypeApplications` 等），
  模块里不要重复声明。
- **同时兼容 GHC 9.6 与 9.12**。较新的 Prelude 多导出了一些函数（例如 `foldl'`）：显式导入它在 9.6 下必需，
  在 9.12 下又成了多余导入。这类函数一律用限定名（`import Data.List qualified as List`，写作 `List.foldl'`）。
- **注释用中文**，标识符用英文。每个导出的类型、函数、类都有一行 `-- |` 文档注释，说明它是什么或保证什么；
  行内注释只解释不显然的原因（代价、竞态、既定规则），不解释下一行代码在做什么。
- **不留占位代码**：没有 `undefined`、`TODO`、凑数的定义，也没有为了压住未使用导入警告而写的函数。
- **不写防御性代码**。运行期检查只放在信任边界上：JSON 解码（会话文件、网络输入）、按 Schema 校验的参数。
  类型已经保证的事情不再检查。
- **类型驱动**：能被类型排除的状态不要留成运行期情况。上游用字符串区分的联合，这里用代数数据类型；
  上游靠 `in`、`typeof` 判断的地方，这里靠模式匹配。

### 命名

- 与上游对应的类型和函数沿用上游的名字：`AgentEvent`、`runAgentLoop`、`getCurrentSystemMessage`。
  只有在上游名字与 Haskell 约定冲突时才改（例如字段 `id` 改为 `toolCallId`）。
- TypeScript 的可选字段 `x?: T` 一律对应 `Maybe T`，JSON 里 `Nothing` 对应字段缺省。
- 枚举的 JSON 标签与上游字符串一致（`"toolUse"`、`"aborted"`）。

### 术语

| 英文 | 中文 | 备注 |
| --- | --- | --- |
| token | 词元 | |
| transcript | 对话记录 | |
| tool call | 工具调用 | |
| hook | 钩子 | `beforeToolCall`、`afterToolCall` |
| steering / follow-up | 转向消息 / 追加消息 | |
| turn / run | 轮次 / 运行 | |
| abort | 中止 | |
| stream | 流 | |
| provider | 提供方 | 模型服务的提供方 |
| coerce | 强制转换 | 把宽松的输入转成 Schema 要求的类型 |
| validation | 校验 | |
| monotonic clock | 单调时钟 | |

不要用"鲁棒"（用"可靠"或"稳定"）、"映射"（当"映射到"讲时酌情用"对应"）这类生硬的译法。

## 测试

- 测试框架是 hspec，文件放在各包的 `test/` 下，命名为 `*Spec.hs`，由 hspec-discover 自动发现
  （`Spec.hs` 这个名字本身**不会**被发现）。一个源模块对应一个测试文件。
- 上游测试在 `pi-upstream/packages/*/test/`，逐条移植；用例名可以直接用中文重述上游的描述。
- 涉及并发的用例用 `MVar`、`async` 写确定性的同步，不用 `threadDelay` 碰运气；需要把运行卡在生成途中时，
  用 `Luwu.TestSupport` 里的 `gatedResponse`。事件监听器在事件分发线程里执行：里面不要阻塞等待，
  只放一次的信号用 `tryPutMVar`（同一个事件在一次运行里可能触发多次）。
- 不是用例的辅助代码放在 `test/Luwu/TestSupport.hs`（模型、消息、按脚本回答的流函数、请求的观察），
  不会被发现，需要在 `luwu.cabal` 的 `other-modules` 里登记。
- 测试里不用真实的提供方接口、密钥或付费词元。

## 示例与文档

- `example/Main.hs` 是随包编译的可执行程序 `luwu-example`。README 的代码摘自它：改了公开接口，
  两处一起改，保证 README 里的代码能编译。
- 公开的类型、函数有增删改名时，更新 README 的对照表与 `CHANGELOG.md`。

## 提交

- 约定式前缀加中文描述：`feat: …`、`fix: …`、`docs: …`、`test: …`、`chore: …`。
- 只暂存自己改动的文件（`git add <路径>`），提交前 `git status` 核对。
- 提交信息不加 `Co-Authored-By`。
