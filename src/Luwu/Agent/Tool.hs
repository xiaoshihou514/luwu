{- | 可执行的工具：发给模型的声明，加上运行它所需的函数。

上游的 @AgentTool<TParameters, TDetails>@ 里，@execute@ 收到的参数类型是 @any@——参数模式与
@execute@ 之间没有编译期的联系。这里把模式与解码器放进同一个 @Params p@：模式负责校验并强制转换
模型给出的原始参数，解码器把校验过的 JSON 转成 @p@，@execute@ 拿到的就是 @p@。

装着各种工具的列表用存在类型的 @SomeTool@：每个工具带着由自己的模式编译出的校验器，
两者不可能错配。校验通过的调用是 @Prepared p@，只能交给准备它时用的那个工具执行。
-}
module Luwu.Agent.Tool (
  -- * 参数
  Params (..),
  anyParams,
  jsonParams,
  paramsWithSchema,

  -- * 结果
  ToolResult (..),
  toolResult,
  errorToolResult,
  ToolUpdate (..),

  -- * 工具
  ToolExecutionMode (..),
  Replay (..),
  AgentTool (..),
  agentTool,
  toolDeclaration,

  -- * 编译
  SomeTool,
  compileTool,
  toolCompileOptions,
  withSomeTool,
  someToolName,
  someToolLabel,
  someToolExecutionMode,
  someToolDeclaration,

  -- * 已校验的调用
  Prepared (..),
  prepare,
  rewriteArguments,
  executePrepared,
  SomePrepared,
  prepareSome,
  rewriteSomeArguments,
  somePreparedCall,
  somePreparedArguments,
  executeSomePrepared,
) where

import Data.Aeson (FromJSON (..), Value (..))
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu.Ai.Abort (AbortSignal)
import Luwu.Ai.Content (ToolCall (..), ToolResultContent, mkText)
import Luwu.Ai.Json (JsonObject, JsonValue, emptyObject)
import Luwu.Ai.Tool (ConstrainedSampling, Tool (..))
import Luwu.Ai.Usage (Usage)
import Luwu.Ai.Validation (validateToolArguments)
import Luwu.Schema (
  CoercingValidator,
  CompileError,
  CompileOptions (..),
  UnresolvedRefs (..),
  compileCoercing,
  defaultCompileOptions,
  standardFormats,
 )
import Prelude

--------------------------------------------------------------------------------
-- 参数
--------------------------------------------------------------------------------

{- | 工具的参数：发给模型的 JSON Schema，以及把校验过的 JSON 转成 Haskell 值的解码器。

两者必须一致：凡是通过模式校验的值，解码器都应当能解码。不一致是工具定义里的编程错误，
运行时报告为出错的结果，而不是让模型重试。
-}
data Params p = Params
  { paramsSchema :: !JsonValue
  , paramsDecode :: JsonValue -> Either Text p
  }

-- | 不解读参数的工具：JSON 原样交给 @execute@，模式是接受任何 JSON 的 @{}@。
anyParams :: Params JsonValue
anyParams = Params{paramsSchema = emptyObjectValue, paramsDecode = Right}

emptyObjectValue :: JsonValue
emptyObjectValue = Object emptyObject

-- | 给定 JSON Schema，用 aeson 的 @FromJSON@ 实例解码。
jsonParams :: (FromJSON p) => JsonValue -> Params p
jsonParams schema =
  Params
    { paramsSchema = schema
    , paramsDecode = \value -> either (Left . T.pack) Right (parseEither parseJSON value)
    }

-- | 给定 JSON Schema 与解码器。
paramsWithSchema :: JsonValue -> (JsonValue -> Either Text p) -> Params p
paramsWithSchema paramsSchema paramsDecode = Params{paramsSchema, paramsDecode}

--------------------------------------------------------------------------------
-- 结果
--------------------------------------------------------------------------------

-- | 工具的最终或部分结果。
data ToolResult = ToolResult
  { content :: [ToolResultContent]
  -- ^ 返回给模型的文本或图片。
  , details :: Maybe JsonValue
  -- ^ 供界面或日志使用的任意结构化细节，不发给模型。
  , structuredContent :: Maybe JsonValue
  -- ^ 与工具的 @outputSchema@ 对应的机器可读结果，供程序化调用者使用；不发给模型。
  , usage :: Maybe Usage
  -- ^ 工具自身这一次执行的词元用量（若有）；不计入主上下文的用量。
  , isError :: Bool
  -- ^ 以失败告终，但不抛异常：模型把 @content@ 看作出错的结果，@details@ 与 @structuredContent@ 照常保留。
  , terminate :: Bool
  -- ^ 提示智能体在本批工具之后停下；只有本批的全部结果都设置它才生效。
  }
  deriving stock (Eq, Show, Generic)

-- | 成功的结果：只有内容。
toolResult :: [ToolResultContent] -> ToolResult
toolResult content =
  ToolResult
    { content
    , details = Nothing
    , structuredContent = Nothing
    , usage = Nothing
    , isError = False
    , terminate = False
    }

-- | 出错的结果：一条说明文本，细节是空对象。
errorToolResult :: Text -> ToolResult
errorToolResult message =
  (toolResult [mkText message]){details = Just emptyObjectValue, isError = True}

{- | 工具在执行过程中报告部分结果的回调。只在这一次 @execute@ 期间有效：
工具返回之后再调用没有效果。
-}
newtype ToolUpdate = ToolUpdate {sendUpdate :: ToolResult -> IO ()}

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

-- | 一批工具调用的执行模式。
data ToolExecutionMode
  = -- | 逐个准备、执行、收尾。
    Sequential
  | -- | 依次准备，然后并发执行允许并发的调用。
    Parallel
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 一个副作用其持久化意图已经存在、但结果未知时，该如何重放。
data Replay
  = -- | 不重放。
    Never
  | -- | 可以安全重放。
    Safe
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | 可执行的工具。
data AgentTool p = AgentTool
  { name :: Text
  , label :: Text
  -- ^ 供界面显示的名字。
  , description :: Text
  , params :: Params p
  , constrainedSampling :: Maybe ConstrainedSampling
  -- ^ 提供方一侧的受限采样配置。
  , prepareArguments :: Maybe (JsonObject -> IO JsonObject)
  {- ^ 按模式校验之前，对模型原始参数做兼容性修补的垫片；必须返回符合模式的对象。
  抛出异常等同于校验失败。
  -}
  , outputSchema :: Maybe JsonValue
  -- ^ 成功结果的 @structuredContent@ 的 JSON Schema。声明了它的工具应当总是给出 @structuredContent@。
  , replay :: Maybe Replay
  -- ^ 重放策略。
  , executionMode :: Maybe ToolExecutionMode
  -- ^ 本工具的执行模式覆盖；缺省用全局设置。
  , execute :: Text -> p -> AbortSignal -> ToolUpdate -> IO ToolResult
  {- ^ 执行一次调用：调用编号、校验过的参数、中止信号、部分结果回调。
  失败时抛出异常，或返回 @isError@ 为 @True@ 的结果；不要只把失败写进 @content@。
  -}
  }

-- | 最小的工具：名称、描述、参数与执行函数。标签取名称，其余取缺省。
agentTool :: Text -> Text -> Params p -> (Text -> p -> AbortSignal -> ToolUpdate -> IO ToolResult) -> AgentTool p
agentTool name description params execute =
  AgentTool
    { name
    , label = name
    , description
    , params
    , constrainedSampling = Nothing
    , prepareArguments = Nothing
    , outputSchema = Nothing
    , replay = Nothing
    , executionMode = Nothing
    , execute
    }

-- | 发给模型、写进对话记录的声明。
toolDeclaration :: AgentTool p -> Tool
toolDeclaration tool =
  Tool
    { name = tool.name
    , description = tool.description
    , parameters = tool.params.paramsSchema
    , constrainedSampling = tool.constrainedSampling
    }

--------------------------------------------------------------------------------
-- 编译
--------------------------------------------------------------------------------

-- | 一个工具，连同由它的参数模式编译出的校验器。构造器不导出：校验器只能来自 @compileTool@。
data SomeTool = forall p. SomeTool (AgentTool p) CoercingValidator

{- | 编译工具参数模式时的选项：标准格式检查；悬空的 @\\$ref@ 只让它所在之处校验失败
（来自其他系统例如 MCP 服务器的模式，引用可能落空）。
-}
toolCompileOptions :: CompileOptions
toolCompileOptions =
  defaultCompileOptions
    { formats = standardFormats
    , unresolvedRefs = RejectUnresolved
    }

{- | 编译工具的参数模式。

上游在首次调用时才编译模式并缓存在工具上，残缺的模式要到那时才作为工具的错误结果出现；
这里提前到定义工具的时候。
-}
compileTool :: AgentTool p -> Either CompileError SomeTool
compileTool tool = case compileCoercing toolCompileOptions tool.params.paramsSchema of
  Left compileError -> Left compileError
  Right validator -> Right (SomeTool tool validator)

-- | 取出工具与它的校验器。回调对参数类型多态，拿到的工具与校验器属于同一个 @p@。
withSomeTool :: SomeTool -> (forall p. AgentTool p -> CoercingValidator -> r) -> r
withSomeTool (SomeTool tool validator) use = use tool validator

-- | 工具名。
someToolName :: SomeTool -> Text
someToolName some = withSomeTool some \tool _validator -> tool.name

-- | 工具的显示标签。
someToolLabel :: SomeTool -> Text
someToolLabel some = withSomeTool some \tool _validator -> tool.label

-- | 工具自己的执行模式覆盖。
someToolExecutionMode :: SomeTool -> Maybe ToolExecutionMode
someToolExecutionMode some = withSomeTool some \tool _validator -> tool.executionMode

-- | 发给模型的声明。
someToolDeclaration :: SomeTool -> Tool
someToolDeclaration some = withSomeTool some \tool _validator -> toolDeclaration tool

--------------------------------------------------------------------------------
-- 已校验的调用
--------------------------------------------------------------------------------

-- | 一个通过了模式校验的工具调用。参数是为 @preparedTool@ 准备的，只能交给它执行。
data Prepared p = Prepared
  { preparedTool :: AgentTool p
  , preparedCall :: ToolCall
  -- ^ 交给 @execute@ 的调用：编号与名称来自模型，参数是垫片修补之后的。
  , preparedArguments :: JsonValue
  -- ^ 强制转换并通过模式校验的参数；钩子可以改写它。
  }

{- | 准备一次调用：先应用工具的参数垫片，再按工具的模式校验。失败时返回给模型看的说明。

@validator@ 必须是用这个工具的模式编译出的校验器（@SomeTool@ 保证了这一点）。
-}
prepare :: CoercingValidator -> AgentTool p -> ToolCall -> IO (Either Text (Prepared p))
prepare validator tool modelCall = do
  preparedCall <- case tool.prepareArguments of
    Nothing -> pure modelCall
    Just fixup -> do
      fixed <- fixup modelCall.toolCallArguments
      pure modelCall{toolCallArguments = fixed}
  pure (Prepared tool preparedCall <$> validateToolArguments validator (toolDeclaration tool) preparedCall)

{- | 换用给定的参数，不再按模式校验——改写参数的钩子对结果负有责任。
新参数只经工具的解码器转换。
-}
rewriteArguments :: JsonValue -> Prepared p -> Prepared p
rewriteArguments arguments prepared = prepared{preparedArguments = arguments}

-- | 执行已校验的调用。解码失败是工具定义的编程错误（模式与解码器不一致），报告为出错的结果。
executePrepared :: Prepared p -> AbortSignal -> ToolUpdate -> IO ToolResult
executePrepared prepared signal update =
  case prepared.preparedTool.params.paramsDecode prepared.preparedArguments of
    Left message ->
      pure
        ( errorToolResult
            ( "工具 \""
                <> prepared.preparedTool.name
                <> "\" 的参数通过了模式校验，"
                <> "却无法解码为工具需要的类型："
                <> message
            )
        )
    Right value -> prepared.preparedTool.execute prepared.preparedCall.toolCallId value signal update

-- | 存在量化的已校验调用：参数的类型只有准备它的工具知道。
data SomePrepared = forall p. SomePrepared (Prepared p)

-- | 准备对某个工具的一次调用（见 @prepare@）。
prepareSome :: SomeTool -> ToolCall -> IO (Either Text SomePrepared)
prepareSome some modelCall =
  withSomeTool some \tool validator -> fmap (fmap SomePrepared) (prepare validator tool modelCall)

-- | 钩子改写了参数：换用新的参数，不再按模式校验。
rewriteSomeArguments :: JsonValue -> SomePrepared -> SomePrepared
rewriteSomeArguments arguments (SomePrepared prepared) = SomePrepared (rewriteArguments arguments prepared)

-- | 交给 @execute@ 的调用。
somePreparedCall :: SomePrepared -> ToolCall
somePreparedCall (SomePrepared prepared) = prepared.preparedCall

-- | 通过了模式校验的参数。
somePreparedArguments :: SomePrepared -> JsonValue
somePreparedArguments (SomePrepared prepared) = prepared.preparedArguments

-- | 执行存在量化的已校验调用（见 @executePrepared@）。
executeSomePrepared :: SomePrepared -> AbortSignal -> ToolUpdate -> IO ToolResult
executeSomePrepared (SomePrepared prepared) = executePrepared prepared
