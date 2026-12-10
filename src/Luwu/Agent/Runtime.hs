-- | 智能体循环与 Agent 共用的运行期辅助：异常的文本、异步异常的放行、事件接收端的串行化。
module Luwu.Agent.Runtime (
  exceptionMessage,
  rethrowIfAsync,
  serializedSink,
) where

import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), SomeAsyncException, SomeException, displayException, fromException, throwIO)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu.Agent.Event (AgentEventSink)
import Prelude

{- | 给模型或界面看的异常说明：对应 JavaScript 的 @error.message@。

'ErrorCall' 只取消息本身（不含调用栈）；其他异常取 @displayException@，自定义异常类型可以实现它
来控制显示的文本。
-}
exceptionMessage :: SomeException -> Text
exceptionMessage exception = case fromException exception of
  Just (ErrorCall message) -> T.pack message
  Nothing -> T.pack (displayException exception)

-- | 异步异常（线程被杀、用户中断、超时）原样重新抛出；同步异常交给回调处理。
rethrowIfAsync :: SomeException -> IO a -> IO a
rethrowIfAsync exception handler = case fromException exception of
  Just (async :: SomeAsyncException) -> throwIO async
  Nothing -> handler

{- | 把可能并发的事件交付变成依次交付：上一次返回之前不交付下一个事件。

并发执行的工具从各自的线程发出事件，接收端不必自己保证线程安全。
-}
serializedSink :: AgentEventSink c -> IO (AgentEventSink c)
serializedSink sink = do
  lock <- newMVar ()
  pure \event -> withMVar lock (\_ -> sink event)
