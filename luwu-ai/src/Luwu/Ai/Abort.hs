{- | 中止信号：一次运行向工具、钩子与流函数传达"请停下"的方式。

对应 Web 标准的 AbortSignal / AbortController。与浏览器的一点不同：
给一个已经中止的信号登记回调时，回调会立刻执行，这样使用方不必先检查再登记
（那样会在两步之间留下竞态窗口）。
-}
module Luwu.Ai.Abort (
  AbortSignal,
  AbortController (..),
  newAbortController,
  abort,
  isAborted,
  onAbort,
) where

import Control.Concurrent.STM
import Data.IntMap (IntMap)
import Data.IntMap qualified as IntMap
import Prelude

-- | 中止信号的内部状态。
data AbortState = AbortState
  { aborted :: !Bool
  , nextListenerId :: !Int
  , listeners :: !(IntMap (IO ()))
  }

-- | 中止信号。只能由 @newAbortController@ 创建，只能通过对应的 @AbortController@ 触发。
newtype AbortSignal = AbortSignal (TVar AbortState)

-- | 中止控制器：持有一个信号，并有权触发它。
newtype AbortController = AbortController {signal :: AbortSignal}

instance Show AbortSignal where
  show _ = "<AbortSignal>"

instance Show AbortController where
  show _ = "<AbortController>"

-- | 新建一个尚未中止的信号及其控制器。
newAbortController :: IO AbortController
newAbortController =
  AbortController . AbortSignal
    <$> newTVarIO AbortState{aborted = False, nextListenerId = 0, listeners = IntMap.empty}

{- | 触发信号。对已中止的信号没有效果。已登记的回调在本次调用中依次执行；
某个回调抛出异常时，其后的回调不再执行。
-}
abort :: AbortController -> IO ()
abort (AbortController (AbortSignal ref)) = do
  pending <- atomically $ do
    state <- readTVar ref
    if state.aborted
      then pure Nothing
      else do
        writeTVar ref state{aborted = True, listeners = IntMap.empty}
        pure (Just (IntMap.elems state.listeners))
  maybe (pure ()) sequence_ pending

-- | 信号是否已触发。
isAborted :: AbortSignal -> IO Bool
isAborted (AbortSignal ref) = aborted <$> readTVarIO ref

{- | 登记信号触发时执行的动作，返回撤销登记的动作。信号已经触发时动作立刻执行，
返回的撤销动作不做任何事。
-}
onAbort :: AbortSignal -> IO () -> IO (IO ())
onAbort (AbortSignal ref) action = do
  outcome <- atomically $ do
    state <- readTVar ref
    if state.aborted
      then pure Nothing
      else do
        let listenerId = state.nextListenerId
        writeTVar ref state{nextListenerId = listenerId + 1, listeners = IntMap.insert listenerId action state.listeners}
        pure (Just listenerId)
  case outcome of
    Nothing -> action >> pure (pure ())
    Just listenerId ->
      pure . atomically $
        modifyTVar' ref $
          \state -> state{listeners = IntMap.delete listenerId state.listeners}
