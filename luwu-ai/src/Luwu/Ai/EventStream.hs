{- | 事件流：推入式的队列，带结束语义与"最终结果"。

对应上游 pi-ai 的 EventStream 与 AssistantMessageEventStream。上游的消费者用异步迭代器拉取事件，
用 @result()@ 等待最终结果；这里对应 'next' 与 'awaitResult'。流本身用 STM 实现，
推入与等待都可以从多个线程同时进行。
-}
module Luwu.Ai.EventStream (
  -- * 通用事件流
  EventStream,
  EventSpec (..),
  newEventStream,
  push,
  close,
  failWith,
  next,
  awaitResult,
  streamToList,

  -- * 助手消息事件流
  AssistantMessageEventStream,
  newAssistantMessageEventStream,
) where

import Control.Concurrent.STM
import Control.Exception (SomeException)
import Control.Monad (unless, when)
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Luwu.Ai.Event (AssistantMessageEvent (..), eventMessage, isTerminalEvent)
import Luwu.Ai.Message (AssistantMessage (..))
import Luwu.Ai.Time (Milliseconds, Timestamp, currentTimestamp, monotonicMilliseconds)
import Prelude

-- | 一类事件的结束规则，以及推入、关闭时的预处理。
data EventSpec e r = EventSpec
  { isComplete :: e -> Bool
  -- ^ 该事件是否为结束事件。
  , extractResult :: e -> r
  -- ^ 结束事件携带的最终结果。只在该事件满足 'isComplete' 时调用。
  , onPush :: e -> IO e
  -- ^ 推入之前的预处理，可以改写事件。流已经结束时不调用。
  , onClose :: r -> IO r
  -- ^ 'close' 给出结果时的预处理。流此前已经结束时不调用。
  }

-- | 事件流。@e@ 是事件，@r@ 是最终结果。
data EventStream e r = EventStream
  { spec :: EventSpec e r
  , pending :: TVar (Seq e)
  -- ^ 已推入、尚未被取走的事件。
  , done :: TVar Bool
  -- ^ 流是否已经结束：不再接受事件。
  , result :: TVar (Maybe (Either SomeException r))
  -- ^ 最终结果：尚未了结时为 @Nothing@。
  }

-- | 新建一个空的事件流。
newEventStream :: EventSpec e r -> IO (EventStream e r)
newEventStream spec =
  EventStream spec
    <$> newTVarIO Seq.empty
    <*> newTVarIO False
    <*> newTVarIO Nothing

{- | 推入一个事件。流已经结束则忽略。

结束事件了结最终结果，之后流不再接受事件。该事件与其他事件一样交给消费者。
-}
push :: EventStream e r -> e -> IO ()
push stream event = do
  alreadyDone <- readTVarIO stream.done
  unless alreadyDone $ do
    event' <- stream.spec.onPush event
    atomically $ do
      stillOpen <- not <$> readTVar stream.done
      when stillOpen $ do
        when (stream.spec.isComplete event') $ do
          writeTVar stream.done True
          settle stream (Right (stream.spec.extractResult event'))
        modifyTVar' stream.pending (|> event')

{- | 结束流，可给出最终结果（上游的 @end@）。

结束之前已推入的事件仍会被 'next' 依次取出。既没有结束事件、也没有给出结果的流，
'awaitResult' 会一直等待。
-}
close :: EventStream e r -> Maybe r -> IO ()
close stream finalResult = do
  alreadyDone <- readTVarIO stream.done
  timed <- if alreadyDone then pure finalResult else traverse stream.spec.onClose finalResult
  atomically $ do
    writeTVar stream.done True
    maybe (pure ()) (settle stream . Right) timed

{- | 后台生产者以异常终止：结束流，并把异常交给消费者（luwu 的扩展）。
已推入的事件仍会被取出，之后 'next' 与 'awaitResult' 抛出该异常。流已经结束则忽略。
-}
failWith :: EventStream e r -> SomeException -> IO ()
failWith stream exception = atomically $ do
  alreadyDone <- readTVar stream.done
  unless alreadyDone $ do
    writeTVar stream.done True
    settle stream (Left exception)

-- | 取下一个事件。流结束且事件取完之后返回 @Nothing@；生产者以异常终止时，在事件取完后抛出该异常。
next :: EventStream e r -> IO (Maybe e)
next stream = atomically $ do
  queue <- readTVar stream.pending
  case Seq.viewl queue of
    event Seq.:< rest -> writeTVar stream.pending rest >> pure (Just event)
    Seq.EmptyL -> do
      alreadyDone <- readTVar stream.done
      if not alreadyDone
        then retry
        else do
          outcome <- readTVar stream.result
          case outcome of
            Just (Left exception) -> throwSTM exception
            _ -> pure Nothing

-- | 等待最终结果。生产者以异常终止时抛出该异常。
awaitResult :: EventStream e r -> IO r
awaitResult stream = atomically $ do
  outcome <- readTVar stream.result
  maybe retry (either throwSTM pure) outcome

-- | 取完全部事件，直到流结束。
streamToList :: EventStream e r -> IO [e]
streamToList stream = next stream >>= maybe (pure []) (\event -> (event :) <$> streamToList stream)

-- | 了结最终结果。先到的结果生效。
settle :: EventStream e r -> Either SomeException r -> STM ()
settle stream outcome = modifyTVar' stream.result (\existing -> Just (fromMaybe outcome existing))

--------------------------------------------------------------------------------
-- 助手消息事件流
--------------------------------------------------------------------------------

-- | 一次助手响应的事件流，最终结果是那条助手消息。
type AssistantMessageEventStream = EventStream AssistantMessageEvent AssistantMessage

{- | 新建一个助手消息事件流，并开始为这条响应计时。

结束事件里的消息、或 'close' 给出的结果消息，获得 @durationMs@——除非消息已经带有 @durationMs@，
或它的 @timestamp@ 早于流的创建时间（说明响应在别处已经开始，例如延迟取回的结果，因此不计时）。
时长由单调时钟测得。
-}
newAssistantMessageEventStream :: IO AssistantMessageEventStream
newAssistantMessageEventStream = do
  startedAt <- currentTimestamp
  startedMono <- monotonicMilliseconds
  newEventStream
    EventSpec
      { isComplete = isTerminalEvent
      , extractResult = eventMessage
      , onPush = \event -> case event of
          Done reason message -> Done reason <$> time startedAt startedMono message
          Error reason message -> Error reason <$> time startedAt startedMono message
          other -> pure other
      , onClose = time startedAt startedMono
      }
 where
  time :: Timestamp -> Milliseconds -> AssistantMessage -> IO AssistantMessage
  time startedAt startedMono message
    | Just _ <- message.durationMs = pure message
    | message.timestamp < startedAt = pure message
    | otherwise = do
        now <- monotonicMilliseconds
        pure message{durationMs = Just (max 0 (now - startedMono))}
