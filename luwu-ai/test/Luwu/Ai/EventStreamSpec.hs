module Luwu.Ai.EventStreamSpec (spec) where

import Control.Concurrent.Async (async, mapConcurrently_, wait)
import Control.Exception (ErrorCall (..), toException)
import Control.Monad (void)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Maybe (isJust)
import Luwu.Ai.Content (mkText)
import Luwu.Ai.Event (AssistantMessageEvent (..))
import Luwu.Ai.EventStream
import Luwu.Ai.Message (AssistantMessage (..), DoneReason (..), ErrorReason (..), assistantMessage)
import Luwu.Ai.Model (Api (..), ProviderId (..))
import Luwu.Ai.Time (Milliseconds (..), Timestamp (..), currentTimestamp)
import System.Timeout (timeout)
import Test.Hspec

-- | 测试用的事件：带编号的事件，或携带最终数值的结束事件。
data TestEvent = Tick Int | Finish Int
  deriving stock (Eq, Show)

testSpec :: EventSpec TestEvent Int
testSpec =
  EventSpec
    { isComplete = \case
        Finish _ -> True
        Tick _ -> False
    , extractResult = \case
        Finish result -> result
        Tick number -> number
    , onPush = pure
    , onClose = pure
    }

testApi :: Api
testApi = Api "openai-responses"

testProvider :: ProviderId
testProvider = ProviderId "openai"

-- | 带当前时间戳的助手消息。
freshMessage :: IO AssistantMessage
freshMessage = do
  now <- currentTimestamp
  pure (assistantMessage now testApi testProvider "mock" [mkText "hello"])

spec :: Spec
spec = do
  describe "事件流" $ do
    it "按推入顺序交付事件，结束后 next 返回 Nothing" $ do
      stream <- newEventStream testSpec
      push stream (Tick 1)
      push stream (Tick 2)
      next stream `shouldReturn` Just (Tick 1)
      push stream (Finish 9)
      next stream `shouldReturn` Just (Tick 2)
      next stream `shouldReturn` Just (Finish 9)
      next stream `shouldReturn` Nothing

    it "结束事件了结最终结果，之后推入的事件被忽略" $ do
      stream <- newEventStream testSpec
      push stream (Finish 7)
      push stream (Tick 1)
      awaitResult stream `shouldReturn` (7 :: Int)
      streamToList stream `shouldReturn` [Finish 7]

    it "事件到来之前 next 一直等待" $ do
      stream <- newEventStream testSpec
      outcome <- timeout 50000 (next stream)
      outcome `shouldBe` Nothing

    it "close 给出结果时了结最终结果；已入队的事件仍会被取完" $ do
      stream <- newEventStream testSpec
      push stream (Tick 1)
      close stream (Just 5)
      next stream `shouldReturn` Just (Tick 1)
      next stream `shouldReturn` Nothing
      awaitResult stream `shouldReturn` (5 :: Int)

    it "既无结束事件也无结果的 close，awaitResult 一直等待" $ do
      stream <- newEventStream testSpec
      close stream Nothing
      outcome <- timeout 50000 (awaitResult stream)
      outcome `shouldBe` Nothing

    it "先到的结果生效：结束事件之后 close 给出的结果被忽略" $ do
      stream <- newEventStream testSpec
      push stream (Finish 1)
      close stream (Just 2)
      awaitResult stream `shouldReturn` (1 :: Int)

    it "onPush 在推入前改写事件，onClose 在 close 时改写结果" $ do
      let renumber = \case
            Tick number -> Tick (number + 100)
            other -> other
      stream <- newEventStream testSpec{onPush = pure . renumber, onClose = pure . (+ 1000)}
      push stream (Tick 1)
      close stream (Just 5)
      next stream `shouldReturn` Just (Tick 101)
      awaitResult stream `shouldReturn` (1005 :: Int)

    it "流结束后不再调用 onPush" $ do
      pushes <- newIORef (0 :: Int)
      let counting event = modifyIORef' pushes (+ 1) >> pure event
      stream <- newEventStream testSpec{onPush = counting}
      close stream Nothing
      push stream (Tick 1)
      readIORef pushes `shouldReturn` 0

    it "close 唤醒正在等待的消费者" $ do
      stream <- newEventStream testSpec
      waiter <- async (next stream)
      close stream Nothing
      outcome <- timeout 1000000 (wait waiter)
      outcome `shouldBe` Just Nothing

    it "生产者以异常终止：取完已入队的事件后，next 与 awaitResult 抛出该异常" $ do
      stream <- newEventStream testSpec
      push stream (Tick 1)
      failWith stream (toException (ErrorCall "boom"))
      push stream (Tick 2)
      next stream `shouldReturn` Just (Tick 1)
      void (next stream) `shouldThrow` errorCall "boom"
      void (next stream) `shouldThrow` errorCall "boom"
      awaitResult stream `shouldThrow` errorCall "boom"

    it "已结束的流忽略 failWith" $ do
      stream <- newEventStream testSpec
      push stream (Finish 3)
      failWith stream (toException (ErrorCall "late"))
      awaitResult stream `shouldReturn` (3 :: Int)
      -- 已入队的结束事件照常交付，之后才结束；失败没有覆盖已经了结的结果。
      next stream `shouldReturn` Just (Finish 3)
      next stream `shouldReturn` Nothing

    it "多个线程同时推入不丢事件" $ do
      stream <- newEventStream testSpec
      mapConcurrently_ (push stream . Tick) [1 .. 200 :: Int]
      close stream (Just 0)
      events <- streamToList stream
      sort [number | Tick number <- events] `shouldBe` [1 .. 200]

  describe "助手消息事件流" $ do
    it "结束事件里的消息获得 durationMs，事件与结果拿到的是同一个带时长的消息" $ do
      stream <- newAssistantMessageEventStream
      message <- freshMessage
      push stream (Done Stop message)
      awaited <- awaitResult stream
      event <- next stream
      case event of
        Just (Done _ delivered) -> delivered `shouldBe` awaited
        other -> expectationFailure ("期望 Done 事件，实际是 " ++ show other)
      durationMs awaited `shouldSatisfy` isJust

    it "已经带有 durationMs 的消息保持不变" $ do
      stream <- newAssistantMessageEventStream
      message <- freshMessage
      push stream (Error Errored message{durationMs = Just (Milliseconds 5)})
      (durationMs <$> awaitResult stream) `shouldReturn` Just (Milliseconds 5)

    it "timestamp 早于流创建时间的消息不计时" $ do
      stream <- newAssistantMessageEventStream
      message <- freshMessage
      let earlier = message{timestamp = Timestamp (message.timestamp.timestampMillis - 100000)}
      push stream (Done Stop earlier)
      (durationMs <$> awaitResult stream) `shouldReturn` Nothing

    it "close 给出的结果也计时" $ do
      stream <- newAssistantMessageEventStream
      message <- freshMessage
      close stream (Just message)
      (isJust . durationMs <$> awaitResult stream) `shouldReturn` True
