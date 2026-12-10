{- | 契约层用到的时间量：Unix 时间戳（毫秒）与单调时钟测得的时长（毫秒）。

上游用 @number@ 表示两者；这里各自包一层新类型，避免把时间戳、时长与词元数混用。
-}
module Luwu.Ai.Time (
  -- * Unix 时间戳
  Timestamp (..),
  currentTimestamp,

  -- * 时长
  Milliseconds (..),
  monotonicMilliseconds,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Prelude

-- | Unix 时间戳，单位毫秒，对应 JavaScript 的 @Date.now()@。
newtype Timestamp = Timestamp {timestampMillis :: Int}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Enum, ToJSON, FromJSON)

-- | 当前时间。会话消息的 @timestamp@ 字段用它生成。
currentTimestamp :: IO Timestamp
currentTimestamp = Timestamp . round . (* 1000) <$> getPOSIXTime

-- | 以毫秒计的时长，例如工具的 @execute@ 耗时。
newtype Milliseconds = Milliseconds {milliseconds :: Int}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Enum, Num, ToJSON, FromJSON)

-- | 单调时钟的当前读数。两次读数之差不受系统时间调整的影响。
monotonicMilliseconds :: IO Milliseconds
monotonicMilliseconds = Milliseconds . (`div` 1_000_000) . fromIntegral <$> getMonotonicTimeNSec
