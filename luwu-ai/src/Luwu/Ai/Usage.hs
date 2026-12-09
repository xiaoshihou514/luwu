-- | 一次模型请求的词元用量与费用。
module Luwu.Ai.Usage (
  -- * 用量
  Usage (..),
  emptyUsage,

  -- * 费用
  Cost (..),
  zeroCost,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import GHC.Generics (Generic)
import Luwu.Ai.Json (recordParseJSON, recordToEncoding, recordToJSON)
import Prelude

-- | 词元用量。@Maybe@ 字段只在一部分提供方上报时出现。
data Usage = Usage
  { input :: !Int
  -- ^ 输入词元数。
  , output :: !Int
  -- ^ 输出词元数；已包含 @reasoning@ 与 @imageOutput@。
  , cacheRead :: !Int
  -- ^ 缓存命中的输入词元数。
  , cacheWrite :: !Int
  -- ^ 写入缓存的输入词元数。
  , cacheWrite1h :: Maybe Int
  -- ^ @cacheWrite@ 中按 1 小时保留期写入的部分。仅 Anthropic 上报这一拆分。
  , reasoning :: Maybe Int
  -- ^ 推理词元数，是 @output@ 的子集。
  , imageOutput :: Maybe Int
  -- ^ 图像输出词元数，是 @output@ 的子集。
  , totalTokens :: !Int
  -- ^ 总词元数。
  , cost :: !Cost
  }
  deriving stock (Eq, Show, Generic)

-- | 全部为零的用量。
emptyUsage :: Usage
emptyUsage =
  Usage
    { input = 0
    , output = 0
    , cacheRead = 0
    , cacheWrite = 0
    , cacheWrite1h = Nothing
    , reasoning = Nothing
    , imageOutput = Nothing
    , totalTokens = 0
    , cost = zeroCost
    }

instance ToJSON Usage where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON Usage where
  parseJSON = recordParseJSON

-- | 以美元计的费用。前四项由模型目录的单价推算。
data Cost = Cost
  { input :: !Double
  , output :: !Double
  , cacheRead :: !Double
  , cacheWrite :: !Double
  , total :: !Double
  -- ^ 目前可得的最佳总额：提供方上报的实付费用，否则为目录估算。
  , totalFromProvider :: Maybe Bool
  -- ^ @Just True@ 表示 @total@ 是提供方上报的实付费用；缺省视为 @False@。
  }
  deriving stock (Eq, Show, Generic)

-- | 全部为零的费用。
zeroCost :: Cost
zeroCost =
  Cost{input = 0, output = 0, cacheRead = 0, cacheWrite = 0, total = 0, totalFromProvider = Nothing}

instance ToJSON Cost where
  toJSON = recordToJSON
  toEncoding = recordToEncoding

instance FromJSON Cost where
  parseJSON = recordParseJSON
