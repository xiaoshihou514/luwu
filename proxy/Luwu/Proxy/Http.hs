-- | 代理流函数的 HTTP 传输（骨架）。
module Luwu.Proxy.Http (placeholder) where

import Network.HTTP.Client qualified as H
import Network.HTTP.Client.TLS qualified as TLS

placeholder :: Int
placeholder = H.managerIdleConnectionCount H.defaultManagerSettings + H.managerIdleConnectionCount TLS.tlsManagerSettings
