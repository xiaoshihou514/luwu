module Luwu.Proxy.HttpSpec (spec) where

import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Concurrent.Async (Async, cancel, waitCatch, withAsync)
import Control.Exception (bracket, bracketOnError, displayException, finally, fromException, throwIO)
import Control.Monad (forM_, void, when)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C8
import Data.Text qualified as T
import Luwu.Ai.Abort (abort, newAbortController, signal)
import Luwu.Ai.Http (HttpRequest (..), HttpResponse (..), responseChunks, responseHeader)
import Luwu.Proxy.Http (HttpFetchAborted (..), httpFetch)
import Network.HTTP.Client qualified as H
import Network.Socket qualified as N
import Network.Socket.ByteString qualified as NB
import System.Timeout (timeout)
import Test.Hspec

-- | 等待的上限（微秒）。正常情况下这些等待在几毫秒内结束，上限只是防止用例挂死。
waitLimit :: Int
waitLimit = 10_000_000

spec :: Spec
spec = beforeAll newTestManager $ describe "Luwu.Proxy.Http" $ do
  describe "请求与响应" $ do
    it "把方法、地址、请求头和请求体发出去，并交回状态行与响应头" $ \manager ->
      withServer
        (Reply "HTTP/1.1 201 Created" [("Content-Type", "text/plain"), ("X-Mixed-Case", "yes"), ("Content-Length", "3")] ["abc"])
        $ \server -> do
          response <- httpFetch manager (sampleRequest server.url)
          received <- within waitLimit server.nextRequest
          received.method `shouldBe` "POST"
          received.target `shouldBe` "/api/stream?x=1"
          received.headers
            `shouldSatisfy` \headerList ->
              ("Host", C8.pack (drop (length ("http://" :: String)) server.url)) `elem` headerList
                && ("Authorization", "Bearer secret") `elem` headerList
                && ("Content-Type", "application/json") `elem` headerList
                && ("X-Custom-Header", "Keep-Case") `elem` headerList
                && ("Content-Length", C8.pack (show (B.length sampleBody))) `elem` headerList
          received.body `shouldBe` sampleBody
          response.responseStatus `shouldBe` 201
          response.responseStatusText `shouldBe` "Created"
          -- 头名保留服务器发来时的大小写
          response.responseHeaders
            `shouldBe` KeyMap.fromList
              [("Connection", "close"), ("Content-Length", "3"), ("Content-Type", "text/plain"), ("X-Mixed-Case", "yes")]
          responseHeader "X-MiXeD-cAsE" response `shouldBe` Just "yes"
          within waitLimit (drain response.responseChunks) `shouldReturn` ["abc"]
    it "没有请求体时不带 Content-Length" $ \manager ->
      withServer (Reply "HTTP/1.1 200 OK" [("Content-Length", "0")] []) $ \server -> do
        response <-
          httpFetch
            manager
            (sampleRequest server.url){requestMethod = "GET", requestBody = Nothing}
        received <- within waitLimit server.nextRequest
        received.method `shouldBe` "GET"
        lookup "Content-Length" received.headers `shouldBe` Nothing
        received.body `shouldBe` ""
        response.responseStatus `shouldBe` 200
        within waitLimit (drain response.responseChunks) `shouldReturn` []
    it "地址无效时以 HttpException 报告" $ \manager ->
      httpFetch manager (sampleRequest "not a url") `shouldThrow` isInvalidUrl
  describe "响应正文" $ do
    it "正文分成多片到达时依次交出每一片，读完返回 Nothing，再读仍是 Nothing" $ \manager ->
      withServer (Reply "HTTP/1.1 200 OK" [("Content-Length", "10")] ["hello", "wo", "rld"]) $ \server -> do
        response <- httpFetch manager (sampleRequest server.url)
        within waitLimit (responseChunks response) `shouldReturn` Just "hello"
        server.sendNextPart
        within waitLimit (responseChunks response) `shouldReturn` Just "wo"
        server.sendNextPart
        within waitLimit (responseChunks response) `shouldReturn` Just "rld"
        within waitLimit (responseChunks response) `shouldReturn` Nothing
        within waitLimit (responseChunks response) `shouldReturn` Nothing
        -- 读完就释放连接
        within waitLimit server.waitForClientClose
    it "按块传输的正文同样逐片交出" $ \manager ->
      withServer
        (Reply "HTTP/1.1 200 OK" [("Transfer-Encoding", "chunked")] ["5\r\nhello\r\n", "5\r\nworld\r\n", "0\r\n\r\n"])
        $ \server -> do
          response <- httpFetch manager (sampleRequest server.url)
          within waitLimit (responseChunks response) `shouldReturn` Just "hello"
          server.sendNextPart
          within waitLimit (responseChunks response) `shouldReturn` Just "world"
          server.sendNextPart
          within waitLimit (responseChunks response) `shouldReturn` Nothing
          within waitLimit server.waitForClientClose
  describe "状态码" $ do
    it "404 之类的错误状态码不抛异常，照常返回响应" $ \manager ->
      withServer
        (Reply "HTTP/1.1 404 Not Found" [("Content-Type", "text/plain"), ("Content-Length", "9")] ["not found"])
        $ \server -> do
          response <- httpFetch manager (sampleRequest server.url)
          response.responseStatus `shouldBe` 404
          response.responseStatusText `shouldBe` "Not Found"
          within waitLimit (drain response.responseChunks) `shouldReturn` ["not found"]
  describe "中止" $ do
    it "服务器迟迟不响应时，中止信号让 httpFetch 及时以异常返回" $ \manager ->
      withServer Stall $ \server -> do
        controller <- newAbortController
        withAsync
          (httpFetch manager (sampleRequest server.url){requestSignal = Just controller.signal})
          $ \fetching -> do
            -- 等服务器确实收到请求再中止
            _ <- within waitLimit server.nextRequest
            abort controller
            within waitLimit (shouldEndWithAbort fetching)
            within waitLimit server.waitForClientClose
    it "读正文途中中止，responseChunks 以异常返回并释放连接" $ \manager ->
      withServer (Reply "HTTP/1.1 200 OK" [("Content-Length", "100")] ["partial"]) $ \server -> do
        controller <- newAbortController
        response <- httpFetch manager (sampleRequest server.url){requestSignal = Just controller.signal}
        within waitLimit (responseChunks response) `shouldReturn` Just "partial"
        withAsync (responseChunks response) $ \reading -> do
          -- 正文说好有 100 字节，服务器却不再发：这次读只能靠中止结束
          abort controller
          within waitLimit (shouldEndWithAbort reading)
          within waitLimit server.waitForClientClose
        responseChunks response `shouldThrow` (== HttpFetchAborted)
    it "两次读之间触发中止，下一次读抛出异常并释放连接" $ \manager ->
      withServer (Reply "HTTP/1.1 200 OK" [("Content-Length", "100")] ["partial"]) $ \server -> do
        controller <- newAbortController
        response <- httpFetch manager (sampleRequest server.url){requestSignal = Just controller.signal}
        within waitLimit (responseChunks response) `shouldReturn` Just "partial"
        abort controller
        responseChunks response `shouldThrow` (== HttpFetchAborted)
        within waitLimit server.waitForClientClose
    it "信号已经触发时不再发请求，直接抛出异常" $ \manager -> do
      controller <- newAbortController
      abort controller
      let request = (sampleRequest "http://127.0.0.1:9"){requestSignal = Just controller.signal}
      httpFetch manager request `shouldThrow` (== HttpFetchAborted)

-- | 一个典型的代理请求：带鉴权头和 JSON 正文的 POST。
sampleRequest :: String -> HttpRequest
sampleRequest baseUrl =
  HttpRequest
    { requestMethod = "POST"
    , requestUrl = T.pack (baseUrl ++ "/api/stream?x=1")
    , requestHeaders =
        KeyMap.fromList
          [ ("Authorization", "Bearer secret")
          , ("Content-Type", "application/json")
          , ("X-Custom-Header", "Keep-Case")
          ]
    , requestBody = Just sampleBody
    , requestSignal = Nothing
    }

sampleBody :: ByteString
sampleBody = "{\"model\":\"m\"}"

-- | 等操作结束，并断言它以 HttpFetchAborted 收场。
shouldEndWithAbort :: Async a -> Expectation
shouldEndWithAbort action =
  waitCatch action >>= \case
    Left exception -> do
      fromException exception `shouldBe` Just HttpFetchAborted
      displayException exception `shouldBe` "HTTP 请求已中止"
    Right _ -> expectationFailure "没有抛出异常"

isInvalidUrl :: H.HttpException -> Bool
isInvalidUrl (H.InvalidUrlException _ _) = True
isInvalidUrl _ = False

-- | 测试用的连接管理器：忽略环境变量里的代理设置，保证请求直连本机。
newTestManager :: IO H.Manager
newTestManager = H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings)

-- | 给等待设上限：超时算用例失败，而不是挂死。
within :: Int -> IO a -> IO a
within micros action = timeout micros action >>= maybe (ioError (userError "等待超时")) pure

-- | 把正文读完。
drain :: IO (Maybe ByteString) -> IO [ByteString]
drain next = do
  chunk <- next
  maybe (pure []) (\head' -> (head' :) <$> drain next) chunk

-- | 服务器收到的一个请求。
data Received = Received
  { method :: !ByteString
  -- ^ 方法，例如 @"POST"@
  , target :: !ByteString
  -- ^ 请求行里的地址，例如 @"/api/stream?x=1"@
  , headers :: ![(ByteString, ByteString)]
  -- ^ 请求头，头名保持原来的大小写
  , body :: !ByteString
  }
  deriving (Eq, Show)

-- | 服务器收到请求之后怎么应答。
data Behavior
  = {- | 写出状态行、响应头（服务器补上 @Connection: close@），再逐片写出正文：
    第一片立刻发，之后每一片等测试调用 'sendNextPart'。正文要自带长度（Content-Length 或分块）。
    -}
    Reply !ByteString ![(ByteString, ByteString)] ![ByteString]
  | -- | 收下请求后不回应，直到客户端断开
    Stall

-- | 测试里的服务器。
data Server = Server
  { url :: !String
  -- ^ @"http://127.0.0.1:端口"@
  , nextRequest :: IO Received
  -- ^ 取回服务器收到的请求，服务器收到之前一直等
  , sendNextPart :: IO ()
  -- ^ 让当前的应答发出下一片正文
  , waitForClientClose :: IO ()
  -- ^ 等到客户端断开连接
  }

{- | 起一个最小的 HTTP/1.1 服务器：监听 127.0.0.1 上的随机端口，按给定的方式应答。
退出时线程与套接字全部收掉。
-}
withServer :: Behavior -> (Server -> IO a) -> IO a
withServer behavior test = bracket listenOn N.close $ \listener -> do
  port <- N.socketPort listener
  requestArrived <- newEmptyMVar
  goOn <- newEmptyMVar
  clientClosed <- newEmptyMVar
  let
    serve conn = do
      received <- readRequest conn
      void (tryPutMVar requestArrived received)
      withAsync (watchClient conn) $ \watcher -> do
        case behavior of
          Stall -> pure ()
          Reply statusLine responseHeaders parts -> writeResponse conn goOn statusLine responseHeaders parts
        void (waitCatch watcher)

    -- 客户端断开后 recv 返回空；http-client 发完请求就不会再写这个连接
    watchClient conn = do
      bytes <- NB.recv conn 4096
      if B.null bytes then putMVar clientClosed () else watchClient conn

    loop = do
      (conn, _) <- N.accept listener
      serve conn `finally` N.close conn
      loop

    server =
      Server
        { url = "http://127.0.0.1:" ++ show port
        , nextRequest = takeMVar requestArrived
        , sendNextPart = putMVar goOn ()
        , waitForClientClose = takeMVar clientClosed
        }

  withAsync loop $ \serving ->
    test server `finally` (cancel serving >> void (waitCatch serving))

listenOn :: IO N.Socket
listenOn = bracketOnError (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \listener -> do
  N.bind listener (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
  N.listen listener 1
  pure listener

-- | 第一片立刻发，之后的每一片等到放行再发。
writeResponse :: N.Socket -> MVar () -> ByteString -> [(ByteString, ByteString)] -> [ByteString] -> IO ()
writeResponse conn goOn statusLine responseHeaders parts = do
  NB.sendAll conn (statusLine <> "\r\n" <> headerBlock <> "\r\n")
  forM_ (zip [1 :: Int ..] parts) $ \(index, part) -> do
    when (index > 1) (takeMVar goOn)
    NB.sendAll conn part
 where
  headerBlock = B.concat [name <> ": " <> value <> "\r\n" | (name, value) <- ("Connection", "close") : responseHeaders]

-- | 读掉请求头（到空行为止），再按 Content-Length 读正文。
readRequest :: N.Socket -> IO Received
readRequest conn = collect []
 where
  collect seen = do
    bytes <- NB.recv conn 4096
    when (B.null bytes) (throwIO (userError "客户端没发完请求就断开了"))
    let whole = B.concat (reverse (bytes : seen))
    case B.breakSubstring endOfHead whole of
      (headBlock, rest)
        | endOfHead `B.isPrefixOf` rest -> parse headBlock (B.drop (B.length endOfHead) rest)
        | otherwise -> collect (bytes : seen)

  parse headBlock rest =
    case map (fst . C8.spanEnd (== '\r')) (C8.lines headBlock) of
      (requestLine : headerLines) -> do
        let headerList = map header headerLines
            contentLength = maybe 0 fst (C8.readInt =<< lookup "Content-Length" headerList)
        bodyBytes <- readBody contentLength rest
        case C8.words requestLine of
          [method, target, _version] -> pure Received{method, target, headers = headerList, body = bodyBytes}
          _ -> throwIO (userError "请求行不是三个字段")
      [] -> throwIO (userError "请求是空的")

  header line =
    let (name, rest) = C8.break (== ':') line
     in (name, C8.dropWhile (== ' ') (B.drop 1 rest))

  readBody remaining buffer
    | B.length buffer >= remaining = pure (B.take remaining buffer)
    | otherwise = do
        bytes <- NB.recv conn 4096
        when (B.null bytes) (throwIO (userError "客户端没发完正文就断开了"))
        readBody remaining (buffer <> bytes)

  endOfHead = "\r\n\r\n"
