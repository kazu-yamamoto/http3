{-# LANGUAGE OverloadedStrings #-}

module HQ.ServerSpec where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString)
import Network.HQ.Server qualified as HQ
import Network.HTTP.Semantics (OutBodyIface (..))
import Network.HTTP.Semantics.Server (responseStreamingIface)
import Network.HTTP.Types
import Network.QUIC qualified as QUIC
import Network.QUIC.Client qualified as QUICC
import Network.QUIC.Internal qualified as QI
import Network.QUIC.Server qualified as QUICS
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Hspec

import HTTP3.Config
import HTTP3.Server (teardown)

spec :: Spec
spec = do
    hqServerSpec
    -- An idle timeout of a second, and three to answer.
    beforeAll (setupHQWith $ idlingFor 1000) $
        afterAll teardown $
            describe "HQ server with a short idle timeout" $
                it "keeps the connection alive while a handler runs" $ \_ ->
                    request "GET /slower\r\n" `shouldReturn` Just ("/slower", Nothing)
    describe "HQ runGracefully" $
        it "answers a request taken before the shutdown, then returns" $ do
            stop <- newTVarIO False
            returned <- newEmptyMVar
            E.bracket (setupGracefully stop returned) teardown $ \_ -> do
                r <- QUICC.run testClientConfig $ \conn -> do
                    strm <- QUIC.stream conn
                    QUIC.sendStream strm "GET /slow\r\n"
                    QUIC.shutdownStream strm
                    threadDelay 200000
                    atomically $ writeTVar stop True
                    let loop acc = do
                            x <- QUIC.recvStream strm 1024
                            if BS.null x then return acc else loop (acc <> x)
                    body <- timeout 3000000 $ loop ""
                    -- Returned with the connection still open.
                    done <- timeout 1000000 $ takeMVar returned
                    return (body, done)
                r `shouldBe` (Just "/slow", Just ())

-- | A server shutting down once the variable is set; the 'MVar' is filled
-- when 'HQ.runGracefully' returns.
setupGracefully :: TVar Bool -> MVar () -> IO ThreadId
setupGracefully stop returned = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf -> do
            HQ.runGracefully conn conf hqServer (readTVar stop >>= check)
            putMVar returned ()
    threadDelay 500000 -- give enough time to the server
    return tid

hqServerSpec :: Spec
hqServerSpec = beforeAll setupHQ $
    afterAll teardown $
        describe "HQ server" $ do
            it "answers a request" $ \_ ->
                request "GET /\r\n" `shouldReturn` Just ("hello", Nothing)
            it "sends a body whose first chunk fills nothing" $ \_ ->
                fmap (BS.length . fst) <$> request "GET /large\r\n"
                    `shouldReturn` Just largeSize
            it "stops a handler once the connection is gone" $ \_ -> do
                _ <- tryTakeMVar stallStopped
                QUICC.run testClientConfig $ \conn -> do
                    strm <- QUIC.stream conn
                    QUIC.sendStream strm "GET /stall\r\n"
                    QUIC.shutdownStream strm
                    threadDelay 200000
                timeout 2000000 (takeMVar stallStopped) `shouldReturn` Just ()
            it "takes the path alone from a request line with a version" $ \_ ->
                request "GET /path HTTP/1.0\r\n" `shouldReturn` Just ("/path", Nothing)
            it "takes a request line ending in LF alone" $ \_ ->
                request "GET /path\n" `shouldReturn` Just ("/path", Nothing)
            it "resets the stream of a request that is not GET" $ \_ ->
                fmap snd <$> request "POST /path\r\n" `shouldReturn` Just (Just resetCode)
            it "resets the stream of a response its handler failed to finish" $ \_ ->
                fmap snd <$> request "GET /fail\r\n" `shouldReturn` Just (Just resetCode)
            it "sends a response with a streaming interface" $ \_ ->
                request "GET /iface\r\n" `shouldReturn` Just ("hello", Nothing)
            it "refuses a push after the final one" $ \_ ->
                request "GET /push-final\r\n" `shouldReturn` Just ("final", Nothing)
            it "resets the stream of a response its handler cancels" $ \_ ->
                fmap snd <$> request "GET /cancel\r\n"
                    `shouldReturn` Just (Just cancelCode)
            it "resets the stream of a request line that goes on and on" $ \_ ->
                fmap snd <$> request (BS.replicate 100000 0x61)
                    `shouldReturn` Just (Just resetCode)

resetCode :: QUIC.ApplicationProtocolError
resetCode = QUIC.ApplicationProtocolError 0x102

cancelCode :: QUIC.ApplicationProtocolError
cancelCode = QUIC.ApplicationProtocolError 0x10c

setupHQ :: IO ThreadId
setupHQ = setupHQWith id

setupHQWith :: (QI.ServerConfig -> QI.ServerConfig) -> IO ThreadId
setupHQWith modify = do
    sc <- modify <$> makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf ->
            HQ.run conn conf hqServer
    threadDelay 500000 -- give enough time to the server
    return tid

-- | Large enough for 'byteString' to insert it as a chunk of its own: the
-- builder then fills nothing in its first step.
largeSize :: Int
largeSize = 20000

-- | "/" and "/iface" answer hello, "/fail" fails after part of its response,
-- "/cancel" cancels it, "/large" answers 'largeSize' octets, "/slow" and
-- "/slower" answer their paths after one second and three, "/stall" never
-- answers, and anything else answers with its path.
hqServer :: HQ.Server
hqServer req _aux sendResponse = case HQ.requestPath req of
    Just "/" -> sendResponse (HQ.responseBuilder ok200 [] "hello") []
    Just "/fail" -> sendResponse (HQ.responseStreaming ok200 [] failing) []
    Just "/slow" -> do
        threadDelay 1000000
        sendResponse (HQ.responseBuilder ok200 [] "/slow") []
    Just "/slower" -> do
        threadDelay 3000000
        sendResponse (HQ.responseBuilder ok200 [] "/slower") []
    Just "/stall" ->
        threadDelay 10000000 `E.onException` putMVar stallStopped ()
    -- 'OutBodyStreamingIface' used to be refused with 'error'.
    Just "/iface" ->
        sendResponse
            (responseStreamingIface ok200 [] $ \iface -> outBodyPush iface "hello")
            []
    -- The push after the final one used to be sent.
    Just "/push-final" ->
        sendResponse
            ( responseStreamingIface ok200 [] $ \iface -> do
                outBodyPushFinal iface "final"
                r <- E.try $ outBodyPush iface "-more"
                case r of
                    Left HQ.StreamPushedFinal -> return ()
                    Left e -> E.throwIO e
                    Right () -> return ()
            )
            []
    Just "/cancel" ->
        sendResponse
            ( responseStreamingIface ok200 [] $ \iface -> do
                outBodyPush iface "partial"
                outBodyCancel iface Nothing
            )
            []
    Just "/large" ->
        sendResponse
            (HQ.responseBuilder ok200 [] (byteString (BS.replicate largeSize 0x62)))
            []
    Just path -> sendResponse (HQ.responseBuilder ok200 [] (byteString path)) []
    Nothing -> sendResponse (HQ.responseNoBody badRequest400 []) []
  where
    failing :: (Builder -> IO ()) -> IO () -> IO ()
    failing write flush = do
        write "partial"
        flush
        E.throwIO $ userError "failing"

-- | Filled when the handler of "/stall" is stopped.
{-# NOINLINE stallStopped #-}
stallStopped :: MVar ()
stallStopped = unsafePerformIO newEmptyMVar

-- | Sending the octets as a request, and reading the response: what came,
-- and the code of a reset if there was one.
request
    :: BS.ByteString
    -> IO (Maybe (BS.ByteString, Maybe QUIC.ApplicationProtocolError))
request bs = timeout 6000000 $ QUICC.run testClientConfig $ \conn -> do
    strm <- QUIC.stream conn
    QUIC.sendStream strm bs
    QUIC.shutdownStream strm
    let loop acc = do
            x <- QUIC.recvStream strm 1024
            if BS.null x then return acc else loop (acc <> x)
    body <- loop "" `E.catch` \(E.SomeException _) -> return ""
    reset <- QUIC.resetReceived strm
    return (body, reset)
