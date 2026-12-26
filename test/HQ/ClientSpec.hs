{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module HQ.ClientSpec where

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Network.HQ.Client qualified as HQ
import Network.HTTP.Semantics (OutObj (..))
import Network.HTTP.Semantics.Client (requestNoBody)
import Network.HTTP.Semantics.Client.Internal (Request (..))
import Network.HTTP.Semantics.Error qualified as HE
import Network.HTTP.Types
import Network.QUIC qualified as QUIC
import Network.QUIC.Client qualified as QUICC
import Network.QUIC.Server qualified as QUICS
import System.Timeout (timeout)
import Test.Hspec

import HQ.ServerSpec (setupHQ)
import HTTP3.Config
import HTTP3.Server (teardown)

spec :: Spec
spec = do
    -- An idle timeout of a second, and three to answer.
    beforeAll setupSlow $
        afterAll teardown $
            describe "HQ client with a short idle timeout" $
                it "keeps the connection alive while it waits" $ \_ ->
                    timeout 6000000 (send $ requestNoBody methodGet "/" [])
                        `shouldReturn` Just "late"
    hqClientSpec

hqClientSpec :: Spec
hqClientSpec = beforeAll setupHQ $
    afterAll teardown $
        describe "HQ client" $ do
            it "sends a GET request" $ \_ ->
                timeout 3000000 (send $ requestNoBody methodGet "/" [])
                    `shouldReturn` Just "hello"
            -- It was sent as GET.
            it "refuses a request that is not GET" $ \_ ->
                send (requestNoBody methodPost "/" []) `shouldThrow` unsupported
            -- It failed in 'fromJust'.
            it "refuses a request without a path" $ \_ -> do
                let Request outobj = requestNoBody methodGet "/" []
                    noPath = filter ((/= ":path") . fst) $ outObjHeaders outobj
                send (Request outobj{outObjHeaders = noPath}) `shouldThrow` unsupported
            it "gives up a client with runWith" $ \_ -> do
                giveUp <- deadline 200000
                r <- timeout 3000000 $ QUICC.run testClientConfig $ \conn ->
                    E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf ->
                        HQ.runWith conn HQ.defaultClientConfig conf (getting "/stall") giveUp
                r `shouldBe` Just (Left ())
            it "returns what runWith's client gives" $ \_ -> do
                giveUp <- deadline 2000000
                r <- timeout 3000000 $ QUICC.run testClientConfig $ \conn ->
                    E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf ->
                        HQ.runWith conn HQ.defaultClientConfig conf (getting "/") giveUp
                r `shouldBe` Just (Right "hello")
            -- The reset read as the end, and the body cut short as a whole.
            it "tells the application of a response the server resets" $ \_ ->
                timeout 3000000 (drainAll $ requestNoBody methodGet "/fail" [])
                    `shouldThrow` streamReset

-- | A server on QUIC alone, which does not keep the connection alive.
setupSlow :: IO ThreadId
setupSlow = do
    sc <- idlingFor 1000 <$> makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn -> do
        strm <- QUIC.acceptStream conn
        threadDelay 3000000
        QUIC.sendStream strm "late"
        QUIC.shutdownStream strm
        threadDelay 1000000
    threadDelay 500000 -- give enough time to the server
    return tid

getting :: ByteString -> HQ.Client ByteString
getting path sendRequest _aux =
    sendRequest (requestNoBody methodGet path []) HQ.getResponseBodyChunk

deadline :: Int -> IO (STM ())
deadline us = (\late -> readTVar late >>= check) <$> registerDelay us

send :: HQ.Request -> IO ByteString
send req = QUICC.run testClientConfig $ \conn ->
    E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf ->
        HQ.run conn HQ.defaultClientConfig conf $ \sendRequest _aux ->
            sendRequest req HQ.getResponseBodyChunk

drainAll :: HQ.Request -> IO ByteString
drainAll req = QUICC.run testClientConfig $ \conn ->
    E.bracket HQ.allocSimpleConfig HQ.freeSimpleConfig $ \conf ->
        HQ.run conn HQ.defaultClientConfig conf $ \sendRequest _aux ->
            sendRequest req $ \rsp ->
                let loop acc = do
                        bs <- HQ.getResponseBodyChunk rsp
                        if BS.null bs then return acc else loop (acc <> bs)
                 in loop ""

streamReset :: Selector HE.HTTPError
streamReset HE.StreamErrorIsReceived{} = True
streamReset _ = False

unsupported :: Selector HQ.UnsupportedRequest
unsupported = const True
