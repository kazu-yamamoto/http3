{-# LANGUAGE OverloadedStrings #-}

module HTTP3.HandlerSpec where

import Control.Exception qualified as E
import Data.ByteString qualified as B
import Network.HTTP.Types
import Network.HTTP3.Client qualified as C
import Network.HTTP3.Server
import Network.QUIC.Client qualified as QUIC
import System.Timeout (timeout)
import Test.Hspec

import HTTP3.Config
import HTTP3.Server

-- | A server with a short idle timeout.
spec :: Spec
spec = beforeAll (setupShortIdle server) $ afterAll teardown $ do
    describe "H3 server with a short idle timeout" $ do
        it "keeps the connection alive for a slow handler" $ \_ -> do
            -- The handler sends some of the body and then nothing for three
            -- idle timeouts.  It used to be killed, and the stream reset;
            -- the connection is kept alive now, as over HTTP/2.
            r <- timeout 5000000 $ QUIC.run testClientConfig $ \conn ->
                E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
                    C.run conn testH3ClientConfig conf $ \sendRequest _aux ->
                        sendRequest (C.requestNoBody methodGet "/slow" []) $ \rsp -> do
                            let drain acc = do
                                    bs <- C.getResponseBodyChunk rsp
                                    if B.null bs then return acc else drain (acc <> bs)
                            drain ""
            r `shouldBe` Just "partial rest"
