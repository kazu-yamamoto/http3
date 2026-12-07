{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | HTTP/3 over QMux, on a byte stream pair in memory.
module HTTP3.QMuxSpec where

import Control.Concurrent
import Control.Exception qualified as E
import Data.ByteString qualified as B
import Data.ByteString.Builder (byteString)
import Data.ByteString.Lazy qualified as BL
import Network.HQ.Client qualified as HQC
import Network.HQ.Server qualified as HQS
import Network.HTTP.Types
import Network.HTTP3.Client qualified as C
import Network.HTTP3.Server
import Network.QMux qualified as QMux
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
    describe "HTTP/3 over QMux" $ do
        it "answers requests, with and without a body" $ within $ do
            let body = B.replicate 300000 0x65
            rs <- withPair QMux.defaultConfig run C.run echo $ \sendRequest -> do
                a <- sendRequest (C.requestNoBody methodGet "/" []) consume
                b <- sendRequest (C.requestBuilder methodPost "/" [] $ byteString body) consume
                return [a, b]
            rs `shouldBe` [(Just ok200, "hello"), (Just ok200, body)]
    -- An idle timeout of a second, and three to answer.
    describe "HQ over QMux with a short idle timeout" $
        it "keeps the connection alive while a handler runs" $
            within $ do
                let slow _ _ sendResponse = do
                        threadDelay 3000000
                        sendResponse (responseBuilder ok200 [] "late") []
                r <- withPair idling HQS.run HQC.run slow $ \sendRequest ->
                    sendRequest (C.requestNoBody methodGet "/" []) consume
                snd r `shouldBe` "late"
  where
    idling =
        QMux.defaultConfig
            { QMux.confParameters =
                (QMux.confParameters QMux.defaultConfig){QMux.tpMaxIdleTimeout = 1000}
            }

-- | Running the client against the server over QMux, both closing
--   normally.
withPair
    :: QMux.Config
    -> (QMux.Session -> Config -> Server -> IO ())
    -> (QMux.Session -> C.ClientConfig -> C.Config -> C.Client a -> IO a)
    -> Server
    -> (C.SendRequest -> IO a)
    -> IO a
withPair qconf runS runC server client = do
    (bsC, bsS) <- QMux.newByteStreamPair
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- E.try $ QMux.runSession QMux.Server qconf bsS $ \sess ->
            E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
                runS sess conf server
        putMVar done (r :: Either QMux.QUICException ())
    x <- QMux.runSession QMux.Client qconf bsC $ \sess ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runC sess C.defaultClientConfig conf $ \sendRequest _ -> client sendRequest
    r <- takeMVar done
    -- The client's normal end is H3_NO_ERROR, taken as normal.
    case r of
        Right () -> return ()
        Left (QMux.ConnectionIsClosed _) -> return ()
        Left e -> expectationFailure $ "server: " ++ show e
    return x

echo :: Server
echo req _ sendResponse = case requestMethod req of
    Just "POST" -> do
        body <- readAll
        sendResponse (responseBuilder ok200 [] $ byteString body) []
    _ -> sendResponse (responseBuilder ok200 [] "hello") []
  where
    readAll = go []
      where
        go acc = do
            bs <- getRequestBodyChunk req
            if B.null bs then return $ B.concat $ reverse acc else go (bs : acc)

consume :: C.Response -> IO (Maybe Status, B.ByteString)
consume rsp = do
    body <- BL.toStrict . BL.fromChunks <$> go
    return (C.responseStatus rsp, body)
  where
    go = do
        bs <- C.getResponseBodyChunk rsp
        if B.null bs then return [] else (bs :) <$> go

within :: IO a -> IO a
within io = timeout 10000000 io >>= maybe (E.throwIO $ userError "timed out") return
