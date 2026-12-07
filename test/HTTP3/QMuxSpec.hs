{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | HTTP/3 over QMux, on a byte stream pair in memory.
module HTTP3.QMuxSpec where

import Control.Concurrent
import qualified Control.Exception as E
import qualified Data.ByteString as B
import Data.ByteString.Builder (byteString)
import qualified Data.ByteString.Lazy as BL
import Network.HTTP.Types
import qualified Network.HTTP3.Client as C
import Network.HTTP3.Server
import qualified Network.QMux as QMux
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "HTTP/3 over QMux" $ do
    it "answers requests, with and without a body" $ within $ do
        let body = B.replicate 300000 0x65
        rs <- withPair $ \sendRequest -> do
            a <- sendRequest (C.requestNoBody methodGet "/" []) consume
            b <- sendRequest (C.requestBuilder methodPost "/" [] $ byteString body) consume
            return [a, b]
        rs `shouldBe` [(Just ok200, "hello"), (Just ok200, body)]

-- | Running the client against the server over QMux, both closing
--   normally.
withPair :: (C.SendRequest -> IO a) -> IO a
withPair client = do
    (bsC, bsS) <- QMux.newByteStreamPair
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- E.try $ QMux.runSession QMux.Server QMux.defaultConfig bsS $ \sess ->
            E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
                run sess conf echo
        putMVar done (r :: Either QMux.QUICException ())
    x <- QMux.runSession QMux.Client QMux.defaultConfig bsC $ \sess ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            C.run sess C.defaultClientConfig conf $ \sendRequest _ -> client sendRequest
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
