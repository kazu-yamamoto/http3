{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module HTTP3.RunIOSpec where

import Control.Concurrent
import Control.Concurrent.Async (withAsync)
import qualified Control.Exception as E
import Control.Monad
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString)
import Data.IORef
import Data.Maybe (isJust)
import qualified Network.HTTP.Semantics.Error as HE
import Network.HTTP.Types
import qualified Network.HTTP3.Client as C
import Network.HTTP3.Server
import qualified Network.QUIC as QUIC
import qualified Network.QUIC.Client as QUICC
import qualified Network.QUIC.Internal as QUIC
import qualified Network.QUIC.Server as QUICS
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Hspec hiding (runIO)

import HTTP3.Config
import HTTP3.Server (hideLimit, teardown)

spec :: Spec
spec =
    describe "H3 server with runIO" $ do
        it "serves a request while an earlier stream has sent no HEADERS" $
            E.bracket setupIO teardown $ \_ ->
                timeout 3000000 stalledThenRequest `shouldReturn` Just ()
        it "returns once the connection is over, its application still reading" $ do
            -- It waited for a request that would never come, and runIO did
            -- not return.
            returned <- newEmptyMVar
            E.bracket (setupReading returned) teardown $ \_ -> do
                timeout 3000000 noRequest `shouldReturn` Just ()
                timeout 8000000 (takeMVar returned) `shouldReturn` Just ()
        it "tells an application reading that the connection is over" $ do
            -- It was killed with no grace while waiting, as over HTTP/2 before.
            told <- newEmptyMVar
            E.bracket (setupTold told) teardown $ \_ -> do
                timeout 3000000 noRequest `shouldReturn` Just ()
                timeout 3000000 (takeMVar told) `shouldReturn` Just True
        it "rejects the requests left unread once sioDone is called" $ do
            -- They held the drain of the GOAWAY, and the connection with it,
            -- until the idle timeout.
            returned <- newEmptyMVar
            E.bracket (setupDoneUnread returned) teardown $ \_ -> do
                r <- timeout 3000000 $ E.try @E.SomeException oneRequest
                fmap (either (const True) (const False)) r `shouldBe` Just True
                timeout 3000000 (takeMVar returned) `shouldReturn` Just ()
        it "returns once sioDone is called and the requests are answered" $ do
            returned <- newEmptyMVar
            E.bracket (setupDone returned) teardown $ \_ -> do
                -- sioDone comes before the response: the request is still
                -- answered, and only then does runIO return.
                timeout 3000000 oneRequest `shouldReturn` Just ()
                timeout 3000000 (takeMVar returned) `shouldReturn` Just ()
        it "returns when the application fails while a stream has sent no HEADERS" $ do
            returned <- newEmptyMVar
            -- The client goes with the test: forked, it outlived it, and
            -- died of the next test's server closing, printed.
            E.bracket (setupFailing returned) teardown $ \_ ->
                withAsync (timeout 5000000 stalledAndWaiting) $ \_ ->
                    timeout 3000000 (takeMVar returned) `shouldReturn` Just ()
        it "cancels a stream whose request it does not read to the end" $
            E.bracket setupCancel teardown $ \_ -> do
                timeout 3000000 twoRequests `shouldReturn` Just ()
                -- Time for the cancellation to go out.
                threadDelay 100000
                bs <- B.concat <$> readIORef sentOnDecoderStream
                -- Stream Cancellation is 01 and then the stream ID in six bits.
                B.elem 0x40 bs `shouldBe` False
                B.elem 0x44 bs `shouldBe` True
        it "resets a response whose body throws" $
            E.bracket setupThrowing teardown $ \_ ->
                timeout 3000000 resetResponse `shouldReturn` Just ()
        it "gives back the stream of a request refused with 431" $
            E.bracket setupFewStreams teardown $ \_ ->
                timeout 5000000 tooLongRequests `shouldReturn` Just ()

setupIO :: IO ThreadId
setupIO = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn conf $ \sio -> return $ forever $ do
                (strm, _req) <- sioReadRequest sio
                sioWriteResponse sio strm $ responseBuilder ok200 [] "hello"
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A server whose application reads no request, and calls 'sioDone' a
-- moment later.  The 'MVar' is filled when 'runIO' returns.
setupDoneUnread :: MVar () -> IO ThreadId
setupDoneUnread returned = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO
                conn
                conf
                ( \sio -> return $ threadDelay 300000 >> sioDone sio >> forever (threadDelay 1000000)
                )
                `E.finally` putMVar returned ()
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A server whose application only ever reads requests.  The 'MVar' is
-- filled when 'runIO' returns.
setupReading :: MVar () -> IO ThreadId
setupReading returned = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn conf (\sio -> return $ forever $ sioReadRequest sio)
                `E.finally` putMVar returned ()
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A server whose application reads requests, telling whether what ended
-- it was the connection's end, as an 'HE.HTTPError', rather than a kill.
setupTold :: MVar Bool -> IO ThreadId
setupTold told = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn conf $ \sio -> return $ do
                r <- E.try $ forever $ sioReadRequest sio
                putMVar told $ case r of
                    Left e -> isJust (E.fromException e :: Maybe HE.HTTPError)
                    Right () -> False
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A connection with no request, closed normally.
noRequest :: IO ()
noRequest = QUICC.run testClientConfig $ \conn ->
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \_sendRequest _aux -> threadDelay 100000

-- | A server whose application takes one request, calls 'sioDone', and
-- then answers it.  The 'MVar' is filled when 'runIO' returns.
setupDone :: MVar () -> IO ThreadId
setupDone returned = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf -> do
            runIO conn conf $ \sio -> return $ do
                (strm, _req) <- sioReadRequest sio
                sioDone sio
                sioWriteResponse sio strm $ responseBuilder ok200 [] "hello"
                forever $ sioReadRequest sio
            putMVar returned ()
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A server whose application fails on its first request.  The 'MVar' is
-- filled when 'runIO' has returned.
setupFailing :: MVar () -> IO ThreadId
setupFailing returned = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf -> do
            r <- E.try $ runIO conn conf $ \sio -> return $ do
                _ <- sioReadRequest sio
                E.throwIO $ userError "failing"
            either (\(_ :: E.SomeException) -> putMVar returned ()) return r
    threadDelay 500000 -- give enough time to the server
    return tid

-- | A stream carrying only the type of a HEADERS frame, and a request, on a
-- connection kept open.
stalledAndWaiting :: IO ()
stalledAndWaiting = QUICC.run testClientConfig $ \conn -> do
    strm <- QUIC.stream conn
    QUIC.sendStream strm "\x01"
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux -> do
            _ <- forkIO $
                void $
                    E.try @E.SomeException $
                        sendRequest (C.requestNoBody methodGet "/" []) $
                            \_ -> return ()
            threadDelay 5000000

oneRequest :: IO ()
oneRequest = QUICC.run testClientConfig $ \conn ->
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux ->
            sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200

-- | A bidirectional stream carrying only the type of a HEADERS frame, and
-- then an ordinary request on the same connection.
stalledThenRequest :: IO ()
stalledThenRequest = QUICC.run testClientConfig $ \conn -> do
    strm <- QUIC.stream conn
    QUIC.sendStream strm "\x01"
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux ->
            sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                C.responseStatus rsp `shouldBe` Just ok200

-- | A server allowing 'fewStreams' request streams at a time, and keeping to
-- a SETTINGS_MAX_FIELD_SECTION_SIZE it does not announce.
setupFewStreams :: IO ThreadId
setupFewStreams = do
    sc0 <- makeTestServerConfig
    let sc =
            sc0
                { QUIC.scParameters =
                    (QUIC.scParameters sc0){QUIC.initialMaxStreamsBidi = fromIntegral fewStreams}
                }
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn (hideLimit conf) $ \sio -> return $ forever $ do
                (strm, _req) <- sioReadRequest sio
                sioWriteResponse sio strm $ responseBuilder ok200 [] "hello"
    threadDelay 500000 -- give enough time to the server
    return tid

fewStreams :: Int
fewStreams = 3

-- | More requests refused with 431 than 'fewStreams', one after another: each
-- needs the stream of an earlier one given back.
tooLongRequests :: IO ()
tooLongRequests = QUICC.run testClientConfig $ \conn ->
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux ->
            replicateM_ (fewStreams * 3) $ do
                let req = C.requestNoBody methodGet "/" [("x-a", B.replicate 40000 0x7e)]
                sendRequest req $ \rsp ->
                    C.responseStatus rsp `shouldBe` Just requestHeaderFieldsTooLarge431

-- | RFC 9204, section 4.4.2: a decoder that gives up on a stream sends a
-- Stream Cancellation.  The application reads the body of the request on
-- stream 0 to its end, and not that on stream 4.
setupCancel :: IO ThreadId
setupCancel = do
    writeIORef sentOnDecoderStream []
    sc0 <- makeTestServerConfig
    let sc =
            sc0
                { QUIC.scHooks = (QUIC.scHooks sc0){QUIC.onPlainCreated = recordDecoderStream}
                }
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn conf $ \sio -> return $ forever $ do
                (strm, req) <- sioReadRequest sio
                when (QUIC.streamId strm == 0) $ do
                    let drain = do
                            bs <- getRequestBodyChunk req
                            unless (B.null bs) drain
                    drain
                sioWriteResponse sio strm $ responseBuilder ok200 [] "hello"
    threadDelay 500000 -- give enough time to the server
    return tid

twoRequests :: IO ()
twoRequests = QUICC.run testClientConfig $ \conn ->
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux ->
            replicateM_ 2 $
                sendRequest (C.requestNoBody methodGet "/" []) $ \rsp ->
                    C.responseStatus rsp `shouldBe` Just ok200

-- | The server's QPACK decoder stream: its control, encoder and decoder
-- streams are 3, 7 and 11.
serverDecoderStream :: QUIC.StreamId
serverDecoderStream = 11

{-# NOINLINE sentOnDecoderStream #-}
sentOnDecoderStream :: IORef [B.ByteString]
sentOnDecoderStream = unsafePerformIO $ newIORef []

-- | The hook is pure, so this is the only way to see what goes out.
{-# NOINLINE recordDecoderStream #-}
recordDecoderStream :: QUIC.EncryptionLevel -> QUIC.Plain -> QUIC.Plain
recordDecoderStream _ plain = unsafePerformIO $ do
    forM_ (QUIC.plainFrames plain) $ \frame -> case frame of
        QUIC.StreamF sid _ dats _
            | sid == serverDecoderStream ->
                atomicModifyIORef' sentOnDecoderStream $ \xs -> (xs ++ dats, ())
        _ -> return ()
    return plain

-- | A server whose responses throw after one DATA frame, each answered on a
-- thread of its own, as an application would.
setupThrowing :: IO ThreadId
setupThrowing = do
    sc <- makeTestServerConfig
    tid <- forkIO $ QUICS.run sc $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            runIO conn conf $ \sio -> return $ forever $ do
                (strm, _req) <- sioReadRequest sio
                let body :: (Builder -> IO ()) -> IO () -> IO ()
                    body write flush = do
                        write $ byteString "partial"
                        flush
                        -- Let the DATA frame arrive ahead of the reset.
                        threadDelay 200000
                        E.throwIO $ userError "body failed"
                void $
                    forkIO $
                        void $
                            E.try @E.SomeException $
                                sioWriteResponse sio strm $
                                    responseStreaming ok200 [] body
    threadDelay 500000 -- give enough time to the server
    return tid

-- | The response is reset after its first DATA frame, and the client is told
-- so.  It used to be left neither ended nor reset, and the client waited.
resetResponse :: IO ()
resetResponse = QUICC.run testClientConfig $ \conn ->
    E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
        C.run conn testH3ClientConfig conf $ \sendRequest _aux -> do
            r <- E.try $ sendRequest (C.requestNoBody methodGet "/" []) $ \rsp -> do
                let drain = do
                        bs <- C.getResponseBodyChunk rsp
                        unless (B.null bs) drain
                drain
            case r of
                Left e -> peerReset e `shouldBe` Just H3InternalError
                Right () -> expectationFailure "the response was taken as whole"
