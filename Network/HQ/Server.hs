{-# LANGUAGE OverloadedStrings #-}

-- | A server library for HTTP/0.9.
module Network.HQ.Server (
    -- * Runner
    run,
    runGracefully,

    -- * Common configuration
    Config,
    confHooks,
    confQEncoderConfig,
    confQDecoderConfig,
    confPositionReadMaker,
    confTimeoutManager,
    defaultConfig,
    allocSimpleConfig,
    freeSimpleConfig,

    -- * HQ server
    Server,

    -- * Request
    Request,

    -- ** Accessing request
    requestPath,

    -- * Response
    Response,

    -- ** Creating response
    responseNoBody,
    responseFile,
    responseStreaming,
    responseBuilder,

    -- * Exception
    StreamTerminated (..),
) where

import Control.Concurrent.STM (STM, atomically, check, orElse, retry)
import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Builder.Extra qualified as B
import Data.ByteString.Internal qualified as BS
import Data.IORef
import Foreign.ForeignPtr
import Network.HPACK.Internal (toTokenHeaderTable)
import Network.HTTP.Semantics.IO
import Network.HTTP.Semantics.Server
import Network.HTTP.Semantics.Server.Internal

import Network.QUIC (Connection, Stream)
import Network.QUIC qualified as QUIC
import Network.SockAddr (showSockAddrBS)
import Network.Socket (SockAddr)
import System.ThreadManager qualified as TM

import Imports
import Network.HTTP3.Config
import Network.HTTP3.Error (
    ApplicationProtocolError (H3InternalError, H3RequestCancelled),
 )
import Network.HTTP3.Recv (newSource, readSource')
import Network.HTTP3.Send (closeSentinel)

-- | Running an HQ server.
run :: Connection -> Config -> Server -> IO ()
run = runServer retry

-- | Like 'run', but once the 'STM' action @shutdown@ fires, no request is
--   taken any more, and this returns when the requests taken are answered
--   or the connection is gone.  HTTP\/0.9 has no GOAWAY to tell the peer.
--   The wait is bounded as for HTTP\/3's @runGracefully@.
--
--   @since 0.2.0
runGracefully :: Connection -> Config -> Server -> STM () -> IO ()
runGracefully conn conf server shutdown = runServer shutdown conn conf server

runServer :: STM () -> Connection -> Config -> Server -> IO ()
runServer shutdown conn conf server = do
    info <- QUIC.getConnectionInfo conn
    let mysa = QUIC.localSockAddr info
        peersa = QUIC.remoteSockAddr info
    mgr <- TM.newThreadManager
    -- The handlers are stopped once the connection is gone, as with HTTP/3.
    -- They were plain threads, left running after it.
    TM.stopAfter mgr (accept mgr mysa peersa) $ \_ ->
        void $ TM.waitUntilAllGoneFor mgr 5000000
  where
    -- A normal end of the connection is not a failure of the server.
    -- The shutdown is looked at first: 'QUIC.acceptStreamWith' takes a
    -- stream already there over it.
    accept mgr mysa peersa = do
        stopped <- atomically $ (True <$ shutdown) `orElse` return False
        if stopped then drain mgr else accept' mgr mysa peersa
    accept' mgr mysa peersa = do
        r <- E.try $ QUIC.acceptStreamWith conn shutdown
        case r of
            Left (QUIC.ConnectionIsClosed _) -> return ()
            Left e -> E.throwIO e
            Right (Left ()) -> drain mgr
            Right (Right strm) -> serve mgr mysa peersa strm >> accept mgr mysa peersa
    -- Once shut down: the handlers end, or the connection does.
    drain mgr = do
        r <-
            E.try $
                atomically $
                    (TM.isAllGone mgr >>= check) `orElse` QUIC.waitFinishedSTM conn
        case r of
            Left e | isAsync e -> E.throwIO e
            _ -> return ()
    serve mgr mysa peersa strm = do
        done <- newIORef False
        TM.forkManagedFinally
            mgr
            "HQ processRequest"
            (quiet $ processRequest conn conf mysa peersa server strm >>= writeIORef done)
            (quiet $ finish strm done)
    -- The stream or the connection gone under the handler is the peer's
    -- doing, as over HTTP/3: not printed.  The handler's own failure and
    -- quic's are.
    quiet = E.handle $ \e -> case e of
        QUIC.BadThingHappen se | not (isAsync se) -> E.throwIO e
        _ -> return ()
    isAsync se = case E.fromException se of
        Just (E.SomeAsyncException _) -> True
        Nothing -> False
    -- Only a response sent in full ends with a FIN.  One whose handler
    -- failed or was stopped is reset.
    finish strm done = do
        ok <- readIORef done
        unless ok $ QUIC.resetStream strm H3InternalError
        QUIC.closeStream strm

-- | Whether the response went out in full.
processRequest
    :: Connection -> Config -> SockAddr -> SockAddr -> Server -> Stream -> IO Bool
processRequest conn conf mysa peersa server strm
    | QUIC.isClientInitiatedBidirectional sid = do
        mvt <- recvHeader strm mysa
        case mvt of
            Nothing -> return False
            Just vt -> do
                src <- newSource strm
                refH <- newIORef Nothing
                let readB = readSource' src
                    req = Request $ InpObj vt Nothing readB refH
                    aux =
                        defaultAux
                            { auxMySockAddr = mysa
                            , auxPeerSockAddr = peersa
                            }
                -- No limit on the handler, as over HTTP/3.
                QUIC.keepAlive conn $ server req aux $ sendResponse conf strm
                return True
    -- HQ has no other streams: one opened anyway is closed unread, which
    -- tells the client STOP_SENDING.
    | otherwise = return True
  where
    sid = QUIC.streamId strm

-- | The request line, as a header table, or 'Nothing' when it is not one.
recvHeader :: Stream -> SockAddr -> IO (Maybe TokenHeaderTable)
recvHeader strm myaddr = do
    mpath <- recvRequestLine strm
    case mpath of
        Nothing -> return Nothing
        Just path -> do
            let auth = showSockAddrBS myaddr
                vt =
                    (":path", path)
                        : (":method", "GET")
                        : (":scheme", "https")
                        : (":authority", auth)
                        : []
            Just <$> toTokenHeaderTable vt

-- | The path of an HTTP/0.9 request line, "GET" and the path, ending in CRLF
-- or LF, or at the end of the stream.
--
-- It was taken to be the octets after the first four, less the last two,
-- of everything up to the end of the stream: no check that the method was
-- GET, a version taken as part of the path, the last octet of the path lost
-- to a bare LF, and no limit on what was held.
recvRequestLine :: Stream -> IO (Maybe ByteString)
recvRequestLine strm = loop ""
  where
    maxLength = 8192
    loop acc = do
        bs <- QUIC.recvStream strm 1024
        let acc' = acc <> bs
        case BS.elemIndex 0x0a acc' of
            Just i -> return $ parse $ BS.take i acc'
            Nothing
                | BS.null bs -> return $ parse acc'
                | BS.length acc' > maxLength -> return Nothing
                | otherwise -> loop acc'
    parse line0 = case BS.stripPrefix "GET " line of
        Just rest
            | path <- BS.takeWhile (/= 0x20) rest
            , "/" `BS.isPrefixOf` path ->
                Just path
        _ -> Nothing
      where
        line = fromMaybe line0 $ BS.stripSuffix "\r" line0

sendResponse :: Config -> Stream -> Response -> [PushPromise] -> IO ()
sendResponse conf strm (Response outobj) _ = case outObjBody outobj of
    OutBodyNone -> return ()
    OutBodyFile (FileSpec path fileoff bytecount) -> do
        (pread, sentinel) <- confPositionReadMaker conf path
        let next = fillFileBodyGetNext pread fileoff bytecount sentinel
        sendNext strm next `E.onException` closeSentinel sentinel
    OutBodyBuilder builder -> do
        let next = fillBuilderBodyGetNext builder
        sendNext strm next
    OutBodyStreaming strmbdy ->
        sendStreaming strm $ \iface -> strmbdy (outBodyPush iface) (outBodyFlush iface)
    -- It used to be refused with 'error'.
    OutBodyStreamingIface strmbdy -> sendStreaming strm strmbdy

sendNext :: Stream -> DynaNext -> IO ()
sendNext strm action = do
    -- As HTTP/3 does: 2048 octets at a time was a 'sendStream' each.
    fp <- BS.mallocByteString 16384
    Next len _reqflush mnext <- withForeignPtr fp $ \buf -> action buf 16384
    -- Nothing this time is not the end: a builder fills nothing before a
    -- large chunk.  The body used to end here, and went out empty.
    when (len /= 0) $ QUIC.sendStream strm $ PS fp 0 len
    case mnext of
        Nothing -> return ()
        Just next -> sendNext strm next

sendStreaming :: Stream -> (OutBodyIface -> IO ()) -> IO ()
sendStreaming strm strmbdy = do
    terminated <- newIORef Nothing
    let alive = readIORef terminated >>= maybe (return ()) E.throwIO
    strmbdy
        OutBodyIface
            { outBodyUnmask = id
            , outBodyPush = \b -> alive >> write b
            , outBodyPushFinal = \b -> do
                alive
                write b
                writeIORef terminated $ Just StreamPushedFinal
            , -- As in HTTP/3, nothing is held back to flush.
              outBodyFlush = alive
            , outBodyCancel = cancel terminated
            }
  where
    -- As HTTP/3 does: the reset stays when the stream is closed.
    cancel terminated merr = do
        writeIORef terminated $ Just StreamCancelled
        QUIC.resetStream strm $ maybe H3RequestCancelled (const H3InternalError) merr
    write builder = do
        newByteStringAndSend strm (B.runBuilder builder) >>= loop
      where
        loop B.Done = return ()
        loop (B.More _ writer) =
            newByteStringAndSend strm writer >>= loop
        loop (B.Chunk bs writer) = do
            QUIC.sendStream strm bs
            newByteStringAndSend strm writer >>= loop

newByteStringAndSend :: Stream -> B.BufferWriter -> IO B.Next
newByteStringAndSend strm action = do
    fp <- BS.mallocByteString 2048
    (len, signal) <- withForeignPtr fp $ \buf -> action buf 2048
    if len == 0
        then return signal
        else do
            let bs = PS fp 0 len
            QUIC.sendStream strm bs
            return signal
