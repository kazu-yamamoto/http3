{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | A client library for HTTP/0.9.
module Network.HQ.Client (
    -- * Runner
    run,
    runWith,

    -- * Client configuration
    H3.ClientConfig,
    H3.defaultClientConfig,
    H3.scheme,
    Scheme,

    -- * Common configuration
    H3.Config,
    H3.confHooks,
    H3.confQEncoderConfig,
    H3.confQDecoderConfig,
    H3.confPositionReadMaker,
    H3.confTimeoutManager,
    H3.defaultConfig,
    H3.allocSimpleConfig,
    H3.freeSimpleConfig,

    -- * HQ client
    Client,

    -- * Request
    Request,

    -- * Creating request
    requestNoBody,

    -- * Response
    Response,

    -- ** Accessing response
    getResponseBodyChunk,

    -- * Exception
    UnsupportedRequest (..),
) where

import Control.Concurrent.STM (STM, atomically, orElse)
import Control.Exception qualified as E
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.IORef
import Network.HPACK
import Network.HTTP.Semantics
import Network.HTTP.Semantics.Client
import Network.HTTP.Semantics.Client.Internal
import Network.QUIC (Connection)
import Network.QUIC qualified as QUIC
import Network.QUIC.Internal qualified as QUIC
import System.ThreadManager qualified as T

import Network.HTTP3.Client qualified as H3
import Network.HTTP3.Context (recvGivingUp)
import Network.HTTP3.Error (
    StreamResetIsReceived (..),
    UnsupportedRequest (..),
    translating,
 )
import Network.HTTP3.Recv (newSourceReading, readSource')

-- | Running an HQ client.
run :: Connection -> H3.ClientConfig -> H3.Config -> Client a -> IO a
run conn _ _ client = client (sendRequest conn) aux
  where
    aux =
        defaultAux
            { auxPossibleClientStreams = fromIntegral <$> QUIC.possibleMyStreams conn
            , auxSendPing = QUIC.sendFrames conn QUIC.RTT1Level [QUIC.Ping]
            }

-- | 'run', giving up once the 'STM' action succeeds: the client is
--   stopped, and what the action gave is returned as 'Left'.  A client
--   already done by then is not given up on.
--
-- @since 0.2.0
runWith
    :: Connection
    -> H3.ClientConfig
    -> H3.Config
    -> Client a
    -> STM g
    -> IO (Either g a)
runWith conn cconf conf client giveUp = T.withThreadManager 5000000 $ \mgr -> do
    a <- T.forkManagedResult mgr "HQ client" $ run conn cconf conf client
    r <- atomically $ (Right <$> T.waitManagedSTM a) `orElse` (Left <$> giveUp)
    either (return . Left) (either E.throwIO (return . Right)) r

sendRequest :: Connection -> Request -> (Response -> IO a) -> IO a
sendRequest conn (Request outobj) processResponse = translating Nothing $ do
    -- HTTP/0.9 has GET and a path, and nothing else.  A request without a
    -- path failed in 'fromJust', and one of another method was sent as GET.
    path <- case (lookup ":method" hdr, lookup ":path" hdr) of
        (Just "GET", Just p) -> return p
        _ -> E.throwIO $ UnsupportedRequest "only GET with a path can be sent"
    sent <- newIORef False
    -- Kept alive while the server answers, as over HTTP/3.
    E.bracket open (close sent) $ \strm ->
        QUIC.keepAlive conn $
            translating (Just $ QUIC.streamId strm) $
                sendRequest' sent strm path
  where
    hdr = outObjHeaders outobj
    -- Given up on as over HTTP/3, and its errors told as 'HTTPError' too.
    giveUp = outObjGiveUp outobj
    givenUp = either (\() -> E.throwIO RequestGivenUp) return
    open = QUIC.streamWith conn giveUp >>= givenUp
    -- A request not sent in full is reset: a FIN took the part of the
    -- request line sent for a whole one, which the server served.
    close sent strm = do
        whole <- readIORef sent
        if whole
            then QUIC.closeStream strm
            else QUIC.resetStream strm H3.H3RequestCancelled >> QUIC.closeStream strm
    sendRequest' sent strm path = do
        let requestLine = BS.concat ["GET ", path, "\r\n"]
        QUIC.sendStreamManyWith strm [requestLine] giveUp >>= givenUp
        QUIC.shutdownStreamWith strm giveUp >>= givenUp
        writeIORef sent True
        src <- newSourceReading strm $ recvGivingUp strm 1024 giveUp
        refH <- newIORef Nothing
        vt <- toTokenHeaderTable []
        let rsp = Response $ InpObj vt Nothing (readB strm src) refH
        processResponse rsp
    -- A reset reads as an end: the body cut short is not taken for whole.
    readB strm src = do
        r@(bs, _) <- readSource' src
        when (BS.null bs) $
            QUIC.resetReceived strm >>= \mreset -> case mreset of
                Nothing -> return ()
                Just err -> E.throwIO $ StreamResetIsReceived err
        return r
