{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A client library for HTTP/3.
module Network.HTTP3.Client (
    -- * Runner
    run,
    runWith,

    -- * Client configuration
    ClientConfig,
    defaultClientConfig,
    scheme,
    authority,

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
    QEncoderConfig,
    defaultQEncoderConfig,
    ecMaxTableCapacity,
    ecHeaderBlockBufferSize,
    ecInstructionBufferSize,
    ecUseHuffman,
    QDecoderConfig,
    defaultQDecoderConfig,
    dcMaxTableCapacity,
    dcHuffmanBufferSize,
    dcBlockedStreams,
    dcMaxFieldSectionSize,
    Hooks,
    onControlFrameCreated,
    onHeadersFrameCreated,
    onControlStreamCreated,
    onEncoderStreamCreated,
    onDecoderStreamCreated,
    defaultHooks,

    -- * HTTP semantics
    module Network.HTTP.Semantics.Client,

    -- * Exceptions
    StreamResetIsReceived (..),
    StreamResetIsSent (..),
    ContentLengthMismatch (..),
    InvalidContentLength (..),
    ConnectionSpecificField (..),
    FieldSectionTooLargeForPeer (..),
    StreamTerminated (..),
    ApplicationProtocolError (..),
) where

import Control.Concurrent (killThread)
import Control.Concurrent.STM (STM, atomically, orElse, retry, throwSTM)
import Control.Exception qualified as E
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.UTF8 qualified as UTF8
import Data.IORef
import Data.IP (IPv6)
import Network.HPACK qualified as HPACK
import Network.HTTP.Semantics.Client
import Network.HTTP.Semantics.Client.Internal
import Network.HTTP.Semantics.Error qualified as HE
import Network.QMux (HasSession (..), ping)
import Network.QUIC qualified as QUIC
import Network.QUIC.Internal qualified as QUIC
import System.ThreadManager qualified as T
import Text.Read (readMaybe)

import Imports
import Network.HTTP3.Check
import Network.HTTP3.Config
import Network.HTTP3.Context
import Network.HTTP3.Error
import Network.HTTP3.Recv
import Network.HTTP3.Send
import Network.QPACK
import Network.QPACK.Error (
    ApplicationProtocolError (QpackDecompressionFailed),
    DecodeError,
 )

-- | Configuration for HTTP\/3 or HQ client. For HQ, 'authority' is
--   not used and an server's IP address is used in 'Request'.
data ClientConfig = ClientConfig
    { scheme :: Scheme
    , authority :: Authority
    }

defaultClientConfig :: ClientConfig
defaultClientConfig =
    ClientConfig
        { scheme = "https"
        , authority = "localhost"
        }

-- | Running an HTTP\/3 client.
run :: HasSession c => c -> ClientConfig -> Config -> Client a -> IO a
run conn cconf conf client = runRaising conn cconf conf client retry

-- | 'run', giving up once the 'STM' action succeeds: the connection is
--   closed with H3_NO_ERROR, and what the action gave is returned as
--   'Left'.  A client already done by then is not given up on.  The
--   action is run once more for what it gave: it should go on succeeding
--   once it has, as a deadline does.
--
-- @since 0.2.0
runWith
    :: HasSession c
    => c -> ClientConfig -> Config -> Client a -> STM g -> IO (Either g a)
runWith conn cconf conf client giveUp = do
    r <- E.try $ runRaising conn cconf conf client $ void giveUp
    case r of
        Right x -> return $ Right x
        -- Whatever the client ended with, it was given up on.  Not the
        -- caller being killed, though: that goes on.
        Left (e :: E.SomeException)
            | isAsyncException e -> E.throwIO e
            | otherwise -> do
                mg <- atomically $ (Just <$> giveUp) `orElse` return Nothing
                maybe (E.throwIO e) (return . Left) mg

runRaising
    :: HasSession c => c -> ClientConfig -> Config -> Client a -> STM () -> IO a
runRaising conn ClientConfig{..} conf client giveUp = untranslating $ withContext (toSession conn) conf giveUp (E.throwIO ClientGivenUp) $ \ctx -> do
    forkManaged ctx "H3 client: readerClient" $ readerClient ctx
    -- Given up on, the client is stopped, as http2 does; returning, this
    -- ends the connection as any client returning does.  The client is
    -- the user's: a thread of the application's manager, killed when the
    -- context ends.  It was async's, which no manager saw.
    a <-
        forkAppWithResult ctx "H3 client" $
            client (sendRequest ctx scheme authority) aux
    r <- atomically $ (Just <$> T.waitManagedSTM a) `orElse` (Nothing <$ giveUp)
    maybe (E.throwIO ClientGivenUp) (either E.throwIO return) r
  where
    aux =
        defaultAux
            { auxPossibleClientStreams = fromIntegral <$> QUIC.possibleMyStreams conn
            , auxSendPing = ping conn
            }

-- | What 'runRaising' throws once it has given up, for 'runWith'.
data ClientGivenUp = ClientGivenUp
    deriving (Show)

instance E.Exception ClientGivenUp

readerClient :: Context -> IO ()
readerClient ctx = loop
  where
    loop = do
        mstrm <- accept ctx
        case mstrm of
            Nothing -> return ()
            Just strm -> process strm >> loop
    process strm
        | QUIC.isClientInitiatedUnidirectional sid = return () -- error
        | QUIC.isClientInitiatedBidirectional sid = return ()
        | QUIC.isServerInitiatedUnidirectional sid =
            forkManaged ctx "H3 client: unidirectional handler" $
                unidirectional ctx strm
        -- Server-initiated bidirectional.  RFC 9114, section 6.1: "Clients
        -- MUST treat receipt of a server-initiated bidirectional stream as a
        -- connection error of type H3_STREAM_CREATION_ERROR unless such an
        -- extension has been negotiated."
        | otherwise = abort ctx H3StreamCreationError
      where
        sid = QUIC.streamId strm

-- | The header section of the final response, past any informational (1xx)
-- ones before it.
--
-- RFC 9114, section 4.1: a response may begin with any number of
-- informational responses, each a header section of its own, before the
-- final one.  The first header section was taken for the response: after a
-- 103 (Early Hints) or a 100 (Continue), the client saw that, and the body
-- reader took the final response's HEADERS for trailers and ended the body
-- there, the final response lost.  They are skipped now, as the application
-- has no way here to be handed them.
--
-- RFC 9114 sets no limit on how many there may be, and a server could go on
-- sending them for as long as it liked, the request never answered.  More
-- than 'maxInformational' reset the stream with H3_EXCESSIVE_LOAD: a server
-- has no use for more than a couple -- a 100 and a 103, say.
recvFinalHeader
    :: Context -> QUIC.Stream -> Source -> IO (Maybe TokenHeaderTable)
recvFinalHeader ctx strm src = loop (0 :: Int)
  where
    sid = QUIC.streamId strm
    loop n = do
        mvt <- recvHeader ctx sid src
        case mvt of
            Just vt'@(_, vt)
                | Just status <- getFieldValue tokenStatus vt
                , informational status
                , -- A malformed one is refused by the caller.
                  isNothing (malformedResponse vt') ->
                    if n < maxInformational
                        then loop (n + 1)
                        else do
                            QUIC.resetStream strm H3ExcessiveLoad
                            E.throwIO $ StreamResetIsSent H3ExcessiveLoad
            _ -> return mvt
    informational status = C8.length status == 3 && C8.head status == '1'

-- | How many informational responses 'recvFinalHeader' takes before the
--   final one.
maxInformational :: Int
maxInformational = 10

sendRequest
    :: Context -> Scheme -> Authority -> Request -> (Response -> IO a) -> IO a
sendRequest ctx scm auth (Request outobj) processResponse = translating Nothing $ do
    -- RFC 9114, section 4.2.2: an endpoint "SHOULD NOT send an HTTP message
    -- header that exceeds the indicated size".  Here, so that the caller is
    -- the one told.
    checkHeaderSize ctx hdr'
    sent <- newIORef False
    -- Why we reset the stream, if we did: the reset ends what we receive
    -- too, and that end is not the response's.
    failed <- newIORef Nothing
    -- Stopping the sender, once forked.
    stopSender <- newIORef $ return ()
    refuseIfGoingAway ctx
    -- The server answering is an application running: the connection is
    -- kept alive meanwhile, as over HTTP/2.
    E.bracket (newStreamWith ctx giveUp) (done sent stopSender) $ \strm ->
        keepingAlive ctx $ translating (Just $ QUIC.streamId strm) $ do
            ans <- startRequest ctx strm
            sender <-
                forkAppWithResult ctx "H3 client: sendRequest" $
                    ( do
                        sendHeader ctx strm hdr'
                        whole <- sendBody ctx strm outobj
                        when whole $ do
                            QUIC.shutdownStream strm
                            writeIORef sent True
                    )
                        -- What goes wrong here is thrown away with the thread, and
                        -- the request would be left half sent, with the response
                        -- awaited for good.  Trailers too large for the peer are one
                        -- such thing.
                        `E.catch` \se -> case E.fromException se of
                            _ | isAsyncException se -> E.throwIO se
                            -- The sending part is closed: the server asked us with
                            -- STOP_SENDING to stop, and it has had its RESET_STREAM
                            -- for that already, or we are done with the stream.
                            -- The response may be on its way yet, and resetting
                            -- here takes the stream out of the table, after which
                            -- whatever arrives for it is thrown away: the response
                            -- would be awaited for good.
                            Just QUIC.StreamIsClosed -> return ()
                            _ -> do
                                atomicWriteIORef failed $ Just se
                                QUIC.resetStream strm H3RequestCancelled
            writeIORef stopSender $ killThread $ T.managedThreadId sender
            let recv n = do
                    bs <- recvGivingUp strm n giveUp
                    mfailed <- if C8.null bs then readIORef failed else return Nothing
                    -- The connection's end as an HTTP error, as elsewhere.
                    let failure se = fromMaybe (HE.BadThingHappen se) $ toHTTPError Nothing se
                    maybe (return bs) (E.throwIO . failure) mfailed
            src <- newSourceGivingUp strm (recv 1024) (giveUp >> throwSTM RequestGivenUp)
            let sid = QUIC.streamId strm
            (`E.finally` cancelUnlessReadToEnd ctx sid src) $ do
                mvt <- decoding strm $ recvFinalHeader ctx strm src
                -- A request the GOAWAY rejected had its stream reset to get here.
                answered strm ans
                case mvt of
                    Nothing -> do
                        -- Reset before answering: the code goes to the application,
                        -- which may retry H3_REQUEST_REJECTED (RFC 9114, 4.1.1).
                        mreset <- QUIC.resetReceived strm
                        case mreset of
                            Nothing -> return ()
                            Just err -> E.throwIO $ StreamResetIsReceived err
                        -- Ended with no response: malformed, a stream error only.
                        QUIC.resetStream strm H3MessageError
                        E.throwIO $ StreamResetIsSent H3MessageError
                    Just vt
                        | Just e <- malformedResponse vt -> do
                            QUIC.resetStream strm H3MessageError
                            E.throwIO e
                    Just vt@(_, valtbl) -> do
                        (readB, refH) <-
                            newBodyReader ctx sid src valtbl $ noContent valtbl
                        let rsp = Response $ InpObj vt Nothing (decoding strm readB) refH
                        processResponse rsp
  where
    -- What the decoder finds in a header section (RFC 9204, section 2.2):
    -- a broken one ends the connection, as on the server, and one we must
    -- not take is malformed.  These used to reach the caller as they were.
    decoding strm io =
        io `E.catch` \se -> case () of
            _
                | Just (_ :: DecodeError) <- E.fromException se ->
                    abort ctx QpackDecompressionFailed
                | Just FieldSectionTooLarge <- E.fromException se -> malformed strm
                | Just (_ :: HPACK.DecodeError) <- E.fromException se -> malformed strm
                | otherwise -> E.throwIO se
    malformed strm = do
        QUIC.resetStream strm H3MessageError
        E.throwIO $ StreamResetIsSent H3MessageError
    -- A response defined to have no content: to HEAD, a 204 or a 304, or a
    -- 2xx to CONNECT (RFC 9110, section 6.4.1).  Its content-length, which it
    -- may carry, describes content it does not have; it was checked against
    -- the empty body all the same, and the client refused such a response
    -- with ContentLengthMismatch.
    noContent valtbl =
        method == Just "HEAD"
            || status `elem` [Just "204", Just "304"]
            || (method == Just "CONNECT" && maybe False ("2" `C8.isPrefixOf`) status)
      where
        status = getFieldValue tokenStatus valtbl
    method = snd <$> find ((== ":method") . fst) hdr
    -- Done with the stream: the response has been processed, or waiting for
    -- it was given up -- at a deadline, say.  A request sent in full has had its
    -- FIN, and closing the stream only tidies up.  One that has not is cut
    -- short, and is reset (H3_REQUEST_CANCELLED).  'closeStream' used to be
    -- called either way, and it ends the sending part with a FIN: the server
    -- took a request body cut short for a whole one.  The sender, if it is
    -- still at it, is killed: one blocked in the caller's body used to be
    -- left until the connection ended.
    done :: IORef Bool -> IORef (IO ()) -> QUIC.Stream -> IO ()
    done sent stopSender strm = do
        endRequest ctx strm
        complete <- readIORef sent
        if complete
            then void $ QUIC.closeStreamWith strm H3RequestCancelled giveUp
            else do
                join $ readIORef stopSender
                QUIC.resetStream strm H3RequestCancelled
    -- And once the client is being stopped ('runWith' giving up): it was
    -- left waiting here for the whole 'appGrace', and then killed.
    giveUp = outObjGiveUp outobj `orElse` appEndingSTM ctx
    hdr = outObjHeaders outobj
    isIPv6 = isJust (readMaybe auth :: Maybe IPv6)
    auth'
        | isIPv6 = "[" <> UTF8.fromString auth <> "]"
        | otherwise = UTF8.fromString auth
    hdr'
        -- RFC 9114, section 4.4: CONNECT has neither :scheme nor :path.
        -- One with :protocol has both (RFC 9220).
        | method == Just "CONNECT" && isNothing (lookup ":protocol" hdr) =
            withAuth $ filter ((`notElem` [":scheme", ":path"]) . fst) hdr
        | otherwise = addIfNotExist (":scheme", scm) $ withAuth hdr
    -- The same as Host, if that is given (RFC 9114, section 4.3.1).
    withAuth = addIfNotExist (":authority", fromMaybe auth' $ lookup "host" hdr)
    addIfNotExist keyVal@(key, _) hs = case find (\(k, _) -> k == key) hs of
        Nothing -> keyVal : hs
        Just _ -> hs
