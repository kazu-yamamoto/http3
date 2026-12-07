{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP3.Context (
    Context,
    withContext,
    unidirectional,
    cancelStream,
    isH3Server,
    isH3Client,
    accept,
    qpackEncode,
    qpackDecodeWith,
    newStreamWith,
    recvGivingUp,
    closeStream,
    pReadMaker,
    abort,
    getHooks,
    Hooks (..), -- re-export
    getMySockAddr,
    getPeerSockAddr,
    getMaxFieldSectionSize,
    getPeerMaxFieldSectionSize,
    forkManaged,
    forkApp,
    forkLibWithResult,
    forkAppWithResult,
    stoppingSTM,
    appEndingSTM,
    forkAppFinally,
    keepingAlive,
    Stopping (..),
    recvOrStop,
    isAsyncException,
    admitRequest,
    requestDone,
    goAway,
    goAwayAll,
    Answer,
    refuseIfGoingAway,
    startRequest,
    answered,
    endRequest,
    waitPTO,
    drained,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (forM, forM_, void, when)
import Data.ByteString (ByteString)
import Data.IORef
import Data.Maybe (isJust)
import Network.ByteOrder (withWriteBuffer)
import Network.HTTP.Semantics.Client
import Network.HTTP.Semantics.Client.Internal (RequestGivenUp (..))
import qualified Network.HTTP.Semantics.Error as HE
import Network.QMux (
    Session,
    getSockAddrs,
    keepAlive,
    probeTimeout,
    sessionIsClient,
    setNormalClose,
 )
import Network.QUIC hiding (keepAlive, setNormalClose)
import Network.QUIC.Internal (
    encodeInt',
    toDelay,
 )
import Network.QUIC.Types.Int64Map (Int64Map)
import qualified Network.QUIC.Types.Int64Map as IntMap
import Network.QUIC.Types.Int64Set (Int64Set)
import qualified Network.QUIC.Types.Int64Set as IntSet
import Network.Socket (SockAddr)
import qualified System.ThreadManager as T

import Network.HTTP3.Config
import Network.HTTP3.Control
import Network.HTTP3.Error
import Network.HTTP3.Frame
import Network.HTTP3.Stream
import Network.QPACK
import Network.QPACK.Internal

data Context = Context
    { ctxSession :: Session
    , ctxQEncoder :: QEncoder
    , ctxQDecoder :: STM () -> QDecoder
    , ctxUniSwitch :: H3StreamType -> InstructionHandler
    , ctxPReadMaker :: PositionReadMaker
    , ctxThreadManager :: T.ThreadManager
    -- ^ The library's own threads, which end by themselves once the
    --   manager is stopped ('T.waitStoppingSTM').
    , ctxAppThreadManager :: T.ThreadManager
    -- ^ The threads which run the application's code, which knows
    --   nothing of that: they are given 'appGrace', then killed.
    , ctxAppEnding :: TVar Bool
    -- ^ Set once the action is done, for a wait of the application's
    --   to end on ('appEndingSTM').
    , ctxHooks :: Hooks
    , ctxMySockAddr :: SockAddr
    , ctxPeerSockAddr :: SockAddr
    , ctxMaxFieldSectionSize :: Int
    -- ^ What we told the peer we would accept, and so the most of any one
    -- frame we are willing to hold in memory while it arrives.
    , ctxCancelStream :: StreamId -> IO ()
    -- ^ Sending a Stream Cancellation on our QPACK decoder stream
    , ctxPeerMaxFieldSectionSize :: IO Int
    -- ^ The peer's SETTINGS_MAX_FIELD_SECTION_SIZE, or 'maxBound' until its
    -- SETTINGS have arrived
    , ctxSendControl :: [H3Frame] -> IO ()
    , ctxGoAway :: TVar (Maybe StreamId)
    -- ^ Server only: the ID of our GOAWAY, from which no request is taken.
    , ctxLastRequest :: TVar (Maybe StreamId)
    -- ^ Server only: the largest request stream taken.
    , ctxInFlight :: TVar Int64Set
    -- ^ Server only: the request streams taken and not yet done with.
    , ctxPeerGoAway :: TVar (Maybe StreamId)
    -- ^ Client only: the ID of the server's last GOAWAY.
    , ctxRequests :: TVar (Int64Map (Stream, TVar Answer))
    -- ^ Client only: the requests sent and not yet done with.
    }

-- | Where a request of a client stands with its response.
data Answer = Waiting | Answered | Rejected deriving (Eq)

-- | Running an action with a context, and seeing this connection's own
--   threads out before returning: they are using the connection, which
--   the caller tears down once this returns.
--
-- The application's threads waiting on us are told ('appEndingSTM') and
-- given 'appGrace' to return; the ones still there are killed, as user
-- code is, at once on an asynchronous exception.  The library's threads
-- are told and return by themselves; one which has not after
-- 'stopTimeout' is killed as the last resort.  The waits are capped because an
-- application which swallows the exception could otherwise keep this from
-- ever returning.  quic waits for its own threads with no cap, because
-- those are all its own and are known to end.
--
-- Setting the connection up gives up on the given 'STM' action, and the
-- given 'IO' action is the result then.
withContext
    :: Session -> Config -> STM () -> IO a -> (Context -> IO a) -> IO a
withContext conn conf opening givenUp action =
    E.try (newContext conn conf opening)
        >>= either (\SetupGivenUp -> givenUp) (withContext' action)

-- | The encoder and decoder streams' writers are forked here, not while the
--   context is made: a setup failing after them would leave them with
--   nobody to stop them.
withContext' :: (Context -> IO a) -> (Context, IO (), IO ()) -> IO a
withContext' action (ctx, writerE, writerD) = do
    let lib = ctxThreadManager ctx
        app = ctxAppThreadManager ctx
        waitFor mgr _ = void $ T.waitUntilAllGoneFor mgr stopTimeout
        forkWriter = do
            T.forkManaged lib "H3 encoder stream" $ endingOnConnectionError writerE
            T.forkManaged lib "H3 decoder stream" $ endingOnConnectionError writerD
    T.stopGracefullyAfter
        lib
        stopTimeout
        (forkWriter >> T.stopAfter app closing (waitFor app))
        $ waitFor lib
  where
    closing = E.mask $ \restore -> do
        r <- E.try $ restore $ action ctx
        atomically $ writeTVar (ctxAppEnding ctx) True
        case r of
            Left e | isAsyncException e -> return ()
            _ -> void $ T.waitUntilAllGoneFor (ctxAppThreadManager ctx) appGrace
        either (E.throwIO :: E.SomeException -> IO a) return r

-- | How long the threads are given to end after they have been told to,
--   in microseconds.  Unwinding takes milliseconds; this is for one that
--   does not stop.  Three such waits and 'appGrace' fit in the 5 s quic
--   gives the application's thread.
stopTimeout :: Int
stopTimeout = 1000000

-- | How long the application's threads are given to return once the
--   action is done, before they are killed, as over HTTP\/2.
appGrace :: Int
appGrace = 1000000

-- | The most of a frame on the peer's control stream held while it arrives.
--   SETTINGS_MAX_FIELD_SECTION_SIZE was used, which is about field sections
--   and set by the user: set low, it refused an ordinary large SETTINGS.
maxControlFrameSize :: Int
maxControlFrameSize = 65536

-- | A context, and the writers of our encoder and decoder streams, to be
--   forked.
newContext :: Session -> Config -> STM () -> IO (Context, IO (), IO ())
newContext conn conf opening = do
    -- RFC 9114 Sec 5.2: a normal end is closed with H3_NO_ERROR, and the
    -- peer's is taken as one.
    setNormalClose conn H3NoError
    ctxThreadManager <- T.newThreadManager
    -- Our writes on the critical streams give up once we are stopping,
    -- as a peer granting no credit would hold them for good.
    (sendEI, sendDI, ctxSendControl, writerE, writerD) <-
        setupUnidirectional conn conf (T.waitStoppingSTM ctxThreadManager) opening
    (ctxQEncoder, handleDI, dyntblE) <- newQEncoder (confQEncoderConfig conf) sendEI
    -- newQDecoder passes dyntbl for decoder to handleEI internally
    -- A section blocked on the peer's encoder stream gives up as the
    -- library's reads do, and with the connection's end, after which the
    -- entries it waits for never arrive.
    let giveUp =
            (T.waitStoppingSTM ctxThreadManager >> throwSTM Stopping)
                `orElse` waitFinishedSTM conn
    (ctxQDecoder, handleEI) <-
        newQDecoderStoppableBySection (confQDecoderConfig conf) sendDI giveUp
    let ctxMaxFieldSectionSize = dcMaxFieldSectionSize $ confQDecoderConfig conf
    ctxPeerGoAway <- newTVarIO Nothing
    ctxRequests <- newTVarIO IntMap.empty
    let onGoaway
            | sessionIsClient conn = rejectAbove ctxPeerGoAway ctxRequests . fromIntegral
            | otherwise = \_ -> return ()
    cst <- newControlState onGoaway
    ctl <- controlStream conn maxControlFrameSize dyntblE cst <$> newIORef IInit
    let ctxPeerMaxFieldSectionSize = getHeaderSize dyntblE
    seen <- newIORef []
    (ctxMySockAddr, ctxPeerSockAddr) <- getSockAddrs conn
    let handleDI' recv = handleDI recv `E.catch` abortWith QpackDecoderStreamError
        handleEI' recv = handleEI recv `E.catch` abortWith QpackEncoderStreamError
        ctxUniSwitch = switch conn seen ctl handleEI' handleDI'
        ctxPReadMaker = confPositionReadMaker conf
        ctxHooks = confHooks conf
    let ctxCancelStream sid
            -- RFC 9204, section 4.4.2: "A decoder with a maximum dynamic table
            -- capacity equal to zero MAY omit sending Stream Cancellations",
            -- since the encoder then has nothing to release.
            | dcMaxTableCapacity (confQDecoderConfig conf) == 0 = return ()
            | otherwise =
                -- The stream is being given up on, and so, quite possibly, is
                -- the connection; there is nobody to report a failure to.
                (encodeDecoderInstructions [StreamCancellation sid] >>= sendDI)
                    `E.catch` ignoreSync
    ctxAppThreadManager <- T.newThreadManager
    ctxAppEnding <- newTVarIO False
    ctxGoAway <- newTVarIO Nothing
    ctxLastRequest <- newTVarIO Nothing
    ctxInFlight <- newTVarIO IntSet.empty
    let ctxSession = conn
    return (Context{..}, writerE, writerD)
  where
    ignoreSync :: E.SomeException -> IO ()
    ignoreSync se
        | isAsyncException se = E.throwIO se
        | otherwise = return ()
    abortWith :: ApplicationProtocolError -> E.SomeException -> IO ()
    -- A QUIC exception says the connection is over, not that the peer's
    -- instructions were bad: passed on, as the control stream's are.
    abortWith aerr se
        | isAsyncException se = E.throwIO se
        | isJust (E.fromException se :: Maybe QUICException) = E.throwIO se
        | isJust (E.fromException se :: Maybe Stopping) = E.throwIO se
        | otherwise = connectionError conn aerr

isAsyncException :: E.Exception e => e -> Bool
isAsyncException e =
    case E.fromException (E.toException e) of
        Just (E.SomeAsyncException _) -> True
        Nothing -> False

-- | The handler for a unidirectional stream the peer opened, by its type.
--
-- The control stream and the two QPACK streams are critical: a peer may open
-- each of them only once (RFC 9114, section 6.2.1; RFC 9204, section 4.2),
-- and may not close any of them.  The control stream handler sees to the
-- closing itself; the QPACK ones are library code that simply returns when
-- the stream ends.
switch
    :: Session
    -> IORef [H3StreamType]
    -- ^ The critical streams the peer has opened so far
    -> InstructionHandler
    -> InstructionHandler
    -> InstructionHandler
    -> H3StreamType
    -> InstructionHandler
switch conn seen ctl handleEI handleDI styp = case styp of
    H3ControlStreams -> once ctl
    QPACKEncoderStream -> once $ closing handleEI
    QPACKDecoderStream -> once $ closing handleDI
    -- RFC 9114, section 6.2.2: "Only servers can push; if a server receives
    -- a client-initiated push stream, this MUST be treated as a connection
    -- error of type H3_STREAM_CREATION_ERROR."  And section 4.6: a client
    -- "MUST treat receipt of a push stream as a connection error of type
    -- H3_ID_ERROR when no MAX_PUSH_ID frame has been sent", which this client
    -- never does.
    H3PushStreams
        | not (sessionIsClient conn) -> \_ -> connectionError conn H3StreamCreationError
        | otherwise -> \_ -> connectionError conn H3IdError
    -- 'unidirectional' does not get here with an unknown type.
    H3StreamTypeUnknown _ -> \_ -> return ()
  where
    once, closing :: InstructionHandler -> InstructionHandler
    once handler recv = do
        dup <- atomicModifyIORef' seen $ \ts -> (styp : ts, styp `elem` ts)
        if dup
            then connectionError conn H3StreamCreationError
            else handler recv
    closing handler recv = do
        handler recv
        connectionError conn H3ClosedCriticalStream

isH3Server :: Context -> Bool
isH3Server Context{..} = not $ sessionIsClient ctxSession

isH3Client :: Context -> Bool
isH3Client Context{..} = sessionIsClient ctxSession

-- | The next stream the peer opens, or 'Nothing' once we are stopping or
--   the connection has ended normally, as by the peer's H3_NO_ERROR.  A
--   failed connection is told by 'acceptStream', as before.
accept :: Context -> IO (Maybe Stream)
accept Context{..} =
    ( either (const Nothing) Just
        <$> acceptStreamWith ctxSession (T.waitStoppingSTM ctxThreadManager)
    )
        `E.catch` \e -> case e of
            ConnectionIsClosed _ -> return Nothing
            _ -> E.throwIO e

-- | 'recvStream' for the library's own streams, which gives up with
--   'Stopping' once we are stopping.
recvOrStop :: Context -> Stream -> Int -> IO ByteString
recvOrStop Context{..} strm n =
    recvStreamWith strm n (T.waitStoppingSTM ctxThreadManager)
        >>= either (\_ -> E.throwIO Stopping) return

qpackEncode :: Context -> QEncoder
qpackEncode Context{..} = ctxQEncoder

-- | The QPACK decoder, giving up a blocked section when the 'STM' action
--   throws, as well as when the connection ends.
qpackDecodeWith :: Context -> STM () -> QDecoder
qpackDecodeWith Context{..} = ctxQDecoder

cancelStream :: Context -> StreamId -> IO ()
cancelStream Context{..} = ctxCancelStream

unidirectional :: Context -> Stream -> IO ()
unidirectional ctx@Context{..} strm = do
    -- The type is a variable-length integer (RFC 9114, section 6.2), so one,
    -- two, four or eight octets -- not the single one it used to be read as,
    -- which cut anything from 0x40 up in half and handed the tail of the type
    -- to a handler as though it were the stream's contents.
    mtyp <- recvQInt (recvOrStop ctx strm)
    case mtyp of
        -- The peer opened a unidirectional stream and closed it without
        -- saying what it was for.  Nothing to dispatch to; this used to be a
        -- pattern match failure.
        --
        -- Closed here, as below, because only a stream we close is counted
        -- as done with, and so given back to the peer's limit on the
        -- unidirectional streams it may open.  One left unclosed is lost to
        -- it for good.
        Nothing -> closeStream strm
        Just i -> case toH3StreamType i of
            -- RFC 9114, section 6.2: "Recipients of unknown stream types MUST
            -- either abort reading of the stream or discard incoming data
            -- without further processing.  If reading is aborted, the
            -- recipient SHOULD use the H3_STREAM_CREATION_ERROR error code".
            -- Neither was done: whatever the peer sent was left where it
            -- arrived, for as long as the connection lasted.
            H3StreamTypeUnknown _ -> do
                stopStream strm H3StreamCreationError
                closeStream strm
            styp -> ctxUniSwitch styp (recvOrStop ctx strm)

-- | Opening a stream for a request, giving up once the 'STM' action
--   succeeds by throwing 'RequestGivenUp'.
newStreamWith :: Context -> STM () -> IO Stream
newStreamWith Context{..} giveUp =
    streamWith ctxSession giveUp
        >>= either (\_ -> E.throwIO RequestGivenUp) return

-- | 'recvStream' for a client request, which gives up as 'newStreamWith'.
recvGivingUp :: Stream -> Int -> STM () -> IO ByteString
recvGivingUp strm n giveUp =
    recvStreamWith strm n giveUp >>= either (\_ -> E.throwIO RequestGivenUp) return

pReadMaker :: Context -> PositionReadMaker
pReadMaker = ctxPReadMaker

forkManaged :: Context -> String -> IO () -> IO ()
forkManaged Context{..} label =
    T.forkManaged ctxThreadManager label . endingOnConnectionError

-- | A thread running the application's code.  No timer: the connection
--   is supervised by quic's idle timeout, and an application may take as
--   long as it likes, as over HTTP\/2.
forkApp :: Context -> String -> IO () -> IO ()
forkApp Context{..} label =
    T.forkManaged ctxAppThreadManager label . endingOnConnectionError

-- | Keeping the connection alive while an application runs, for as long
--   as the peer answers ('QUIC.keepAlive').
keepingAlive :: Context -> IO a -> IO a
keepingAlive Context{..} = keepAlive ctxSession

-- | 'forkApp' with a cleanup.  The cleanup may meet the connection's end
--   too, by touching a stream of the connection gone.
forkAppFinally :: Context -> String -> IO () -> IO () -> IO ()
forkAppFinally Context{..} label io final =
    T.forkManagedFinally
        ctxAppThreadManager
        label
        (endingOnConnectionError io)
        (endingOnConnectionError final)

-- | A thread seeing the connection end, however it did, ends there
-- quietly: why is said once, by the connection, not by each thread.  One
-- waiting on a connection the peer closed with an error used to die of it,
-- reported as uncaught.
endingOnConnectionError :: IO () -> IO ()
endingOnConnectionError io =
    io
        `E.catches` [ E.Handler $ \e -> case e of
                        ApplicationProtocolErrorIsSent _ _ -> return ()
                        ApplicationProtocolErrorIsReceived _ _ -> return ()
                        TransportErrorIsSent _ _ -> return ()
                        TransportErrorIsReceived _ _ -> return ()
                        ConnectionIsClosed _ -> return ()
                        ConnectionIsTimeout _ -> return ()
                        ConnectionIsReset -> return ()
                        _ -> E.throwIO e
                    , E.Handler $ \e -> case e of
                        HE.ConnectionIsClosed -> return ()
                        HE.ConnectionIsTimeout -> return ()
                        HE.ConnectionIsReset -> return ()
                        HE.ConnectionErrorIsReceived _ _ -> return ()
                        HE.ConnectionErrorIsSent _ _ -> return ()
                        _ -> E.throwIO e
                    , E.Handler $ \Stopping -> return ()
                    ]

-- | Closing the connection with this error, and stopping here: see
-- 'connectionError'.
abort :: Context -> ApplicationProtocolError -> IO a
abort ctx = connectionError (ctxSession ctx)

getHooks :: Context -> Hooks
getHooks = ctxHooks

getMySockAddr :: Context -> SockAddr
getMySockAddr = ctxMySockAddr

getPeerSockAddr :: Context -> SockAddr
getPeerSockAddr = ctxPeerSockAddr

getMaxFieldSectionSize :: Context -> Int
getMaxFieldSectionSize = ctxMaxFieldSectionSize

getPeerMaxFieldSectionSize :: Context -> IO Int
getPeerMaxFieldSectionSize = ctxPeerMaxFieldSectionSize

----------------------------------------------------------------
-- GOAWAY of ours (RFC 9114, section 5.2)

-- | Taking a request stream, unless our GOAWAY has gone out at or below
--   it.  One that is not taken must be rejected, not processed.
admitRequest :: Context -> StreamId -> IO Bool
admitRequest Context{..} sid = atomically $ do
    lim <- readTVar ctxGoAway
    if maybe False (sid >=) lim
        then return False
        else do
            modifyTVar' ctxLastRequest $ Just . maybe sid (max sid)
            modifyTVar' ctxInFlight $ IntSet.insert sid
            return True

-- | Done with a request stream taken by 'admitRequest'.
requestDone :: Context -> StreamId -> IO ()
requestDone Context{..} sid = atomically $ modifyTVar' ctxInFlight $ IntSet.delete sid

-- | Sending GOAWAY once, with the first request stream not taken: the
--   streams taken so far are still answered.
goAway :: Context -> IO ()
goAway ctx@Context{..} = do
    mlim <- atomically $ do
        old <- readTVar ctxGoAway
        case old of
            Just _ -> return Nothing
            Nothing -> do
                lim <- maybe 0 (+ 4) <$> readTVar ctxLastRequest
                writeTVar ctxGoAway $ Just lim
                return $ Just lim
    case mlim of
        Nothing -> return ()
        Just lim -> sendGoAway ctx lim

-- | The first of two GOAWAYs: the largest identifier, which stops the
--   client sending requests and takes every one already on its way.
goAwayAll :: Context -> IO ()
goAwayAll ctx = sendGoAway ctx $ 2 ^ (62 :: Int) - 4

-- | Waiting for the connection's probe timeout, which is at least a round
--   trip, or until the context is stopping.
waitPTO :: Context -> IO ()
waitPTO ctx@Context{..} = do
    pto <- probeTimeout ctxSession
    expired <- registerDelay $ toDelay pto
    atomically $ (readTVar expired >>= check) `orElse` stoppingSTM ctx

-- | Succeeding once the context is stopping: what a library thread waits
--   for alongside what it waits for, and ends on.
stoppingSTM :: Context -> STM ()
stoppingSTM Context{..} = T.waitStoppingSTM ctxThreadManager

-- | Succeeding once the action is done: what a wait of the application's
--   ends on, before the application's threads are killed.
appEndingSTM :: Context -> STM ()
appEndingSTM Context{..} = readTVar ctxAppEnding >>= check

-- | A library thread whose end is waited for: told to stop with a grace
--   when the context ends ('withContext').
forkLibWithResult :: Context -> String -> IO a -> IO (T.Managed a)
forkLibWithResult Context{..} = T.forkManagedResult ctxThreadManager

-- | A thread of the application's code whose end is waited for: given
--   'appGrace', then killed, when the context ends ('withContext').
forkAppWithResult :: Context -> String -> IO a -> IO (T.Managed a)
forkAppWithResult Context{..} = T.forkManagedResult ctxAppThreadManager

sendGoAway :: Context -> StreamId -> IO ()
sendGoAway Context{..} lim = do
    payload <- withWriteBuffer 8 $ \wbuf -> encodeInt' wbuf $ fromIntegral lim
    ctxSendControl [H3Frame H3FrameGoaway payload]

-- | Waiting until our GOAWAY is out and no request taken is left.
drained :: Context -> STM ()
drained Context{..} = do
    readTVar ctxGoAway >>= check . isJust
    readTVar ctxInFlight >>= check . IntSet.null

----------------------------------------------------------------
-- GOAWAY of the server's (RFC 9114, section 5.2)

-- | No new request after the server's GOAWAY: "Endpoints MUST NOT initiate
--   new requests or promises on the connection after receipt of a GOAWAY".
refuseIfGoingAway :: Context -> IO ()
refuseIfGoingAway Context{..} = do
    goingaway <- isJust <$> readTVarIO ctxPeerGoAway
    when goingaway $ E.throwIO $ HE.RequestIsUnprocessed Nothing

-- | Taking a request stream on, or refusing it: no request is made after
--   the server's GOAWAY, and one at or above its ID will not be processed.
--   'HE.RequestIsUnprocessed' says the request may be retried elsewhere.
startRequest :: Context -> Stream -> IO (TVar Answer)
startRequest Context{..} strm = do
    mans <- atomically $ do
        lim <- readTVar ctxPeerGoAway
        if maybe False (streamId strm >=) lim
            then return Nothing
            else do
                ans <- newTVar Waiting
                modifyTVar' ctxRequests $ IntMap.insert (streamId strm) (strm, ans)
                return $ Just ans
    maybe (E.throwIO $ unprocessed strm) return mans

-- | The response has begun; or, if the GOAWAY rejected the request,
--   'HE.RequestIsUnprocessed'.
answered :: Stream -> TVar Answer -> IO ()
answered strm ans = atomically $ do
    a <- readTVar ans
    when (a == Rejected) $ throwSTM $ unprocessed strm
    writeTVar ans Answered

endRequest :: Context -> Stream -> IO ()
endRequest Context{..} strm =
    atomically $ modifyTVar' ctxRequests $ IntMap.delete $ streamId strm

-- | Requests at or above the GOAWAY's ID still waiting for a response are
--   rejected, and their streams reset so that the wait ends.
rejectAbove
    :: TVar (Maybe StreamId)
    -> TVar (Int64Map (Stream, TVar Answer))
    -> StreamId
    -> IO ()
rejectAbove peerGoAway requests lim = do
    strms <- atomically $ do
        modifyTVar' peerGoAway $ Just . maybe lim (min lim)
        (_, above) <- IntMap.split (lim - 1) <$> readTVar requests
        fmap concat $ forM (IntMap.elems above) $ \(strm, ans) -> do
            a <- readTVar ans
            if a == Waiting
                then [strm] <$ writeTVar ans Rejected
                else return []
    forM_ strms $ \strm -> resetStream strm H3RequestCancelled

unprocessed :: Stream -> HE.HTTPError
unprocessed = HE.RequestIsUnprocessed . Just . fromIntegral . streamId
