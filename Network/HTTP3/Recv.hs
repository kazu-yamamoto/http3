{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP3.Recv (
    Source,
    newSource,
    newSourceOrStop,
    newSourceReading,
    newSourceGivingUp,
    readSource,
    readSource',
    recvHeader,
    newBodyReader,
    cancelUnlessReadToEnd,
    connectionSpecificField,
    invalidContentLength,
) where

import Control.Concurrent.STM (STM)
import qualified Control.Concurrent.STM as STM
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Network.QUIC

import Imports
import Network.HTTP3.Context
import Network.HTTP3.Error
import Network.HTTP3.Frame
import Network.QPACK.Error (FieldSectionTooLarge (..))

data Source = Source
    { sourceStream :: Stream
    , sourceRead :: IO ByteString
    , sourcePending :: IORef (Maybe ByteString)
    , sourceReadToEnd :: IORef Bool
    -- ^ Whether the body reader has come to the end of the stream between two
    -- frames, and so has processed every field section on it.
    , sourceGiveUp :: STM ()
    -- ^ What a field section blocked on the encoder stream gives up on, by
    -- throwing, besides the connection's end.
    }

newSource :: Stream -> IO Source
newSource strm = newSourceReading strm $ recvStream strm 1024

-- | A source which gives up with 'Stopping' once the context is stopping.
newSourceOrStop :: Context -> Stream -> IO Source
newSourceOrStop ctx strm = newSourceReading strm $ recvOrStop ctx strm 1024

-- | A source reading the stream with the action given.
newSourceReading :: Stream -> IO ByteString -> IO Source
newSourceReading strm rd = newSourceGivingUp strm rd STM.retry

-- | 'newSourceReading' whose blocked field sections give up on the 'STM' action.
newSourceGivingUp :: Stream -> IO ByteString -> STM () -> IO Source
newSourceGivingUp strm rd giveUp =
    Source strm rd <$> newIORef Nothing <*> newIORef False <*> pure giveUp

-- | Telling the peer's QPACK encoder, unless the stream has been read to its
--   end, that the field sections left on it will never be processed (RFC 9204,
--   section 4.4.2): until it is told, it keeps the entries they refer to.
--
-- A stream the peer reset has not been read to its end, even if it looks so:
-- the reset reads as an end, and one that lands between two frames used to
-- be taken for the real thing.  Nothing is lost by telling an encoder about a
-- stream it has nothing outstanding on.
cancelUnlessReadToEnd :: Context -> StreamId -> Source -> IO ()
cancelUnlessReadToEnd ctx sid Source{..} = do
    done <- readIORef sourceReadToEnd
    reset <- isJust <$> resetReceived sourceStream
    when (not done || reset) $ cancelStream ctx sid

readSource :: Source -> IO ByteString
readSource Source{..} = do
    mx <- readIORef sourcePending
    case mx of
        Nothing -> sourceRead
        Just x -> do
            writeIORef sourcePending Nothing
            return x

readSource' :: Source -> IO (ByteString, Bool)
readSource' src = do
    x <- readSource src
    return $ if x == "" then (x, True) else (x, False)

pushbackSource :: Source -> ByteString -> IO ()
pushbackSource _ "" = return ()
pushbackSource Source{..} bs = writeIORef sourcePending $ Just bs

-- | A PUSH_PROMISE on a request stream.  A server cannot receive one (RFC
-- 9114, section 7.2.5), and a client that has sent no MAX_PUSH_ID, as ours
-- never does, has allowed none (section 4.6).  It used to be ignored.
pushPromise :: Context -> IO a
pushPromise ctx
    | isH3Server ctx = abort ctx H3FrameUnexpected
    | otherwise = abort ctx H3IdError

recvHeader :: Context -> StreamId -> Source -> IO (Maybe TokenHeaderTable)
recvHeader ctx sid src = loop IInit
  where
    lim = getMaxFieldSectionSize ctx
    loop st = do
        bs <- readSource src
        if bs == ""
            then do
                -- Cut off in the middle of a frame, not reset: RFC 9114,
                -- section 7.1, makes that a connection error.  Only on the
                -- server: a client's end may be its own reset ('rejectAbove').
                mreset <- resetReceived $ sourceStream src
                when (isH3Server ctx && isNothing mreset && st /= IInit) $
                    abort ctx H3FrameError
                return Nothing
            else case parseH3Frame lim st bs of
                -- A field section longer than we said we would take, before
                -- it is decoded: the request is refused with 431 (RFC 9114,
                -- section 4.2.2), as one that decodes to too much is.  It
                -- used to close the connection with H3_EXCESSIVE_LOAD.
                ITooLong H3FrameHeaders _ -> E.throwIO FieldSectionTooLarge
                ITooLong _ _ -> do
                    abort ctx H3ExcessiveLoad
                st0
                    -- Nothing here drains DATA, so it is not covered by the
                    -- length cap; and it is not allowed before HEADERS
                    -- anyway.  Refuse it as soon as the type is known, rather
                    -- than after buffering whatever length it claimed.
                    | Just H3FrameData <- frameTypeOf st0 -> do
                        abort ctx H3FrameUnexpected
                IDone typ payload leftover
                    | typ == H3FrameHeaders -> do
                        pushbackSource src leftover
                        Just <$> qpackDecodeWith ctx (sourceGiveUp src) sid payload
                    | typ == H3FramePushPromise -> pushPromise ctx
                    | permittedInRequestStream typ -> do
                        pushbackSource src leftover
                        loop IInit
                    | otherwise -> do
                        abort ctx H3FrameUnexpected
                st' -> loop st'

-- | The first connection-specific field in a field section, if any.
--
-- RFC 9114, section 4.2: "An endpoint MUST NOT generate an HTTP/3 field
-- section containing connection-specific fields; any message containing
-- connection-specific fields MUST be treated as malformed."  It names
-- Connection, Keep-Alive, Proxy-Connection, Transfer-Encoding and Upgrade,
-- and lets TE through only with the value "trailers".  Everything else a
-- Connection field could name is a connection-specific field too, but then
-- the Connection field is there to be refused.
connectionSpecificField :: TokenHeaderTable -> Maybe ByteString
connectionSpecificField (ths, vt)
    | isJust (getFieldValue tokenConnection vt) = Just "connection"
    | isJust (getFieldValue tokenTransferEncoding vt) = Just "transfer-encoding"
    | maybe False (/= "trailers") (getFieldValue tokenTE vt) = Just "te"
    | otherwise = find (`elem` byName) $ map (foldedCase . tokenKey . fst) ths
  where
    -- No tokens of their own.
    byName = ["keep-alive", "proxy-connection", "upgrade"]

-- | The content-length of a message, if it has a valid one: digits alone
--   (RFC 9110, section 8.6), few enough not to overflow.  'C8.readInt' was
--   used, which took "12abc" for 12, and let a sign or an overflow through.
contentLength :: ValueTable -> Maybe Int
contentLength vt = getFieldValue tokenContentLength vt >>= parse
  where
    parse v
        | not (BS.null v)
        , BS.length v <= 18
        , BS.all (\w -> w >= 0x30 && w <= 0x39) v =
            fst <$> C8.readInt v
        | otherwise = Nothing

-- | The content-length of a message, when it is not a valid one: the
--   message is malformed (RFC 9114, section 4.1.2).
invalidContentLength :: ValueTable -> Maybe ByteString
invalidContentLength vt = case getFieldValue tokenContentLength vt of
    Just v | isNothing (contentLength vt) -> Just v
    _ -> Nothing

-- | A body reader for one message, and the place its trailers will appear.
--
-- The reader counts what it hands out and checks the total against
-- content-length when the body ends, since a message whose content does not
-- match what it declared is malformed (RFC 9114, section 4.1.2).
--
-- Only what is actually read is counted, so a body the application never asks
-- for is never checked. Answering that would mean draining it on the
-- application's behalf, which is a different design from the one here.
--
-- A message defined to have no content -- a response to HEAD, a 204 or a
-- 304, say -- can carry a content-length that describes content it does not
-- have (RFC 9114, section 4.1.2).  For one of those the content is taken to
-- be empty, whatever its content-length says: DATA on it is malformed.
newBodyReader
    :: Context
    -> StreamId
    -> Source
    -> ValueTable
    -> Bool
    -- ^ Whether the message is defined to have no content
    -> IO (IO (ByteString, Bool), IORef (Maybe TokenHeaderTable))
newBodyReader ctx sid src vt noContent = do
    refI <- newIORef IInit
    refH <- newIORef Nothing
    refL <- newIORef 0
    let mcl
            | noContent = Just 0
            | otherwise = contentLength vt
    return (translating (Just sid) $ recvBody ctx sid src refI refH mcl refL, refH)

recvBody
    :: Context
    -> StreamId
    -> Source
    -> IORef IFrame
    -> IORef (Maybe TokenHeaderTable)
    -> Maybe Int
    -> IORef Int
    -> IO (ByteString, Bool)
recvBody ctx sid src refI refH mcl refL = do
    st <- readIORef refI
    loop st
  where
    lim = getMaxFieldSectionSize ctx
    endOfBody = do
        case mcl of
            Nothing -> return ()
            Just cl -> do
                len <- readIORef refL
                when (cl /= len) $ E.throwIO $ ContentLengthMismatch cl len
        return ("", True)
    chunk bs = do
        modifyIORef' refL (+ BS.length bs)
        return (bs, False)
    -- The rest of the stream after the trailers, which may hold no HEADERS
    -- or DATA (RFC 9114, section 4.1).  It used to be dropped unread: the
    -- frames in the same read as the trailers, and whatever came after them.
    afterTrailers st = do
        bs <- readSource src
        if bs == ""
            then do
                when (st /= IInit) $ abort ctx H3FrameError
                writeIORef (sourceReadToEnd src) True
            else case parseH3Frame lim st bs of
                ITooLong _ _ -> abort ctx H3ExcessiveLoad
                st0
                    | Just typ <- frameTypeOf st0
                    , typ == H3FrameData || typ == H3FrameHeaders ->
                        abort ctx H3FrameUnexpected
                IDone typ _ leftover
                    | typ == H3FramePushPromise -> pushPromise ctx
                    | permittedInRequestStream typ -> do
                        pushbackSource src leftover
                        afterTrailers IInit
                    | otherwise -> abort ctx H3FrameUnexpected
                st' -> afterTrailers st'
    loop st = do
        bs <- readSource src
        if bs == ""
            then do
                -- The end of the stream, but not always of the body.  quic
                -- tells a reset of the peer's as an end too, and a stream
                -- that ends in the middle of a frame was cut off: RFC 9114,
                -- section 7.1, makes that a connection error.  Both used to
                -- be taken for the end of the body, so that a body cut
                -- short was delivered as a whole one if it had no
                -- content-length to check.
                mreset <- resetReceived $ sourceStream src
                case mreset of
                    Just aerr -> E.throwIO $ StreamResetIsReceived aerr
                    Nothing
                        | st /= IInit -> do
                            abort ctx H3FrameError
                        | otherwise -> do
                            writeIORef (sourceReadToEnd src) True
                            endOfBody
            else case parseH3Frame lim st bs of
                ITooLong _ _ -> do
                    abort ctx H3ExcessiveLoad
                IPay H3FrameData siz received bss -> do
                    let st' = IPay H3FrameData siz received []
                    if null bss
                        then loop st'
                        else do
                            writeIORef refI st'
                            chunk $ BS.concat $ reverse bss
                IDone typ payload leftover
                    | typ == H3FrameHeaders -> do
                        writeIORef refI IInit
                        hdr <- qpackDecodeWith ctx (sourceGiveUp src) sid payload
                        case connectionSpecificField hdr of
                            Nothing -> return ()
                            Just name -> E.throwIO $ ConnectionSpecificField name
                        writeIORef refH $ Just hdr
                        pushbackSource src leftover
                        afterTrailers IInit
                        endOfBody
                    | typ == H3FrameData -> do
                        writeIORef refI IInit
                        pushbackSource src leftover
                        -- A DATA frame may be empty (RFC 9114, section
                        -- 7.2.1), and "" is how the end of the body is told
                        -- to the reader.  Go on to the next frame instead.
                        if BS.null payload then loop IInit else chunk payload
                    | typ == H3FramePushPromise -> pushPromise ctx
                    | permittedInRequestStream typ -> do
                        pushbackSource src leftover
                        loop IInit
                    | otherwise -> do
                        abort ctx H3FrameUnexpected
                st' -> loop st'
