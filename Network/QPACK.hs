{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Thread-safe QPACK encoder/decoder.
module Network.QPACK (
    -- * Encoder
    QEncoderConfig,
    ecMaxTableCapacity,
    ecHeaderBlockBufferSize,
    ecInstructionBufferSize,
    ecUseHuffman,
    defaultQEncoderConfig,
    QEncoder,
    newQEncoder,
    TableOperation,
    setCapacity,
    setBlockedStreams,
    setHeaderSize,
    getHeaderSize,
    fieldSectionSize,

    -- ** Encoder for debugging
    QEncoderS,
    newQEncoderS,

    -- * Decoder
    QDecoderConfig,
    dcMaxTableCapacity,
    dcHuffmanBufferSize,
    dcBlockedStreams,
    dcBlockedSterams,
    dcMaxFieldSectionSize,
    defaultQDecoderConfig,
    QDecoder,
    newQDecoder,
    newQDecoderStoppable,
    newQDecoderStoppableBySection,
    FieldSectionTooLarge (..),
    FieldSectionTooLargeForPeer (..),

    -- ** Decoder for debugging
    QDecoderS,
    newQDecoderS,

    -- * Types
    EncodedEncoderInstruction,
    EncoderInstructionHandler,
    EncoderInstructionHandlerS,
    EncodedDecoderInstruction,
    DecoderInstructionHandler,
    InstructionHandler,
    Size,

    -- * Re-exports
    TokenHeaderTable,
    TokenHeaderList,
    ValueTable,
    Header,
    getFieldValue,
    toTokenHeaderTable,
    original,
    foldedCase,
    mk,
) where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Data.CaseInsensitive hiding (map)
import qualified Data.CaseInsensitive as CI
import Data.IORef
import Network.ByteOrder
import Network.HPACK.Internal (
    GCBuffer,
    Size,
    entryToken,
    toEntryToken,
    toTokenHeaderTable,
 )
import Network.HTTP.Types
import Network.QUIC.Internal (StreamId)

import Imports
import Network.QPACK.Error
import Network.QPACK.HeaderBlock
import Network.QPACK.Instruction
import Network.QPACK.Table
import Network.QPACK.Types

----------------------------------------------------------------

-- | QPACK encoder.
type QEncoder = StreamId -> TokenHeaderList -> IO EncodedFieldSection

-- | QPACK simple encoder.
type QEncoderS = StreamId -> [Header] -> IO EncodedFieldSection

-- | QPACK decoder.
type QDecoder = StreamId -> EncodedFieldSection -> IO TokenHeaderTable

-- | QPACK simple decoder.
type QDecoderS = StreamId -> EncodedFieldSection -> IO (Maybe [Header])

-- | Encoder instruction handler.
type EncoderInstructionHandler = (Int -> IO EncodedEncoderInstruction) -> IO ()

-- | Simple encoder instruction handler.
--   Leftover is returned.
type EncoderInstructionHandlerS =
    EncodedEncoderInstruction -> IO EncodedEncoderInstruction

-- | Encoded decoder instruction.
type EncodedDecoderInstruction = ByteString

-- | Decoder instruction handler.
type DecoderInstructionHandler = (Int -> IO EncodedDecoderInstruction) -> IO ()

-- | A type to integrating handlers.
type InstructionHandler = (Int -> IO ByteString) -> IO ()

data TableOperation = TableOperation
    { setCapacity :: Int -> IO ()
    , setBlockedStreams :: Int -> IO ()
    , setHeaderSize :: Int -> IO ()
    , getHeaderSize :: IO Int
    -- ^ The peer's SETTINGS_MAX_FIELD_SECTION_SIZE, or 'maxBound' until it
    -- is known
    }

-- | The size of a field section as SETTINGS_MAX_FIELD_SECTION_SIZE counts
--   it: the lengths of each name and value plus 32 for every field (RFC
--   9114, section 4.2.2).
fieldSectionSize :: TokenHeaderList -> Int
fieldSectionSize = foldl' (\n (t, v) -> n + keyLength t + BS.length v + 32) 0
  where
    keyLength = BS.length . CI.original . tokenKey

----------------------------------------------------------------

-- | Configuration for QPACK encoder.
data QEncoderConfig = QEncoderConfig
    { ecMaxTableCapacity :: Size
    , ecHeaderBlockBufferSize :: Size
    , ecInstructionBufferSize :: Size
    , ecUseHuffman :: Bool
    }
    deriving (Show)

-- | Default configuration for QPACK encoder.
--
-- >>> defaultQEncoderConfig
-- QEncoderConfig {ecMaxTableCapacity = 4096, ecHeaderBlockBufferSize = 4096, ecInstructionBufferSize = 4096, ecUseHuffman = True}
defaultQEncoderConfig :: QEncoderConfig
defaultQEncoderConfig =
    QEncoderConfig
        { ecMaxTableCapacity = 4096
        , ecHeaderBlockBufferSize = 4096
        , ecInstructionBufferSize = 4096
        , ecUseHuffman = True
        }

-- | Creating a new QPACK encoder.
--
--   The function sending encoder instructions is called with asynchronous
--   exceptions masked.  It should queue them rather than wait for the peer:
--   a thread can be stopped only where it waits.
newQEncoder
    :: QEncoderConfig
    -> (EncodedEncoderInstruction -> IO ())
    -> IO (QEncoder, DecoderInstructionHandler, TableOperation)
newQEncoder QEncoderConfig{..} sendEI = do
    let bufsiz1 = ecHeaderBlockBufferSize
        bufsiz2 = ecInstructionBufferSize
    gcbuf1 <- mallocPlainForeignPtrBytes bufsiz1
    gcbuf2 <- mallocPlainForeignPtrBytes bufsiz2
    -- The instructions are queued under the lock, in the order of the
    -- insertions, and sent after it is released.  Sending under it used to
    -- stop every encoding and acknowledgement while the encoder stream
    -- waited for flow control.
    pending <- newIORef []
    sendLock <- newMVar ()
    -- Masked, the instructions taken are handed over whole.
    let enqueue bs = atomicModifyIORef' pending $ \bss -> (bs : bss, ())
        flush = do
            none <- null <$> readIORef pending
            unless none $ E.mask_ $ withMVar sendLock $ \_ -> do
                bss <- atomicModifyIORef' pending $ \bss -> ([], reverse bss)
                unless (null bss) $ sendEI $ BS.concat bss
    dyntbl <- newDynamicTableForEncoding enqueue
    lock <- newMVar ()
    -- Masked: a thread killed between an insertion and its section would
    -- leave the table and the blocked streams counted wrongly for good.
    let enc sid ts =
            E.mask_ $
                qpackEncoder
                    gcbuf1
                    bufsiz1
                    gcbuf2
                    bufsiz2
                    ecUseHuffman
                    dyntbl
                    lock
                    sid
                    ts
                    <* flush
        handler = decoderInstructionHandler dyntbl lock
        ctl =
            TableOperation
                { setCapacity = \n -> E.mask_ $ (<* flush) $ withMVar lock $ \_ -> do
                    -- "n" is decoder-proposed size via settings.
                    -- It, not the capacity chosen below, determines
                    -- MaxEntries.
                    setMaxEntries dyntbl n
                    let tableSize = min ecMaxTableCapacity n
                    current <- getMaxTableCapacity dyntbl
                    -- The capacity starts at zero (RFC 9204, section 3.2.3),
                    -- so an encoder that will not use the table has nothing
                    -- to tell the decoder.
                    when (tableSize /= current) $ do
                        setTableCapacity dyntbl tableSize
                        ins <- encodeEncoderInstructions [SetDynamicTableCapacity tableSize] False
                        sendIns dyntbl ins
                , setBlockedStreams = setMaxBlockedStreams dyntbl
                , setHeaderSize = setMaxHeaderSize dyntbl
                , getHeaderSize = getMaxHeaderSize dyntbl
                }
    return (enc, handler, ctl)

-- | The most a field can take in either buffer, as a field line or as an
-- insertion on the encoder stream.
--
-- Huffman coding is tried in place before it is known to be the shorter, and
-- a code is at most 30 bits: under four octets per octet.  To that come the
-- first octet and the integers -- an index and two lengths, a few octets
-- each.  The raw length plus 8 was taken for this, and a field of octets
-- above 0x7f, three to four times longer in Huffman, overran the shared
-- buffers part-way through a chunk: after an earlier field had gone into the
-- dynamic table, and before its insertion was sent, so that the table was
-- out of step with the peer's from there on.
tokenHeaderSize :: TokenHeader -> Int
tokenHeaderSize (t, v) = 4 * (BS.length (CI.original (tokenKey t)) + BS.length v) + 32

-- | Taking as many fields as fit in @lim@, but always at least one.
--
-- A field that does not fit on its own makes a chunk by itself, which
-- 'encodeChunk' gives buffers of its own.  It used to be refused with
-- 'BufferOverrun' -- so a value of 4K or so could not be sent at all -- and
-- one that came to exactly @lim@ produced an empty chunk and left the rest
-- as it was, so 'splitThrough' went round forever.
split :: Int -> TokenHeaderList -> (TokenHeaderList, TokenHeaderList)
split lim ts = split' 0 ts
  where
    split' _ [] = ([], [])
    split' s xxs@(x : xs)
        | s /= 0 && s' > lim = ([], xxs)
        | otherwise =
            let (ys, zs) = split' s' xs
             in (x : ys, zs)
      where
        s' = s + tokenHeaderSize x

splitThrough :: Int -> TokenHeaderList -> [TokenHeaderList]
splitThrough lim ts0 = loop ts0 id
  where
    loop [] builder = builder []
    loop ts builder = loop ts2 (builder . (ts1 :))
      where
        (ts1, ts2) = split lim ts

-- | Encoding a chunk from 'splitThrough', in the shared buffers when it fits.
--
-- One that does not is a single large field, and gets buffers of its own, of
-- the size 'tokenHeaderSize' allows for it.
encodeChunk
    :: Buffer
    -> BufferSize
    -> Buffer
    -> BufferSize
    -> Bool
    -> DynamicTable
    -> TokenHeaderList
    -> IO (ByteString, [AbsoluteIndex])
encodeChunk buf1 bufsiz1 buf2 bufsiz2 huff dyntbl ts
    | siz <= min bufsiz1 bufsiz2 =
        qpackEncodeHeader buf1 bufsiz1 buf2 bufsiz2 huff dyntbl ts
    | otherwise = do
        let bufsiz = siz
        gcbuf1 <- mallocPlainForeignPtrBytes bufsiz
        gcbuf2 <- mallocPlainForeignPtrBytes bufsiz
        withForeignPtr gcbuf1 $ \b1 ->
            withForeignPtr gcbuf2 $ \b2 ->
                qpackEncodeHeader b1 bufsiz b2 bufsiz huff dyntbl ts
  where
    siz = sum $ map tokenHeaderSize ts

qpackEncoder
    :: GCBuffer
    -> Int
    -> GCBuffer
    -> Int
    -> Bool
    -> DynamicTable
    -> MVar ()
    -> QEncoder
qpackEncoder gcbuf1 bufsiz1 gcbuf2 bufsiz2 huff dyntbl lock sid ts = do
    -- Before anything is inserted or counted.
    lim <- getMaxHeaderSize dyntbl
    let siz0 = fieldSectionSize ts
    when (siz0 > lim) $ E.throwIO $ FieldSectionTooLargeForPeer siz0 lim
    withMVar lock $ \_ ->
        withForeignPtr gcbuf1 $ \buf1 ->
            withForeignPtr gcbuf2 $ \buf2 -> do
                siz <- getTableCapacity dyntbl
                qpackDebug dyntbl $
                    putStrLn $
                        "---- Stream " ++ show sid ++ " " ++ "tblsiz: " ++ show siz
                setBasePointToInsertionPoint dyntbl
                clearRequiredInsertCount dyntbl
                let tss = splitThrough (min bufsiz1 bufsiz2) ts
                his <- mapM (encodeChunk buf1 bufsiz1 buf2 bufsiz2 huff dyntbl) tss
                let (hbs, daiss) = unzip his
                prefix <- qpackEncodePrefix buf1 bufsiz1 dyntbl
                let section = BS.concat (prefix : hbs)
                reqInsCnt <- getRequiredInsertCount dyntbl
                -- To count only blocked sections,
                -- dont' register this section if reqInsCnt == 0.
                when (reqInsCnt /= 0) $ do
                    -- Counted against the decoder's
                    -- SETTINGS_QPACK_BLOCKED_STREAMS, which
                    -- 'checkBlockedStreams' consults while encoding.
                    blocked <- wouldSectionBeBlocked dyntbl reqInsCnt
                    when blocked $ insertBlockedStreamE dyntbl sid
                    insertSection dyntbl sid $
                        Section reqInsCnt $
                            concat daiss
                return section

qpackEncoderS
    :: GCBuffer
    -> Int
    -> GCBuffer
    -> Int
    -> Bool
    -> DynamicTable
    -> MVar ()
    -> QEncoderS
qpackEncoderS gcbuf1 bufsiz1 gcbuf2 bufsiz2 huff dyntbl lock sid hs =
    withMVar lock $ \_ ->
        withForeignPtr gcbuf1 $ \buf1 ->
            withForeignPtr gcbuf2 $ \buf2 -> do
                siz <- getTableCapacity dyntbl
                qpackDebug dyntbl $
                    putStrLn $
                        "---- Stream " ++ show sid ++ " " ++ "tblsiz: " ++ show siz
                setBasePointToInsertionPoint dyntbl
                clearRequiredInsertCount dyntbl
                let tss = splitThrough (min bufsiz1 bufsiz2) ts
                his <- mapM (encodeChunk buf1 bufsiz1 buf2 bufsiz2 huff dyntbl) tss
                let (hbs, daiss) = unzip his
                prefix <- qpackEncodePrefix buf1 bufsiz1 dyntbl
                let section = BS.concat (prefix : hbs)
                reqInsCnt <- getRequiredInsertCount dyntbl
                -- To count only blocked sections,
                -- dont' register this section if reqInsCnt == 0.
                immAck <- getImmediateAck dyntbl
                when (reqInsCnt /= 0) $ do
                    blocked <- wouldSectionBeBlocked dyntbl reqInsCnt
                    when blocked $ insertBlockedStreamE dyntbl sid
                    let dais = concat daiss
                    insertSection dyntbl sid $ Section reqInsCnt dais
                    when immAck $ do
                        -- The same logic of SectionAcknowledgement.
                        updateKnownReceivedCount dyntbl reqInsCnt
                        mapM_ (decreaseReference dyntbl) dais
                        _ <- getAndDelSection dyntbl sid
                        deleteBlockedStreamE dyntbl sid
                -- Need to emulate InsertCountIncrement since
                -- SectionAcknowledgement is not returned if
                -- RequiredInsertCount is 0.
                when immAck $ setInsertionPointToKnownReceivedCount dyntbl
                return section
  where
    mk' (k, v) = (t, v)
      where
        t = toToken $ foldedCase k
    ts = map mk' hs

qpackEncodeHeader
    :: Buffer
    -> BufferSize
    -> Buffer
    -> BufferSize
    -> Bool
    -> DynamicTable
    -> TokenHeaderList
    -> IO (ByteString, [AbsoluteIndex])
qpackEncodeHeader buf1 bufsiz1 buf2 bufsiz2 huff dyntbl ts = do
    wbuf1 <- newWriteBuffer buf1 bufsiz1
    wbuf2 <- newWriteBuffer buf2 bufsiz2
    dais <- encodeTokenHeader wbuf1 wbuf2 huff dyntbl ts
    hb <- toByteString wbuf1
    ins <- toByteString wbuf2
    when (ins /= "") $ sendIns dyntbl ins
    return (hb, dais)

qpackEncodePrefix :: Buffer -> BufferSize -> DynamicTable -> IO ByteString
qpackEncodePrefix buf1 bufsiz1 dyntbl = do
    wbuf1 <- newWriteBuffer buf1 bufsiz1
    encodePrefix wbuf1 dyntbl
    toByteString wbuf1

-- Note: dyntbl for encoder
--
-- The lock is the encoder's.  Acknowledgements change the same reference
-- counts, sections and blocked streams that encoding reads and writes, with
-- plain reads and writes rather than atomic ones; run beside an encoding in
-- progress, an update could be lost and an entry either kept forever or
-- evicted while a field section still referred to it.
decoderInstructionHandler
    :: DynamicTable -> MVar () -> DecoderInstructionHandler
decoderInstructionHandler dyntbl lock recv = loop ""
  where
    -- Returns when the stream ends, with an instruction cut short or not.
    -- Going on with what was left over used to spin: the same incomplete
    -- instruction, decoded again after every empty read.
    loop bs0 = do
        bs1 <- recv 1024
        let bs
                | bs0 == "" = bs1
                | otherwise = bs0 <> bs1
        when (bs1 /= "") $ do
            (ins, leftover) <- decodeDecoderInstructions bs
            qpackDebug dyntbl $ mapM_ print ins
            withMVar lock $ \_ -> mapM_ handle ins
            loop leftover
    handle (SectionAcknowledgement sid) = do
        msec <- getAndDelSection dyntbl sid
        case msec of
            Nothing -> E.throwIO DecoderInstructionError
            Just (Section reqInsCnt ais) -> do
                updateKnownReceivedCount dyntbl reqInsCnt
                mapM_ (decreaseReference dyntbl) ais
                -- Not simply deleted: a later section on the same stream
                -- may still be blocked.
                unblockStreamsE dyntbl
    -- The decoder will not process the rest of the stream (RFC 9204, section
    -- 4.4.2), so its outstanding field sections will never be acknowledged.
    -- Their references are released as an acknowledgement would release
    -- them, but the Known Received Count stays where it is: nothing about
    -- which insertions arrived is learnt from this.  Ignoring it used to keep
    -- the entries those sections referred to from ever being evicted, and the
    -- stream counted as blocked for good.
    handle (StreamCancellation sid) = do
        secs <- getAndDelSections dyntbl sid
        forM_ secs $ \(Section _ ais) -> mapM_ (decreaseReference dyntbl) ais
        unblockStreamsE dyntbl
    handle (InsertCountIncrement n)
        | n == 0 = E.throwIO DecoderInstructionError
        | otherwise = do
            incrementKnownReceivedCount dyntbl n
            unblockStreamsE dyntbl

----------------------------------------------------------------

newQEncoderS
    :: QEncoderConfig -- capacity
    -> (EncodedEncoderInstruction -> IO ())
    -> Int -- blocked stream
    -> Bool -- immediate Acks
    -> Bool -- debug
    -> IO QEncoderS
newQEncoderS QEncoderConfig{..} saveEI blocked immediateAck debug = do
    let bufsiz1 = ecHeaderBlockBufferSize
        bufsiz2 = ecInstructionBufferSize
    gcbuf1 <- mallocPlainForeignPtrBytes bufsiz1
    gcbuf2 <- mallocPlainForeignPtrBytes bufsiz2
    dyntbl <- newDynamicTableForEncoding saveEI
    setMaxEntries dyntbl ecMaxTableCapacity
    setTableCapacity dyntbl ecMaxTableCapacity
    setMaxBlockedStreams dyntbl blocked
    setImmediateAck dyntbl immediateAck
    setDebugQPACK dyntbl debug
    lock <- newMVar ()
    let enc =
            qpackEncoderS
                gcbuf1
                bufsiz1
                gcbuf2
                bufsiz2
                ecUseHuffman
                dyntbl
                lock
    return enc

----------------------------------------------------------------

-- | Configuration for QPACK decoder.
data QDecoderConfig = QDecoderConfig
    { dcMaxTableCapacity :: Size
    , dcHuffmanBufferSize :: Size -- for encoder insteruction handler
    , dcBlockedStreams :: Int
    -- ^ How many streams may be blocked at once (SETTINGS_QPACK_BLOCKED_STREAMS).
    --
    -- @since 0.2.0
    , dcMaxFieldSectionSize :: Int
    }
    deriving (Show)

-- | The old, misspelled name of 'dcBlockedStreams', kept as a getter.  It
--   cannot be used to set the field.
dcBlockedSterams :: QDecoderConfig -> Int
dcBlockedSterams = dcBlockedStreams
{-# DEPRECATED dcBlockedSterams "Use dcBlockedStreams" #-}

-- | Default configuration for QPACK decoder.
--
-- >>> defaultQDecoderConfig
-- QDecoderConfig {dcMaxTableCapacity = 4096, dcHuffmanBufferSize = 2048, dcBlockedStreams = 100, dcMaxFieldSectionSize = 32768}
defaultQDecoderConfig :: QDecoderConfig
defaultQDecoderConfig =
    QDecoderConfig
        { dcMaxTableCapacity = 4096
        , dcHuffmanBufferSize = 2048 -- no global locking
        , dcBlockedStreams = 100
        , dcMaxFieldSectionSize = 32768
        }

-- | Creating a new QPACK decoder.  A section blocked on the encoder stream
--   waits for as long as it takes: see 'newQDecoderStoppable'.
newQDecoder
    :: QDecoderConfig
    -> (EncodedDecoderInstruction -> IO ())
    -> IO (QDecoder, EncoderInstructionHandler)
newQDecoder conf sendDI = newQDecoderStoppable conf sendDI retry

-- | Creating a new QPACK decoder whose blocked sections give up when the
--   'STM' action throws: once the connection has ended, say, the entries
--   they wait for will never arrive.  Whatever the action returns is
--   ignored, and only an exception ends the wait.
--
--   @since 0.2.0
newQDecoderStoppable
    :: QDecoderConfig
    -> (EncodedDecoderInstruction -> IO ())
    -> STM ()
    -> IO (QDecoder, EncoderInstructionHandler)
newQDecoderStoppable conf sendDI giveUp = do
    (dec, handler) <- newQDecoderStoppableBySection conf sendDI giveUp
    return (dec retry, handler)

-- | 'newQDecoderStoppable' whose decoder also takes an 'STM' action of its own
--   for each section, such as the give-up of the request it belongs to.
--   Like the other, it ends the wait by throwing.
--
--   @since 0.2.0
newQDecoderStoppableBySection
    :: QDecoderConfig
    -> (EncodedDecoderInstruction -> IO ())
    -> STM ()
    -> IO (STM () -> QDecoder, EncoderInstructionHandler)
newQDecoderStoppableBySection QDecoderConfig{..} sendDI giveUp = do
    dyntbl <-
        newDynamicTableForDecoding dcHuffmanBufferSize sendDI
    setMaxEntries dyntbl dcMaxTableCapacity
    setMaxBlockedStreams dyntbl dcBlockedStreams
    -- What we announce as SETTINGS_MAX_FIELD_SECTION_SIZE.
    setMaxHeaderSize dyntbl dcMaxFieldSectionSize
    let dec giveUp' = qpackDecoder dyntbl $ giveUp `orElse` giveUp'
        handler = encoderInstructionHandler dcMaxTableCapacity dyntbl
    return (dec, handler)

-- | Creating a new simple QPACK decoder.
newQDecoderS
    :: QDecoderConfig
    -> (EncodedDecoderInstruction -> IO ())
    -> Bool
    -> IO (QDecoderS, EncoderInstructionHandlerS)
newQDecoderS QDecoderConfig{..} sendDI debug = do
    dyntbl <-
        newDynamicTableForDecoding dcHuffmanBufferSize sendDI
    setMaxEntries dyntbl dcMaxTableCapacity
    setMaxBlockedStreams dyntbl dcBlockedStreams
    -- What we announce as SETTINGS_MAX_FIELD_SECTION_SIZE.
    setMaxHeaderSize dyntbl dcMaxFieldSectionSize
    setDebugQPACK dyntbl debug
    let dec = qpackDecoderS dyntbl
        handler = encoderInstructionHandlerS dcMaxTableCapacity dyntbl
    return (dec, handler)

qpackDecoder
    :: DynamicTable
    -> STM ()
    -> StreamId
    -> EncodedFieldSection
    -> IO TokenHeaderTable
qpackDecoder dyntbl giveUp sid bs = do
    (tbl, ric) <- withReadBuffer bs $ \rbuf -> decodeTokenHeader dyntbl giveUp rbuf
    acknowledgeSection dyntbl sid ric
    return tbl

qpackDecoderS
    :: DynamicTable -> StreamId -> EncodedFieldSection -> IO (Maybe [Header])
qpackDecoderS dyntbl sid bs = do
    qpackDebug dyntbl $ putStrLn $ "---- Stream " ++ show sid
    mhs <- withReadBuffer bs $ \rbuf -> decodeTokenHeaderS dyntbl rbuf
    case mhs of
        Nothing -> return Nothing
        Just (hs, ric) -> do
            acknowledgeSection dyntbl sid ric
            return $ Just hs

-- | A Section Acknowledgement, for a section with a Required Insert Count
-- other than 0 (RFC 9204, section 4.4.1).  It tells the encoder that the
-- insertions up to that count have arrived.
acknowledgeSection :: DynamicTable -> StreamId -> RequiredInsertCount -> IO ()
acknowledgeSection _ _ 0 = return ()
acknowledgeSection dyntbl sid (RequiredInsertCount ric) =
    updateReported dyntbl $ \reported -> do
        encodeDecoderInstructions [SectionAcknowledgement sid] >>= sendIns dyntbl
        return $ max reported ric

-- | An Insert Count Increment for the insertions the encoder has not been
-- told of, by this or by a Section Acknowledgement (RFC 9204, section 4.4.3).
reportInsertions :: DynamicTable -> IO ()
reportInsertions dyntbl = updateReported dyntbl $ \reported -> do
    InsertionPoint ip <- getInsertionPoint dyntbl
    when (ip > reported) $
        encodeDecoderInstructions [InsertCountIncrement (ip - reported)]
            >>= sendIns dyntbl
    return $ max reported ip

-- Note: dyntbl for decoder
encoderInstructionHandler :: Int -> DynamicTable -> EncoderInstructionHandler
encoderInstructionHandler decCapLim dyntbl recv = loop ""
  where
    -- Returns when the stream ends; see 'decoderInstructionHandler'.
    loop bs0 = do
        bs1 <- recv 1024
        let bs
                | bs0 == "" = bs1
                | otherwise = bs0 <> bs1
        when (bs1 /= "") $ case encoderInstructionLength bs of
            Just len
                | len > maxInstructionLength -> E.throwIO EncoderInstructionError
                -- Not all there yet: wait for the rest before decoding.
                | len > BS.length bs -> loop bs
            _ -> do
                leftover <- encoderInstructionHandlerS decCapLim dyntbl bs
                loop leftover
    -- An instruction inserts an entry, which may not be larger than the
    -- capacity, and the capacity not larger than we said (RFC 9204, sections
    -- 4.3.1 to 4.3.3).  Its strings come to no more than four octets each
    -- coded in Huffman, a code being at most 30 bits; 32 more allows for the
    -- integers.  A longer one cannot be valid.
    --
    -- An instruction that had not all arrived used to be decoded from its
    -- beginning again with each piece of it that did, and kept for as long as
    -- the peer went on: one of a megabyte, never finished, cost seconds of CPU
    -- and gigabytes of allocation.  Now it is decoded once it is all there,
    -- and refused as soon as its length says it cannot be valid.
    maxInstructionLength = 4 * decCapLim + 32

-- Note: dyntbl for decoder
encoderInstructionHandlerS :: Int -> DynamicTable -> EncoderInstructionHandlerS
encoderInstructionHandlerS _ _dyntbl "" = return ""
encoderInstructionHandlerS decCapLim dyntbl bs = do
    (ins, leftover) <- decodeEncoderInstructions hufdec bs
    mapM_ handle ins
    reportInsertions dyntbl
    return leftover
  where
    hufdec = getHuffmanDecoder dyntbl -- only for encoder instruction handler
    handle ins@(SetDynamicTableCapacity n)
        | n > decCapLim = E.throwIO EncoderInstructionError
        | otherwise = do
            setDecoderTableCapacity dyntbl n
            qpackDebug dyntbl $ print ins
            return ()
    handle ins@(InsertWithNameReference ii val) = do
        ready <- isTableReady dyntbl
        unless ready $ E.throwIO EncoderInstructionError
        dai <- atomically $ do
            idx <- case ii of
                Left ai -> return $ SIndex ai
                Right ri -> do
                    ip <- getInsertionPointSTM dyntbl
                    return $ DIndex $ fromInsRelativeIndex ri ip
            ent0 <- toIndexedEntry dyntbl idx
            let ent = toEntryToken (entryToken ent0) val
            _ <- insertEntryToDecoder ent dyntbl
            return idx
        qpackDebug dyntbl $ putStrLn $ show ins ++ ": " ++ show dai
        return ()
    handle ins@(InsertWithLiteralName t val) = do
        ready <- isTableReady dyntbl
        unless ready $ E.throwIO EncoderInstructionError
        dai <- atomically $ do
            let ent = toEntryToken t val
            insertEntryToDecoder ent dyntbl
        qpackDebug dyntbl $ putStrLn $ show ins ++ ": " ++ show dai
        return ()
    handle ins@(Duplicate ri) = do
        ready <- isTableReady dyntbl
        unless ready $ E.throwIO EncoderInstructionError
        (dai, dai') <- atomically $ do
            ip <- getInsertionPointSTM dyntbl
            let ai = fromInsRelativeIndex ri ip
                idx = DIndex ai
            ent <- toIndexedEntry dyntbl idx
            ai' <- insertEntryToDecoder ent dyntbl
            return (ai, ai')
        qpackDebug dyntbl $
            putStrLn $
                show ins ++ ": " ++ show dai ++ " -> " ++ show dai'
        return ()
