{-# LANGUAGE OverloadedStrings #-}

-- | Malformed messages (RFC 9114, section 4.1.2), and well-formed ones
-- which look a little like them.
module HTTP3.MalformedSpec where

import Control.Concurrent (ThreadId)
import Control.Exception qualified as E
import Control.Monad
import Data.ByteString qualified as B
import Data.IORef
import Data.Maybe (isJust)
import Network.HTTP.Semantics (toToken)
import Network.HTTP.Types
import Network.HTTP3.Client qualified as C
import Network.HTTP3.Internal (H3Frame (..), H3FrameType (..))
import Network.HTTP3.Server
import Network.QPACK
import Network.QUIC.Client qualified as QUIC
import System.Timeout (timeout)
import Test.Hspec

import HTTP3.Config
import HTTP3.Server

type Fields = [(B.ByteString, B.ByteString)]

-- | What the handler was given.
data Seen = Seen
    { seenAuthority :: Maybe C.Authority
    , seenScheme :: Maybe B.ByteString
    , seenPath :: Maybe B.ByteString
    , seenBody :: Int
    , seenToEnd :: Bool
    }
    deriving (Eq, Show)

spec :: Spec
spec = do
    beforeAll start $ afterAll (teardown . fst) $ do
        describe "H3 server given a malformed request" $
            forM_ badRequests $ \(name, fields) ->
                it ("refuses " ++ name) $ \(_, ref) -> do
                    r <- request ref [fields]
                    r `shouldSatisfy` refused
                    readIORef ref `shouldReturn` Nothing
        describe "H3 server given a well-formed request" $
            forM_ goodRequests $ \(name, fields) ->
                it ("takes " ++ name) $ \(_, ref) -> do
                    r <- request ref [fields]
                    r `shouldSatisfy` isOK
                    fmap seenToEnd <$> readIORef ref `shouldReturn` Just True
        describe "H3 server given malformed trailers" $
            forM_ badTrailers $ \(name, fields) ->
                it ("refuses " ++ name) $ \(_, ref) -> do
                    r <- request ref [base, fields]
                    r `shouldSatisfy` refused
                    fmap seenToEnd <$> readIORef ref `shouldReturn` Just False
        describe "H3 server given more than content-length" $
            it "does not hand it to the handler" $ \(_, ref) -> do
                let req =
                        C.requestBuilder methodPost "/" [("content-length", "5")] "0123456789"
                r <- exchange ref defaultHooks req
                r `shouldSatisfy` refused
                fmap (\s -> (seenBody s, seenToEnd s)) <$> readIORef ref
                    `shouldReturn` Just (0, False)
        describe "H3 client" $ do
            it "sends CONNECT with neither :scheme nor :path" $ \(_, ref) -> do
                r <- exchange ref defaultHooks $ C.requestNoBody methodConnect "" []
                r `shouldSatisfy` isOK
                readIORef ref
                    `shouldReturn` Just (Seen (Just "127.0.0.1") Nothing Nothing 0 True)
            it "sends the Host it is given as :authority" $ \(_, ref) -> do
                r <-
                    exchange ref defaultHooks $
                        C.requestNoBody methodGet "/" [("host", "a.example")]
                r `shouldSatisfy` isOK
                (>>= seenAuthority) <$> readIORef ref `shouldReturn` Just "a.example"
    describe "H3 client given a malformed response" $
        forM_ badResponses $ \(name, sections) ->
            it ("refuses " ++ name) $ do
                r <- respond sections
                r `shouldSatisfy` refused
    describe "H3 client given a well-formed response" $
        it "takes it" $ do
            r <-
                respond [[(":status", "200"), ("content-length", "0"), ("content-length", "0")]]
            r `shouldSatisfy` isOK
  where
    start :: IO (ThreadId, IORef (Maybe Seen))
    start = do
        ref <- newIORef Nothing
        tid <- setup (recording ref) 4096
        return (tid, ref)
    respond sections = do
        frames <- mapM section sections
        let modify conf = conf{confHooks = defaultHooks{onHeadersFrameCreated = const frames}}
        ref <- newIORef Nothing
        E.bracket (setupWith modify (recording ref) 4096) teardown $ \_ ->
            exchange ref defaultHooks $ C.requestNoBody methodGet "/" []

-- | Reads the body, whose end it may not see, and answers.
recording :: IORef (Maybe Seen) -> Server
recording ref req _aux sendResponse = do
    let seen n end =
            writeIORef ref $
                Just $
                    Seen (requestAuthority req) (requestScheme req) (requestPath req) n end
        loop n = do
            seen n False
            bs <- getRequestBodyChunk req
            if B.null bs then seen n True else loop $ n + B.length bs
    loop 0
    sendResponse (responseNoBody ok200 []) []

-- | A request made of these field sections, instead of the client's own.
request
    :: IORef (Maybe Seen)
    -> [Fields]
    -> IO (Maybe (Either E.SomeException (Maybe Status)))
request ref sections = do
    frames <- mapM section sections
    exchange ref defaultHooks{onHeadersFrameCreated = const frames} $
        C.requestNoBody methodGet "/" []

exchange
    :: IORef (Maybe Seen)
    -> Hooks
    -> C.Request
    -> IO (Maybe (Either E.SomeException (Maybe Status)))
exchange ref hooks req = do
    writeIORef ref Nothing
    timeout 3000000 $ QUIC.run testClientConfig $ \conn ->
        E.bracket allocSimpleConfig freeSimpleConfig $ \conf ->
            C.run conn testH3ClientConfig conf{confHooks = hooks} $ \sendRequest _aux ->
                E.try $ sendRequest req $ \rsp -> do
                    void $ C.getResponseBodyChunk rsp
                    return $ C.responseStatus rsp

-- | A HEADERS frame of these fields, without the dynamic table.
section :: Fields -> IO H3Frame
section fields = do
    (enc, _, _) <-
        newQEncoder defaultQEncoderConfig{ecMaxTableCapacity = 0} $ \_ -> return ()
    H3Frame H3FrameHeaders <$> enc 0 [(toToken k, v) | (k, v) <- fields]

-- | Refused with H3_MESSAGE_ERROR, by the server or by the client.
refused :: Maybe (Either E.SomeException a) -> Bool
refused (Just (Left se)) = isJust $ do
    e <- E.fromException se
    guard $ ourReset e == Just H3MessageError || peerReset e == Just H3MessageError
refused _ = False

isOK :: Maybe (Either e (Maybe Status)) -> Bool
isOK (Just (Right st)) = st == Just ok200
isOK _ = False

base :: Fields
base =
    [ (":method", "GET")
    , (":scheme", "https")
    , (":authority", "a.example")
    , (":path", "/")
    ]

-- | 'base' with a pseudo-header field changed.
with :: B.ByteString -> B.ByteString -> Fields
with name v = [(k, if k == name then v else v0) | (k, v0) <- base]

without :: B.ByteString -> Fields
without name = filter ((/= name) . fst) base

badRequests :: [(String, Fields)]
badRequests =
    [ (":status", base ++ [(":status", "200")])
    , ("no :method", without ":method")
    , ("no :scheme", without ":scheme")
    , ("no :path", without ":path")
    , ("neither :authority nor Host", without ":authority")
    , ("an empty :path", with ":path" "")
    , ("an empty :authority", with ":authority" "")
    , ("an empty Host", without ":authority" ++ [("host", "")])
    , ("CR and LF in :path", with ":path" "/ HTTP/1.1\r\nx: y")
    , ("a space in :method", with ":method" "GET /x")
    , ("a space in :authority", with ":authority" "a.example b")
    , ("Host other than :authority", base ++ [("host", "b.example")])
    , ("two different Hosts", without ":authority" ++ [("host", "a"), ("host", "b")])
    , ("CONNECT with :scheme and :path", with ":method" "CONNECT")
    , ("CONNECT without :authority", [(":method", "CONNECT")])
    , ("CR and LF in a value", base ++ [("x-a", "b\r\nx-b: c")])
    , ("NUL in a value", base ++ [("x-a", "b\0c")])
    , ("a space in a name", base ++ [("x a", "b")])
    , ("a colon in a name", base ++ [("x-a:b", "c")])
    , ("connection", base ++ [("connection", "close")])
    ,
        ( "two different content-lengths"
        , base ++ [("content-length", "5"), ("content-length", "0")]
        )
    ]

goodRequests :: [(String, Fields)]
goodRequests =
    [ ("the four pseudo-header fields", base)
    , ("Host and no :authority", without ":authority" ++ [("host", "a.example")])
    , ("Host the same as :authority", base ++ [("host", "a.example")])
    , ("CONNECT", [(":method", "CONNECT"), (":authority", "a.example:443")])
    ,
        ( "OPTIONS *"
        , [(k, if k == ":method" then "OPTIONS" else v) | (k, v) <- with ":path" "*"]
        )
    ,
        ( "the same content-length twice"
        , base ++ [("content-length", "0"), ("content-length", "0")]
        )
    , ("spaces and octets over 0x7f in a value", base ++ [("x-a", "b c\xe3\x81\x82")])
    ]

badTrailers :: [(String, Fields)]
badTrailers =
    [ (":path", [(":path", "/")])
    , (":status", [(":status", "200")])
    , ("CR and LF in a value", [("x-t", "b\r\nx-b: c")])
    ]

badResponses :: [(String, [Fields])]
badResponses =
    [ ("no :status", [[("server", "x")]])
    , (":status not a number", [[(":status", "abc")]])
    , (":status of four digits", [[(":status", "2000")]])
    , (":path", [[(":status", "200"), (":path", "/")]])
    , ("CR and LF in a value", [[(":status", "200"), ("x-a", "b\r\nx-b: c")]])
    ,
        ( "two different content-lengths"
        , [[(":status", "200"), ("content-length", "5"), ("content-length", "0")]]
        )
    ,
        ( "a malformed informational one"
        , [[(":status", "103"), ("x-a", "b\r\nx-b: c")], [(":status", "200")]]
        )
    , (":path in trailers", [[(":status", "200")], [(":path", "/")]])
    ]
