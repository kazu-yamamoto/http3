{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Concurrent
import Control.Concurrent.STM hiding (retry)
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as E
import Control.Monad
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.Maybe (isJust)
import Data.UnixTime
import Foreign.C.Types
import Network.HTTP3.Client qualified as H3
import Network.QMux.TLS qualified as QMux
import Network.QMux.TLS.Client qualified as QC
import Network.TLS.QUIC
import System.Console.GetOpt
import System.Environment
import System.Exit
import System.IO (hPutStrLn, stderr)
import Text.Printf

import ClientX
import Common
import Network.QUIC
import Network.QUIC.Client
import Network.QUIC.Internal hiding (RTT0)
import Signal

data Options = Options
    { optDebugLog :: Bool
    , optShow :: Bool
    , optQLogDir :: Maybe FilePath
    , optKeyLogFile :: Maybe FilePath
    , optGroups :: Maybe String
    , optValidate :: Bool
    , optHQ :: Bool
    , optVerNego :: Bool
    , optResumption :: Bool
    , opt0RTT :: Bool
    , optRetry :: Bool
    , optQuantum :: Bool
    , optInteractive :: Bool
    , optMigration :: Maybe ConnectionControl
    , optPacketSize :: Maybe Int
    , optNumOfReqs :: Int
    , optTimeout :: Int
    , optQMux :: Bool
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optDebugLog = False
        , optShow = False
        , optQLogDir = Nothing
        , optKeyLogFile = Nothing
        , optGroups = Nothing
        , optHQ = False
        , optValidate = False
        , optVerNego = False
        , optResumption = False
        , opt0RTT = False
        , optRetry = False
        , optQuantum = False
        , optInteractive = False
        , optMigration = Nothing
        , optPacketSize = Nothing
        , optNumOfReqs = 1
        , optTimeout = 30
        , optQMux = False
        }

usage :: String
usage = "Usage: h3-client [OPTION] addr port [path]"

options :: [OptDescr (Opt Options)]
options =
    [ Option
        ['d']
        ["debug"]
        (NoArg (\o -> Right o{optDebugLog = True}))
        "print debug info"
    , Option
        ['v']
        ["show-content"]
        (NoArg (\o -> Right o{optShow = True}))
        "print downloaded content"
    , Option
        ['q']
        ["qlog-dir"]
        (ReqArg (\dir o -> Right o{optQLogDir = Just dir}) "<dir>")
        "directory to store qlog"
    , Option
        ['l']
        ["key-log-file"]
        (ReqArg (\file o -> Right o{optKeyLogFile = Just file}) "<file>")
        "a file to store negotiated secrets"
    , Option
        ['g']
        ["groups"]
        (ReqArg (\gs o -> Right o{optGroups = Just gs}) "<groups>")
        "groups for key exchange"
    , Option
        ['e']
        ["validate"]
        (NoArg (\o -> Right o{optValidate = True}))
        "validate server's certificate"
    , Option
        ['9']
        ["hq"]
        (NoArg (\o -> Right o{optHQ = True}))
        "prefer hq (HTTP/0.9)"
    , Option
        ['s']
        ["packet-size"]
        (ReqArg (positiveArg "packet size" $ \n o -> o{optPacketSize = Just n}) "<size>")
        "specify QUIC packet size (UDP payload size)"
    , Option
        ['i']
        ["interactive"]
        (NoArg (\o -> Right o{optInteractive = True}))
        "enter interactive mode"
    , Option
        ['V']
        ["vernego"]
        (NoArg (\o -> Right o{optVerNego = True}))
        "try version negotiation"
    , Option
        ['R']
        ["resumption"]
        (NoArg (\o -> Right o{optResumption = True}))
        "try session resumption"
    , Option
        ['Z']
        ["0rtt"]
        (NoArg (\o -> Right o{opt0RTT = True}))
        "try sending early data"
    , Option
        ['S']
        ["stateless-retry"]
        (NoArg (\o -> Right o{optRetry = True}))
        "check stateless retry"
    , Option
        ['Q']
        ["quantum"]
        (NoArg (\o -> Right o{optQuantum = True}))
        "try sending large Initials"
    , Option
        ['M']
        ["change-server-cid"]
        (NoArg (\o -> Right o{optMigration = Just ChangeServerCID}))
        "use a new server CID"
    , Option
        ['N']
        ["change-client-cid"]
        (NoArg (\o -> Right o{optMigration = Just ChangeClientCID}))
        "use a new client CID"
    , Option
        ['B']
        ["nat-rebinding"]
        (NoArg (\o -> Right o{optMigration = Just NATRebinding}))
        "use a new client port"
    , Option
        ['A']
        ["address-mobility"]
        (NoArg (\o -> Right o{optMigration = Just ActiveMigration}))
        "use a new client address and a new server CID"
    , Option
        ['n']
        ["number-of-requests"]
        (ReqArg (positiveArg "number of requests" $ \n o -> o{optNumOfReqs = n}) "<n>")
        "specify the number of requests"
    , Option
        ['T']
        ["timeout"]
        (ReqArg (numArg "timeout" $ \n o -> o{optTimeout = n}) "<sec>")
        "give up a connection after this (0: never, default: 30; not with -i)"
    , Option
        ['x']
        ["qmux"]
        (NoArg (\o -> Right o{optQMux = True}))
        "use QMux on TLS over TCP instead of QUIC"
    ]

-- | The QUIC-only options given, which -x refuses.
quicOnly :: Options -> [String]
quicOnly Options{..} =
    [flag | (flag, True) <- given]
        ++ maybe [] (\m -> [migrationFlag m]) optMigration
  where
    given =
        [ ("-i", optInteractive)
        , ("-s", isJust optPacketSize)
        , ("-Q", optQuantum)
        , ("-V", optVerNego)
        , ("-S", optRetry)
        , ("-q", isJust optQLogDir)
        ]
    migrationFlag ChangeServerCID = "-M"
    migrationFlag ChangeClientCID = "-N"
    migrationFlag NATRebinding = "-B"
    migrationFlag ActiveMigration = "-A"

showUsageAndExit :: String -> IO a
showUsageAndExit = exitUsage usage options

clientOpts :: [String] -> IO (Options, [String])
clientOpts = parseOpts usage options defaultOptions

main :: IO ()
main = reportingErrors h3Errors $ do
    args <- getArgs
    (opts@Options{..}, ips) <- clientOpts args
    -- QUIC's own options have no meaning over QMux (util spec rule 11).
    when optQMux $ case quicOnly opts of
        flag : _ -> showUsageAndExit $ "-x cannot be used with " ++ flag ++ "\n"
        [] -> return ()
    (host, port, paths) <- case ips of
        [] -> showUsageAndExit ""
        _ : [] -> showUsageAndExit ""
        h : p : [] -> return (h, p, ["/"])
        h : p : ps -> return (h, p, C8.pack <$> ps)
    -- Filled by each connection's closer, never blocking it: with -R or
    -- -Z a second connection closes before the first fill is taken.
    closed <- newEmptyTMVarIO
    keylog <- getLogger optKeyLogFile
    let ccalpn ver =
            let (h3X, hqX) = makeProtos ver
                protos
                    | optHQ = [hqX, h3X]
                    | otherwise = [h3X, hqX]
             in return $ Just protos
        gvers vers
            | optVerNego = GreasingVersion : vers
            | otherwise = vers
        setTPQuantum params
            | optQuantum =
                let bs = BS.replicate 1200 0
                 in params{grease = Just bs}
            | otherwise = params
        cc0 = defaultClientConfig
        cc =
            cc0
                { ccServerName = host
                , ccPortName = port
                , ccALPN = ccalpn
                , ccValidate = optValidate
                , ccPacketSize = optPacketSize
                , ccDebugLog = optDebugLog
                , ccVersions = gvers $ ccVersions cc0
                , ccParameters = setTPQuantum $ ccParameters cc0
                , ccKeyLog = keylog
                , ccGroups = getGroups (ccGroups cc0) optGroups
                , ccQLog = optQLogDir
                , ccHooks =
                    defaultHooks
                        { onCloseCompleted = atomically $ void $ tryPutTMVar closed ()
                        }
                }
        debug
            | optDebugLog = putStrLn
            | otherwise = \_ -> return ()
        showContent
            | optShow = C8.putStrLn
            | otherwise = \_ -> return ()
        misc =
            Misc
                { miscAuthority = host
                , miscDebug = debug
                , miscShow = showContent
                , miscCheckClose = do
                    expired <- registerDelay 1000000
                    atomically $
                        (True <$ takeTMVar closed)
                            `orElse` (False <$ (readTVar expired >>= check))
                , miscInteractive = optInteractive
                }
    interrupted <- newTVarIO False
    onInterrupt $ atomically $ writeTVar interrupted True
    if optQMux
        then runQMux (givingUp opts interrupted) opts host port misc paths
        else runClient (givingUp opts interrupted) cc opts misc paths

-- | HTTP/3 or HQ over QMux: TLS over TCP, with ALPN 'qmuxProtos'.  With
--   -R or -Z, a second connection resumes the first.
runQMux
    :: IO (STM GivenUp) -> Options -> String -> String -> Misc -> [H3.Path] -> IO ()
runQMux giveUp Options{..} host port misc paths = do
    (_, ri) <- connect cc0
    if
        | optResumption ->
            again "(R) TLS resumption" (QC.isResumptionPossible ri) PreSharedKey $
                cc0{QC.ccResumption = ri}
        | opt0RTT ->
            again "(Z) 0-RTT" (QC.is0RTTPossible ri) RTT0 $
                cc0{QC.ccResumption = ri, QC.ccUse0RTT = True}
        | otherwise -> return ()
  where
    (h3X, hqX) = qmuxProtos
    cc0 =
        QC.defaultClientConfig
            { QC.ccServerName = host
            , QC.ccPortName = port
            , QC.ccALPN = if optHQ then [hqX, h3X] else [h3X, hqX]
            , QC.ccValidate = optValidate
            }
    -- Until the session starts, the TCP connect and the TLS handshake are
    -- given up on here; then by the client, which closes the session.
    connect cc = do
        g <- giveUp
        started <- newTVarIO False
        done <- newEmptyTMVarIO
        tid <- forkIO $ do
            r <- E.try $ QC.run cc $ \conn -> do
                atomically $ writeTVar started True
                e <- clientQMux (QMux.alpn conn == hqX) optNumOfReqs misc paths conn g
                case e of
                    Left why -> return $ Left why
                    Right () ->
                        fmap Right $
                            (,) <$> QMux.getHandshakeMode conn <*> QC.getResumptionInfo conn
            atomically $ putTMVar done r
        let beforeSession = Left <$> ((readTVar started >>= check . not) >> g)
        w <- atomically $ (Right <$> takeTMVar done) `orElse` beforeSession
        case w of
            Left why -> killThread tid >> exitGivenUp why
            Right (Left (e :: E.SomeException)) -> E.throwIO e
            Right (Right r) -> either exitGivenUp return r
    again name possible want cc = do
        ok <-
            if possible
                then do
                    threadDelay 100000
                    miscDebug misc "<<<< next connection >>>>"
                    (mode, _) <- connect cc
                    return $ mode == Just want
                else return False
        if ok
            then putStrLn ("Result: " ++ name ++ " ... OK") >> exitSuccess
            else putStrLn ("Result: " ++ name ++ " ... NG") >> exitFailure

runClient
    :: IO (STM GivenUp) -> ClientConfig -> Options -> Misc -> [H3.Path] -> IO ()
runClient giveUp cc opts@Options{..} misc@Misc{..} paths = do
    miscDebug "------------------------"
    (info1, info2, res, mig, client') <- runOrGiveUp giveUp cc $ \begin g conn -> do
        i1 <- getConnectionInfo conn
        let client = case alpn i1 of
                Just proto | "hq" `BS.isPrefixOf` proto -> clientHQ optNumOfReqs
                _ -> clientH3 optNumOfReqs
        m <- case optMigration of
            Nothing -> return False
            Just mtyp -> do
                x <- controlConnection conn mtyp
                miscDebug $ "Migration by " ++ show mtyp
                return x
        t1 <- getUnixTime
        begin
        ec <- client misc paths conn g
        case ec of
            Left why -> return $ Left why
            Right () -> do
                stats <- getConnectionStats conn
                print stats
                t2 <- getUnixTime
                i2 <- getConnectionInfo conn
                r <- getResumptionInfo conn
                printThroughput t1 t2 stats
                return $ Right (i1, i2, r, m, client)
    if
        | optVerNego -> do
            putStrLn "Result: (V) version negotiation ... OK"
            exitSuccess
        | optQuantum -> do
            putStrLn "Result: (Q) quantum ... OK"
            exitSuccess
        | optResumption -> do
            if isResumptionPossible res
                then do
                    info3 <- runClient2 giveUp cc opts misc paths res client'
                    if handshakeMode info3 == PreSharedKey
                        then do
                            putStrLn "Result: (R) TLS resumption ... OK"
                            exitSuccess
                        else do
                            putStrLn "Result: (R) TLS resumption ... NG"
                            exitFailure
                else do
                    putStrLn "Result: (R) TLS resumption ... NG"
                    exitFailure
        | opt0RTT -> do
            if is0RTTPossible res
                then do
                    info3 <- runClient2 giveUp cc opts misc paths res client'
                    if handshakeMode info3 == RTT0
                        then do
                            putStrLn "Result: (Z) 0-RTT ... OK"
                            exitSuccess
                        else do
                            putStrLn "Result: (Z) 0-RTT ... NG"
                            exitFailure
                else do
                    putStrLn "Result: (Z) 0-RTT ... NG"
                    exitFailure
        | optRetry -> do
            if retry info1
                then do
                    putStrLn "Result: (S) retry ... OK"
                    exitSuccess
                else do
                    putStrLn "Result: (S) retry ... NG"
                    exitFailure
        | otherwise -> case optMigration of
            Just ChangeServerCID -> do
                let changed = remoteCID info1 /= remoteCID info2
                if mig && remoteCID info1 /= remoteCID info2
                    then do
                        putStrLn "Result: (M) change server CID ... OK"
                        exitSuccess
                    else do
                        putStrLn $ "Result: (M) change server CID ... NG " ++ show (mig, changed)
                        exitFailure
            Just ChangeClientCID -> do
                let changed = localCID info1 /= localCID info2
                if mig && changed
                    then do
                        putStrLn "Result: (N) change client CID ... OK"
                        exitSuccess
                    else do
                        putStrLn $ "Result: (N) change client CID ... NG " ++ show (mig, changed)
                        exitFailure
            Just NATRebinding -> do
                putStrLn "Result: (B) NAT rebinding ... OK"
                exitSuccess
            Just ActiveMigration -> do
                let changed = remoteCID info1 /= remoteCID info2
                if mig && changed
                    then do
                        putStrLn "Result: (A) address mobility ... OK"
                        exitSuccess
                    else do
                        putStrLn $ "Result: (A) address mobility ... NG " ++ show (mig, changed)
                        exitFailure
            Nothing -> do
                putStrLn "Result: (H) handshake ... OK"
                putStrLn "Result: (D) stream data ... OK"
                closeCompleted <- miscCheckClose
                when closeCompleted $ putStrLn "Result: (C) close completed ... OK"
                case alpn info1 of
                    Nothing -> return ()
                    Just alpn ->
                        when ("h3" `BS.isPrefixOf` alpn) $
                            putStrLn "Result: (3) H3 transaction ... OK"
                exitSuccess

runClient2
    :: IO (STM GivenUp)
    -> ClientConfig
    -> Options
    -> Misc
    -> [H3.Path]
    -> ResumptionInfo
    -> Cli GivenUp
    -> IO ConnectionInfo
runClient2 giveUp cc Options{..} misc@Misc{..} paths res client = do
    threadDelay 100000
    miscDebug "<<<< next connection >>>>"
    miscDebug "------------------------"
    runOrGiveUp giveUp cc' $ \begin g conn -> do
        begin
        ec <- client misc paths conn g
        traverse (\() -> getConnectionInfo conn) ec
  where
    cc' =
        cc
            { ccResumption = res
            , ccUse0RTT = opt0RTT && is0RTTPossible res
            }

-- | What a connection gives up on: its deadline, made as it starts, unless
--   it is interactive or has none, and an interrupt.
givingUp :: Options -> TVar Bool -> IO (STM GivenUp)
givingUp Options{..} interrupted = do
    deadline <-
        if optInteractive || optTimeout <= 0
            then return STM.retry
            else do
                expired <- registerDelay $ secondsToMicro optTimeout
                return $ TimedOut <$ (readTVar expired >>= check)
    return $ deadline `orElse` (Interrupted <$ (readTVar interrupted >>= check))

-- | Why a connection was given up on.
data GivenUp = TimedOut | Interrupted deriving (Show)

-- | Running a connection, failing with why it gave up.  Until the body
--   calls its first argument, just before the H3 or HQ client, the
--   connection is given up on by quic's 'runWith', the handshake and any
--   migration; from then on by the client, which closes it with
--   H3_NO_ERROR.  The exit code is 124 for a timeout and 130 for an
--   interrupt.
runOrGiveUp
    :: IO (STM GivenUp)
    -> ClientConfig
    -> (IO () -> STM GivenUp -> Connection -> IO (Either GivenUp a))
    -> IO a
runOrGiveUp giveUp cc client = do
    g <- giveUp
    started <- newTVarIO False
    let beforeClient = (readTVar started >>= check . not) >> g
        begin = atomically $ writeTVar started True
    r <- runWith cc (client begin g) beforeClient
    either exitGivenUp return $ join r

exitGivenUp :: GivenUp -> IO a
exitGivenUp TimedOut = do
    hPutStrLn stderr "Gave up: timeout"
    exitWith $ ExitFailure 124
exitGivenUp Interrupted = do
    hPutStrLn stderr "Gave up: interrupted"
    exitWith $ ExitFailure 130

printThroughput :: UnixTime -> UnixTime -> ConnectionStats -> IO ()
printThroughput t1 t2 st =
    printf
        "Throughput %.2f Mbps (%d bytes in %d msecs)\n"
        bytesPerSeconds
        (rxBytes st)
        millisecs
  where
    UnixDiffTime (CTime s) u = t2 `diffUnixTime` t1
    millisecs :: Int
    millisecs = fromIntegral s * 1000 + fromIntegral u `div` 1000
    bytesPerSeconds :: Double
    bytesPerSeconds =
        fromIntegral (rxBytes st)
            * (1000 :: Double)
            * 8
            / fromIntegral millisecs
            / 1024
            / 1024
