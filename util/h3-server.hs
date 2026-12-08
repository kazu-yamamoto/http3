{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Main where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.List as L
import qualified Network.QMux as QMux
import qualified Network.QMux.TLS as QMux
import qualified Network.QMux.TLS.Server as QS
import Network.Socket (PortNumber)
import Network.TLS (
    Credential,
    Credentials (..),
    SessionManager,
    credentialLoadX509,
 )
import qualified Network.TLS.SessionManager as SM
import System.Console.GetOpt
import System.Environment (getArgs)
import System.IO
import Text.Read (readMaybe)

import Common
import Network.QUIC
import Network.QUIC.Internal
import Network.QUIC.Server
import ServerX
import Signal

data Options = Options
    { optDebugLogDir :: Maybe FilePath
    , optQLogDir :: Maybe FilePath
    , optKeyLogFile :: Maybe FilePath
    , optGroups :: Maybe String
    , optCertFile :: FilePath
    , optKeyFile :: FilePath
    , optRetry :: Bool
    , optIdleTimeout :: Int
    , optGrace :: Int
    , optQMux :: Bool
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optDebugLogDir = Nothing
        , optQLogDir = Nothing
        , optKeyLogFile = Nothing
        , optGroups = Nothing
        , optCertFile = "servercert.pem"
        , optKeyFile = "serverkey.pem"
        , optRetry = False
        , optIdleTimeout = 30
        , optGrace = 30
        , optQMux = False
        }

options :: [OptDescr (Opt Options)]
options =
    [ Option
        ['D']
        ["debug-log-dir"]
        (ReqArg (\dir o -> Right o{optDebugLogDir = Just dir}) "<dir>")
        "directory to store a debug file"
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
        ['c']
        ["cert"]
        (ReqArg (\fl o -> Right o{optCertFile = fl}) "<file>")
        "certificate file"
    , Option
        ['k']
        ["key"]
        (ReqArg (\fl o -> Right o{optKeyFile = fl}) "<file>")
        "key file"
    , Option
        ['S']
        ["retry"]
        (NoArg (\o -> Right o{optRetry = True}))
        "require stateless retry"
    , Option
        ['I']
        ["idle-timeout"]
        (ReqArg (numArg "idle timeout" $ \n o -> o{optIdleTimeout = n}) "<sec>")
        "give up a connection idle for this (0: never, default: 30)"
    , Option
        ['G']
        ["grace"]
        (ReqArg (numArg "grace" $ \n o -> o{optGrace = n}) "<sec>")
        "wait for connections after a stop (0: close at once, default: 30)"
    , Option
        ['x']
        ["qmux"]
        (NoArg (\o -> Right o{optQMux = True}))
        "also serve QMux on TLS over TCP on the same port"
    ]

usage :: String
usage = "Usage: h3-server [OPTION] addr [addrs] port"

showUsageAndExit :: String -> IO a
showUsageAndExit = exitUsage usage options

serverOpts :: [String] -> IO (Options, [String])
serverOpts = parseOpts usage options defaultOptions

chooseALPN :: Version -> [ByteString] -> IO ByteString
chooseALPN ver protos = return $ case mh3idx of
    Nothing -> case mhqidx of
        Nothing -> ""
        Just _ -> hqX
    Just h3idx -> case mhqidx of
        Nothing -> h3X
        Just hqidx -> if h3idx < hqidx then h3X else hqX
  where
    (h3X, hqX) = makeProtos ver
    mh3idx = h3X `L.elemIndex` protos
    mhqidx = hqX `L.elemIndex` protos

main :: IO ()
main = reportingErrors h3Errors $ do
    hSetBuffering stdout NoBuffering
    args <- getArgs
    (opts@Options{..}, ips) <- serverOpts args
    when (length ips < 2) $ showUsageAndExit "cannot recognize <addr> and <port>\n"
    aps <- case (,) <$> mapM readMaybe (init ips) <*> readMaybe (last ips) of
        Nothing -> showUsageAndExit "cannot parse <addr> or <port>\n"
        Just (addrs, port) -> return $ (,port) <$> addrs
    smgr <- SM.newSessionManager SM.defaultConfig
    stopping <- newTVarIO False
    let loadCred =
            credentialLoadX509 optCertFile optKeyFile
                `E.catch` \e -> return $ Left $ show (e :: E.IOException)
    cred@(!_cc, !_priv) <-
        loadCred >>= either (exitError . ("cannot load credentials: " ++)) return
    keylog <- getLogger optKeyLogFile
    let sc0 = defaultServerConfig
        sc =
            sc0
                { scAddresses = aps
                , scALPN = Just chooseALPN
                , scRequireRetry = optRetry
                , scSessionManager = smgr
                , scUse0RTT = True
                , scDebugLog = optDebugLogDir
                , scKeyLog = keylog
                , scGroups = getGroups (scGroups sc0) optGroups
                , scQLog = optQLogDir
                , scCredentials = Credentials [cred]
                , -- Room for unidirectional streams beyond the three an HTTP/3
                  -- client needs.  quic's default is exactly three, and then
                  -- h3spec cannot open the second control or QPACK stream it
                  -- needs to see this server refuse one; those cases were
                  -- left pending.  RFC 9114, section 6.2, suggests allowing
                  -- more anyway, for extensions and reserved stream types.
                  scParameters =
                    (scParameters sc0)
                        { initialMaxStreamsUni = 10
                        , maxIdleTimeout = Milliseconds $ fromIntegral optIdleTimeout * 1000
                        }
                , -- H3_NO_ERROR, for what is still open once the drain is over.
                  scCloseReason = (ApplicationProtocolError 0x100, "server is closing")
                , scShutdownGrace = secondsToMicro optGrace
                , scInstallShutdownHandler = \stopQUIC ->
                    onInterrupt $ do
                        hPutStrLn stderr "stopping"
                        stopQUIC
                        atomically (writeTVar stopping True)
                }
    qmuxDone <- newEmptyMVar
    if optQMux
        then void $ forkIO $ do
            qsmgr <- SM.newSessionManager SM.defaultConfig
            r <- E.try $ serveQMux opts aps cred qsmgr (readTVar stopping >>= check)
            case r of
                Left e -> putStrLn $ "QMux: " ++ show (e :: E.SomeException)
                Right () -> return ()
            putMVar qmuxDone ()
        else putMVar qmuxDone ()
    -- Once stopped, HTTP/3 connections are told GOAWAY, HQ ones take no
    -- more requests, and both answer what they have taken, for the grace
    -- at most.  Then it returns: a normal end.
    run sc serve
    hPutStrLn stderr "stopped"
  where
    serve conn = do
        info <- getConnectionInfo conn
        let server = case alpn info of
                Just proto | "hq" `BS.isPrefixOf` proto -> serverHQ
                _ -> serverH3
        server (waitServerStoppingSTM conn) conn
    takeMVar qmuxDone

-- | HTTP/3 or HQ over QMux on TLS over TCP, on the addresses and port of
--   QUIC, until the 'STM' action fires.
serveQMux
    :: Show a
    => Options -> [(a, PortNumber)] -> Credential -> SessionManager -> STM () -> IO ()
serveQMux Options{..} aps cred smgr shutdown = QS.run sc shutdown $ \conn -> do
    let server
            | QMux.alpn conn == hqX = serverHQ
            | otherwise = serverH3
    server (QMux.waitServerStoppingSTM conn) conn
  where
    (h3X, hqX) = qmuxProtos
    -- The first of the client's that we speak.
    choose protos = case filter (`elem` [h3X, hqX]) protos of
        proto : _ -> Just proto
        [] -> Nothing
    tp0 = QMux.defaultTransportParameters
    sc =
        QS.defaultServerConfig
            { QS.scAddresses = [(show a, show p) | (a, p) <- aps]
            , QS.scCredentials = Credentials [cred]
            , QS.scALPN = return . choose
            , QS.scSessionManager = smgr
            , QS.scUse0RTT = True
            , QS.scConfig =
                QMux.defaultConfig
                    { QMux.confParameters =
                        tp0
                            { QMux.tpMaxIdleTimeout =
                                QMux.Milliseconds $ fromIntegral optIdleTimeout * 1000
                            , -- Room for unidirectional streams, as for QUIC.
                              QMux.tpLimits = (QMux.tpLimits tp0){QMux.limMaxStreamsUni = 10}
                            }
                    }
            , QS.scStopGrace = secondsToMicro optGrace
            }
