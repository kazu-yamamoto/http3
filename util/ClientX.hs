{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

module ClientX (
    Misc (..),
    Cli,
    clientHQ,
    clientH3,
    clientQMux,
) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as E
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C8
import Network.HTTP.Types
import Network.QUIC hiding (retry)
import System.IO
import System.IO.Error (isEOFError)
import System.ThreadManager qualified as T

import Network.HQ.Client qualified as HQ
import Network.HTTP3.Client (
    Client,
    ClientConfig (..),
    Config,
    Path,
    SendRequest,
 )
import Network.HTTP3.Client qualified as H3
import Network.QMux (HasSession)
import Network.QUIC.Internal qualified as QUIC

data Misc = Misc
    { miscAuthority :: String
    , miscDebug :: String -> IO ()
    , miscShow :: ByteString -> IO ()
    , miscCheckClose :: IO Bool
    , miscInteractive :: Bool
    }

-- | A client, given up on once the 'STM' action succeeds.
type Cli g = Misc -> [Path] -> Connection -> STM g -> IO (Either g ())

clientHQ :: Int -> Cli g
clientHQ n = clientX n HQ.runWith

clientH3 :: Int -> Cli g
clientH3 n = clientX n H3.runWith

clientX
    :: Int
    -> (Connection -> ClientConfig -> Config -> Client () -> STM g -> IO (Either g ()))
    -> Cli g
clientX n0 runWith misc@Misc{..} paths conn giveUp = E.bracket H3.allocSimpleConfig H3.freeSimpleConfig $ \conf ->
    runWith conn cliconf conf (client conn misc n0 paths) giveUp
  where
    cliconf =
        H3.defaultClientConfig
            { authority = miscAuthority
            }

-- | HTTP/3, or HQ if asked, over QMux, without the console, which is
--   quic's.
clientQMux
    :: HasSession c => Bool -> Int -> Misc -> [Path] -> c -> STM g -> IO (Either g ())
clientQMux hq n0 misc paths conn giveUp = E.bracket H3.allocSimpleConfig H3.freeSimpleConfig $ \conf ->
    runWith conn cliconf conf cli giveUp
  where
    runWith
        | hq = HQ.runWith
        | otherwise = H3.runWith
    cliconf = H3.defaultClientConfig{authority = miscAuthority misc}
    cli :: Client ()
    cli sendRequest _ = runAll $ map (client' misc n0 sendRequest) paths

client :: Connection -> Misc -> Int -> [Path] -> Client ()
client conn misc n0 paths sendRequest aux
    | miscInteractive misc = do
        console paths aux conn go
        return ()
    | otherwise = go
  where
    go = runAll $ map (client' misc n0 sendRequest) paths

-- | Running the actions in threads of their own, until all are done or
--   one throws: the others are then killed, and its exception thrown.
runAll :: [IO ()] -> IO ()
runAll ios = T.withThreadManager 1000000 $ \mgr -> do
    ms <- mapM (T.forkManagedResult mgr "client") ios
    let failed m = T.waitManagedSTM m >>= either return (const retry)
        anyFailed = foldr (orElse . failed) retry ms
    r <-
        atomically $
            (Just <$> anyFailed) `orElse` (Nothing <$ mapM_ T.waitManagedSTM ms)
    case r of
        Nothing -> return ()
        Just e -> E.throwIO e

client' :: Misc -> Int -> SendRequest -> Path -> IO ()
client' Misc{..} n0 sendRequest path = loop n0
  where
    req =
        H3.requestNoBody
            methodGet
            path
            [("User-Agent", "HaskellQuic/0.0.0")]
    loop 0 = return ()
    loop n = do
        () <- sendRequest req $ \rsp -> do
            miscDebug "GET"
            miscShow "------------------------"
            consume rsp
            miscShow "------------------------"
        when (n /= 1) $ do
            threadDelay 100000
            loop (n - 1)
    consume rsp = do
        bs <- H3.getResponseBodyChunk rsp
        if bs == ""
            then do
                miscDebug "Fin received"
            else do
                miscShow bs
                miscDebug $ show (C8.length bs) ++ " bytes received"
                consume rsp

console :: [Path] -> H3.Aux -> Connection -> IO () -> IO ()
console paths aux conn go = do
    waitEstablished conn
    putStrLn "q -- quit"
    putStrLn "g -- get"
    putStrLn "p -- ping"
    putStrLn "M -- change server CID"
    putStrLn "N -- change client CID"
    putStrLn "B -- NAT rebinding"
    putStrLn "A -- address mobility"
    loop
  where
    -- The end of the input or of the connection ends the console.
    loop = do
        hSetBuffering stdout NoBuffering
        putStr "> "
        hSetBuffering stdout LineBuffering
        ml <- readLineOrEnd conn
        case ml of
            Nothing -> return ()
            Just l -> command l
    command l =
        case l of
            "q" -> putStrLn "bye"
            "g" -> do
                mapM_ (\p -> putStrLn $ "GET " ++ C8.unpack p) paths
                go
                loop
            "p" -> do
                putStrLn "Ping"
                H3.auxSendPing aux
                loop
            "M" -> do
                QUIC.controlConnection conn QUIC.ChangeServerCID >>= print
                loop
            "N" -> do
                QUIC.controlConnection conn QUIC.ChangeClientCID >>= print
                loop
            "B" -> do
                QUIC.controlConnection conn QUIC.NATRebinding >>= print
                loop
            "A" -> do
                QUIC.controlConnection conn QUIC.ActiveMigration >>= print
                loop
            _ -> do
                putStrLn "No such command"
                loop

-- | A line from the console, or 'Nothing' at the end of the input or once
--   the connection is over.  The line is read in a thread of its own,
--   left blocked then: a read cannot be cancelled on every platform.
readLineOrEnd :: Connection -> IO (Maybe String)
readLineOrEnd conn = do
    var <- newEmptyTMVarIO
    _ <- forkIO $ do
        ml <-
            (Just <$> getLine) `E.catch` \e ->
                if isEOFError e then return Nothing else E.throwIO e
        atomically $ putTMVar var ml
    r <- E.try $ atomically $ takeTMVar var `orElse` QUIC.waitFinishedSTM conn
    case r of
        Right ml -> return ml
        Left e -> do
            putStrLn $ "Connection ended: " ++ show (e :: QUIC.QUICException)
            return Nothing
