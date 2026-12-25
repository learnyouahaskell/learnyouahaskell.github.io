{-# LANGUAGE OverloadedStrings #-}

-- | Talks to a real GHCi process.
--
-- After every command we ask GHCi to print a unique line. Everything before
-- that line is the output of the command.
module Lyah.Ghci (Ghci, Reply (..), withGhci, run) where

import Control.Concurrent (Chan, forkIO, killThread, newChan, readChan, threadDelay, writeChan)
import Control.Exception (IOException, bracket, handle, throwIO, try)
import Control.Monad (unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Environment (getEnvironment)
import System.IO
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Process
import System.Timeout (timeout)

data Ghci = Ghci
    { input :: Handle
    , chunks :: Chan (Maybe Text)   -- ^ what GHCi prints; Nothing at the end
    , process :: ProcessHandle
    , counter :: IORef Int
    , ended :: IORef Bool           -- ^ GHCi has quit or can't be interrupted
    , limit :: Int                  -- ^ seconds a command may take
    }

data Reply
    = Reply Text
    | Stopped       -- ^ took too long, printed too much, or ended the session
    | NotRun        -- ^ an earlier command has ended the session
    deriving (Eq, Show)

-- | Runs an action with a new GHCi session, in a temporary directory of its own.
withGhci :: Int -> (Ghci -> IO a) -> IO a
withGhci seconds action =
    withSystemTempDirectory "lyah" $ \dir -> bracket (start dir) stop (action . fst)
  where
    start dir = do
        (readEnd, writeEnd) <- createPipe
        encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
        hSetEncoding readEnd encoding
        env' <- getEnvironment
        (Just stdin', _, _, ph) <- createProcess (proc "ghci" arguments)
            { cwd = Just dir
            , env = Just (locale ++ filter ((`notElem` map fst locale) . fst) env')
            , std_in = CreatePipe
            , std_out = UseHandle writeEnd
            , std_err = UseHandle writeEnd
            , create_group = True   -- so that we can interrupt it, but not ourselves
            }
        hSetEncoding stdin' utf8
        out <- newChan
        reader <- forkIO (forward readEnd out)
        n <- newIORef 0
        dead <- newIORef False
        let ghci = Ghci stdin' out ph n dead seconds
        ready <- timeout (60 * 1000000) (send ghci "" >>= await ghci)
        case ready of
            Just (Just _) -> return (ghci, reader)
            _ -> stop (ghci, reader) >> throwIO (userError "GHCi didn't start")
    stop (ghci, reader) = do
        ignoringErrors (interruptProcessGroupOf (process ghci))
        ignoringErrors (terminateProcess (process ghci))
        ignoringErrors (hClose (input ghci))
        void (waitForProcess (process ghci))
        killThread reader
    -- Quiet, no warnings, no user settings, and a limit on memory
    arguments = ["-v0", "-w", "-ignore-dot-ghci", "+RTS", "-M2g", "-RTS"]
    locale = ("GHC_CHARENC", "UTF-8") : [ ("LC_ALL", "C.UTF-8") | os == "linux" ]

forward :: Handle -> Chan (Maybe Text) -> IO ()
forward h out = do
    chunk <- try (T.hGetChunk h) :: IO (Either IOException Text)
    case chunk of
        Right t | not (T.null t) -> writeChan out (Just t) >> forward h out
        _ -> writeChan out Nothing

ignoringErrors :: IO () -> IO ()
ignoringErrors = handle (\e -> const (return ()) (e :: IOException))

-- | Runs one command, or several lines wrapped in @:{@ and @:}@.
run :: Ghci -> Text -> IO Reply
run ghci command = do
    dead <- readIORef (ended ghci)
    if dead then return NotRun else do
        end <- send ghci command
        reply <- timeout (limit ghci * 1000000) (await ghci end)
        case reply of
            Just (Just output) -> return (Reply output)
            _ -> Stopped <$ recover (3 :: Int)
  where
    -- The command may consume our end lines as its input, so send new ones
    recover 0 = writeIORef (ended ghci) True
    recover attempts = do
        ignoringErrors (interruptProcessGroupOf (process ghci))
        -- If GHCi is already reading new input when the interrupt arrives, that input gets lost
        threadDelay 200000
        end <- send ghci ""
        recovered <- timeout (2 * 1000000) (skipTo end)
        unless (recovered == Just True) $ recover (attempts - 1)
    skipTo end = do
        found <- await ghci end
        case found of
            Just _ -> return True
            Nothing -> getProcessExitCode (process ghci) >>= maybe (skipTo end) (const (return False))

-- | Sends a command and returns the line that will mark the end of its output.
send :: Ghci -> Text -> IO Text
send ghci command = do
    n <- atomicModifyIORef' (counter ghci) (\i -> (i + 1, i + 1))
    let end = "<<end of " <> T.pack (show n) <> ">>"
    ignoringErrors $ do
        T.hPutStr (input ghci) (command <> "\nSystem.IO.putStrLn \"\\n" <> end <> "\"\n")
        hFlush (input ghci)
    return end

-- | The output up to the end line, or Nothing if there's too much or GHCi has quit.
await :: Ghci -> Text -> IO (Maybe Text)
await ghci end = go ""
  where
    marker = "\n" <> end <> "\n"
    go seen
        | (output, rest) <- T.breakOn marker seen, not (T.null rest) = return (Just output)
        | T.length seen > 200000 = return Nothing
        | otherwise = readChan (chunks ghci) >>= maybe atEnd (go . (seen <>))
    -- Leave the end for whoever reads next
    atEnd = Nothing <$ writeChan (chunks ghci) Nothing
