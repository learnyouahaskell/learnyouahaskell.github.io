{-# LANGUAGE OverloadedStrings #-}

-- | Compares the GHCi sessions in the book with what GHCi really prints.
module Lyah.Check
    ( Problem (..), ProblemKind (..)
    , checkBlocks, checkFiles, sameOutput, trimBacktrace
    ) where

import Control.Concurrent
import Control.Exception (SomeException, bracket_, throwIO, try)
import Control.Monad (forM, forM_)
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.IO

import Lyah.Block
import Lyah.Ghci

data Problem = Problem
    { problemLine :: Int
    , problemCommand :: Text
    , problemKind :: ProblemKind
    }
    deriving (Eq, Show)

data ProblemKind
    = OutputDiffers Text Text   -- ^ in the book, and from GHCi
    | DefinitionFails Text      -- ^ GHCi's message
    | NoReply                   -- ^ ran for too long, or waits for input
    | Skipped                   -- ^ an earlier command has ended the session
    | UnknownClass              -- ^ probably a misspelled marker
    deriving (Eq, Show)

-- | Runs the blocks of one chapter from top to bottom, with a time limit
-- in seconds for each command. Returns the problems of each block.
checkBlocks :: Int -> [Block] -> IO [[Problem]]
checkBlocks seconds = fmap concat . mapM session . sessions
  where
    session blocks = withGhci seconds $ \ghci -> forM blocks $ \block -> do
        let unknown = [ Problem (blockLine block) ("." <> c) UnknownClass | Unknown c <- blockMarkers block ]
        found <- if NoEval `elem` blockMarkers block then return [] else checkBlock ghci block
        return (unknown ++ found)
    sessions [] = []
    sessions (b : bs) = let (same, rest) = break ((Fresh `elem`) . blockMarkers) bs in (b : same) : sessions rest

-- | Definitions in the book belong to files, where the monomorphism
-- restriction applies. GHCi turns it off for what's typed at the prompt.
checkBlock :: Ghci -> Block -> IO [Problem]
checkBlock ghci block = case blockBody block of
    Session prompts -> concat <$> mapM prompt prompts
    Definitions code
        | signaturesOnly code -> return []
        | otherwise -> do
            let (imports, rest) = splitImports code
            _ <- run ghci ":set -XMonomorphismRestriction"
            replies <- mapM (run ghci) (imports ++ [ ":{\n" <> rest <> "\n:}" | not (T.null (T.strip rest)) ])
            _ <- run ghci ":set -XNoMonomorphismRestriction"
            return $ take 1 [ Problem (blockLine block) (firstLine code) kind | Just kind <- map failure replies ]
  where
    prompt (Prompt line command expected) = do
        reply <- run ghci command
        return $ case reply of
            Stopped -> [Problem line command NoReply]
            NotRun -> [Problem line command Skipped]
            Reply output
                | sameOutput expected (trimBacktrace output) -> []
                | otherwise -> [Problem line command (OutputDiffers (T.strip expected) (T.strip (trimBacktrace output)))]
    failure Stopped = Just NoReply
    failure NotRun = Just Skipped
    failure (Reply output)
        | "error:" `T.isInfixOf` output = Just (DefinitionFails (T.strip output))
        | otherwise = Nothing
    firstLine = T.takeWhile (/= '\n') . T.strip

-- | GHCi doesn't accept imports together with definitions.
splitImports :: Text -> ([Text], Text)
splitImports = go . T.lines
  where
    go [] = ([], "")
    go (l : ls)
        | "import " `T.isPrefixOf` l =
            let (more, rest) = span continues ls
                (imports, others) = go rest
            in (T.unwords (l : map T.strip more) : imports, others)
        | otherwise = let (imports, others) = go ls in (imports, l <> "\n" <> others)
    continues l = not (T.null (T.strip l)) && isSpace (T.head l)

-- | Compares the book's output with GHCi's. Only whitespace may differ, and
-- the book can wrap a long line even where GHCi prints no space.
sameOutput :: Text -> Text -> Bool
sameOutput book now = T.words book == T.words now || T.concat (map T.strip (T.lines book)) == T.strip now

-- | Removes the backtraces that GHC prints after exceptions. They're full of
-- GHC's own file names and line numbers, so the book doesn't show them.
trimBacktrace :: Text -> Text
trimBacktrace = T.intercalate "\n" . go . T.splitOn "\n"
  where
    go [] = []
    go ("HasCallStack backtrace:" : ls) = go (dropWhile (" " `T.isPrefixOf`) ls)
    go (l : ls) = l : go ls

-- | Checks chapters, prints the problems, and returns the number of failing listings.
checkFiles :: [FilePath] -> IO Int
checkFiles files = do
    slots <- newQSem 4
    pending <- forM files $ \file -> do
        result <- newEmptyMVar
        _ <- forkIO $ try (bracket_ (waitQSem slots) (signalQSem slots) (checkFile file)) >>= putMVar result
        return (file, result)
    fmap sum $ forM pending $ \(file, result) -> do
        listings <- takeMVar result >>= either (throwIO :: SomeException -> IO a) return
        forM_ (concat listings) (printProblem file)
        return $ length (filter (not . null) listings)
  where
    checkFile file = withFile file ReadMode $ \h ->
        hSetEncoding h utf8 >> T.hGetContents h >>= checkBlocks 10 . parseBlocks

printProblem :: FilePath -> Problem -> IO ()
printProblem file (Problem line command kind) = do
    T.putStrLn $ "\n" <> T.pack file <> ":" <> T.pack (show line) <> ": " <> title
    T.putStrLn $ indent command
    case kind of
        OutputDiffers book now -> T.putStrLn ("  in the book:\n" <> indent book) >> T.putStrLn ("  from GHCi:\n" <> indent now)
        DefinitionFails message -> T.putStrLn (indent message)
        _ -> return ()
  where
    title = case kind of
        OutputDiffers _ _ -> "the output differs"
        DefinitionFails _ -> "this doesn't compile"
        NoReply -> "GHCi didn't finish (it takes too long, prints too much or waits for input)"
        Skipped -> "not run, because an earlier command ended the session"
        UnknownClass -> "unknown class, probably a misspelled marker"
    indent = T.intercalate "\n" . map ("    " <>) . take 15 . T.lines . T.take 2000
