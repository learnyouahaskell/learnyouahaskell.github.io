{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Text.Pandoc.Definition

import Lyah.Block
import Lyah.Check
import Lyah.Markup

main :: IO ()
main = defaultMain $ testGroup "check-ghci" [parsing, markup, comparing, running]

-- | A Markdown document from lines; line 1 is the first one.
doc :: [T.Text] -> T.Text
doc = T.unlines

parsing :: TestTree
parsing = testGroup "parsing chapters"
  [ testCase "splits a session into commands and outputs, with line numbers" $
      parseBlocks (doc ["Text", "", "```{.haskell: .ghci}", "ghci> 1 + 1", "2", "ghci> let x = 5", "ghci> [x,", "x]", "```"])
        @?= [Block 3 [] (Session [Prompt 4 "1 + 1" "2", Prompt 6 "let x = 5" "", Prompt 7 "[x," "x]"])]
  , testCase "a block without prompts is a definition" $
      parseBlocks (doc ["```{.haskell:hs}", "f x = x", "", "g = f", "```"])
        @?= [Block 1 [] (Definitions "f x = x\n\ng = f")]
  , testCase "reads the markers" $
      map blockMarkers (parseBlocks (doc ["```{.haskell:hs .no-eval}", "```", "```{.haskell:ghci .fresh .hidden}", "```"]))
        @?= [[NoEval], [Fresh, Hidden]]
  , testCase "notices classes that it doesn't know" $
      map blockMarkers (parseBlocks (doc ["```{.haskell: .ghci .hiden}", "```", "```{.haskell:nogutter:nocontrols:hs}", "```"]))
        @?= [[Unknown "hiden"], []]
  , testCase "skips blocks that aren't Haskell" $
      parseBlocks (doc ["```{.plain}", "ghci> 1", "```", "```", "ghci> 1", "```"]) @?= []
  , testCase "an empty prompt isn't a command" $
      parseBlocks (doc ["```{.haskell:hs}", "ghci>", "ghci> ", "```"]) @?= [Block 1 [] (Session [])]
  , testCase "tells signatures from definitions" $ do
      signaturesOnly "map :: (a -> b) -> [a] -> [b]" @?= True
      signaturesOnly "(>>=) :: (Monad m) =>\n    m a -> (a -> m b) -> m b\n\n-- a comment\nf, g :: Int" @?= True
      signaturesOnly "f :: Int\nf = 5" @?= False
      signaturesOnly "20 :: Int" @?= False
      signaturesOnly "read \"5\" :: Int" @?= False
      signaturesOnly "data T where\n    A :: T" @?= False
  ]

markup :: TestTree
markup = testGroup "publishing"
  [ testCase "hidden blocks disappear and markers don't reach the page" $
      stripMarkers (Pandoc nullMeta
        [ code ["haskell:hs", "hidden"], code ["haskell:hs", "no-eval"], Div nullAttr [code ["haskell:hs", "hidden"], code ["haskell:", "ghci", "fresh"]] ])
        @?= Pandoc nullMeta [code ["haskell:hs"], Div nullAttr [code ["haskell:", "ghci"]]]
  , testCase "other blocks keep their classes" $
      stripMarkers (Pandoc nullMeta [Div ("", ["hidden"], []) []]) @?= Pandoc nullMeta [Div ("", ["hidden"], []) []]
  ]
  where code cs = CodeBlock ("", cs, []) "x"

comparing :: TestTree
comparing = testGroup "comparing outputs"
  [ testCase "line breaks and runs of spaces don't matter" $ sameOutput "[1,\n   2]\n" "[1, 2]" @?= True
  , testCase "the book can break a line where GHCi prints no space" $ sameOutput "[\"a\",\n\"b\"]\n" "[\"a\",\"b\"]" @?= True
  , testCase "lines that GHCi prints separately stay separate" $ sameOutput "12" "1\n2" @?= False
  , testCase "only the backtrace is trimmed" $
      trimBacktrace "\"*** Exception: oops\n\nHasCallStack backtrace:\n  error, called at\n    x.hs:1:1\nmore" @?= "\"*** Exception: oops\n\nmore"
  , testCase "everything else does" $ sameOutput "[1, 2]" "[1,2]" @?= False
  ]

running :: TestTree
running = testGroup "running GHCi"
  [ clean "matching output" (ghci ["ghci> 1 + 1", "2"])
  , clean "definitions carry over" (hs ["double :: Int -> Int", "double x = x * 2"] <> ghci ["ghci> double 4", "8"])
  , clean "imports before definitions" (hs ["import Data.List", "import Data.Char (toUpper,", "  ord)", "", "f = map toUpper . sort"] <> ghci ["ghci> f \"ba\"", "\"AB\""])
  , clean "output without a final newline" (ghci ["ghci> putStr \"hey\"", "hey"])
  , clean "text outside ASCII" (ghci ["ghci> putStrLn \"λ → ü\"", "λ → ü"])
  , clean "expected exceptions" (ghci ["ghci> read \"4\"", "*** Exception: Prelude.read: no parse"])
  , clean "backtraces are left out"
      (ghci ["ghci> head []", "*** Exception: Prelude.head: empty list", "ghci> error \"oops\"", "*** Exception: oops"])
  , clean "no warnings in the output" (ghci ["ghci> head [1,2]", "1"])
  , clean "a chapter may redefine putStrLn" (hs ["putStrLn = 5"] <> ghci ["ghci> putStrLn", "5"])
  , clean "definitions compile as in a file"
      (hs ["number :: Read a => String -> (a, String)", "number s =", "  let (n, rest) = head (reads s)", "      (_, end) = span (== ' ') rest", "  in  (n, end)"]
        <> ghci ["ghci> number \"3  x\" :: (Int, String)", "(3,\"x\")"])
  , clean "commands run as in GHCi" (ghci ["ghci> let plus = (+)", "ghci> plus 1.5 1", "2.5", "ghci> plus 1 1", "2"])
  , clean "a lone signature defines nothing" (hs ["undefinedYet :: Int -> Int"])
  , clean "no-eval blocks don't run" (block ".haskell:hs .no-eval" ["nonsense ="] <> block ".haskell:hs .no-eval" ["ghci> 1", "2"])
  , clean "fresh blocks forget earlier definitions"
      (hs ["data Maybe a = Nothing | Just a"] <> block ".haskell:hs .fresh" ["ghci> Just 3", "Just 3"])
  , clean "hidden blocks run" (block ".haskell:hs .hidden" ["import Data.Char"] <> ghci ["ghci> ord 'a'", "97"])
  , problems "misspelled markers are reported, and the listing still runs"
      (block ".haskell:hs .hiden" ["import Data.Char"] <> ghci ["ghci> ord 'a'", "97"])
      [Problem 1 ".hiden" UnknownClass]
  , problems "misspelled markers are reported on no-eval blocks too"
      (block ".haskell:hs .no-eval .frsh" ["nonsense ="])
      [Problem 1 ".frsh" UnknownClass]
  , problems "wrong output, reported at its own line" (ghci ["ghci> 1", "1", "ghci> 1 + 1", "3"])
      [Problem 4 "1 + 1" (OutputDiffers "3" "2")]
  , problems "missing output" (ghci ["ghci> 5"]) [Problem 2 "5" (OutputDiffers "" "5")]
  , testCase "a definition that doesn't compile" $ do
      found <- check (hs ["f = nope"])
      case found of
        [Problem 1 _ (DefinitionFails message)] -> assertBool (T.unpack message) ("not in scope: nope" `T.isInfixOf` message)
        other -> assertFailure (show other)
  , problems "endless loops and output are stopped, and the session goes on"
      (hs ["x = 7"] <> ghci ["ghci> last [1..]", "1", "ghci> [1..]", "1", "ghci> x", "7"])
      [Problem 5 "last [1..]" NoReply, Problem 7 "[1..]" NoReply]
  , problems "waiting for input is stopped, and the session goes on"
      (hs ["x = 7"] <> ghci ["ghci> getLine", "", "ghci> sequence [getLine, getLine, getLine]", "", "ghci> x", "7"])
      [Problem 5 "getLine" NoReply, Problem 7 "sequence [getLine, getLine, getLine]" NoReply]
  , problems "commands after the end of the input aren't run"
      (ghci ["ghci> interact id", "", "ghci> 1", "1"] <> block ".haskell:hs .fresh" ["ghci> 1", "2"])
      [Problem 2 "interact id" NoReply, Problem 4 "1" Skipped, Problem 8 "1" (OutputDiffers "2" "1")]
  , testCase "problems are grouped by listing" $ do
      found <- checkBlocks 2 (parseBlocks (doc (ghci ["ghci> 1", "2", "ghci> 2", "3"] <> hs ["x = 7"] <> ghci ["ghci> x", "8"])))
      map length found @?= [2, 0, 1]
  , testCase "a session that ends is reported, not fatal" $ do
      found <- check (ghci ["ghci> :quit", "", "ghci> 1", "1"])
      map problemKind found @?= [NoReply, Skipped]
  ]
  where
    block attrs ls = ["```{" <> attrs <> "}"] <> ls <> ["```"]
    hs = block ".haskell:hs"
    ghci = block ".haskell: .ghci"
    check = fmap concat . checkBlocks 2 . parseBlocks . doc
    clean name ls = problems name ls []
    problems name ls expected = testCase name (check ls >>= (@?= expected))
