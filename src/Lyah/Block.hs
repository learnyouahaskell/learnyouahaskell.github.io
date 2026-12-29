{-# LANGUAGE OverloadedStrings #-}

-- | Finds the Haskell code blocks of a chapter in its Markdown source.
--
-- This scans the text instead of using Pandoc, because Pandoc doesn't tell us
-- the line numbers, and we need them to report problems.
module Lyah.Block
    ( Block (..), Body (..), Prompt (..), Marker (..)
    , parseBlocks, markerFromClass, signaturesOnly
    ) where

import Data.Char (isAlpha, isSpace)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

data Block = Block
    { blockLine :: Int          -- ^ line of the opening fence
    , blockMarkers :: [Marker]
    , blockBody :: Body
    }
    deriving (Eq, Show)

data Body
    = Session [Prompt]
    | Definitions Text
    deriving (Eq, Show)

data Prompt = Prompt
    { promptLine :: Int
    , promptCommand :: Text
    , promptOutput :: Text      -- ^ what the book says GHCi prints
    }
    deriving (Eq, Show)

-- | Extra classes on a code block that control how it's run.
data Marker
    = NoEval    -- ^ @.no-eval@: don't run
    | Hidden    -- ^ @.hidden@: run, but leave out of the published page
    | Fresh     -- ^ @.fresh@: start a new GHCi session first
    | Unknown Text  -- ^ any other class, probably a misspelled marker
    deriving (Eq, Show)

markerFromClass :: Text -> Maybe Marker
markerFromClass c = lookup c [("no-eval", NoEval), ("hidden", Hidden), ("fresh", Fresh)]

parseBlocks :: Text -> [Block]
parseBlocks = go . zip [1 ..] . T.lines
  where
    go [] = []
    go ((n, l) : rest)
        | "```" `T.isPrefixOf` l =
            let (body, after) = break (("```" `T.isPrefixOf`) . snd) rest
                classes = fenceClasses l
            in [ Block n (mapMaybe marker classes) (parseBody body) | any isHaskell classes ]
               ++ go (drop 1 after)
        | otherwise = go rest
    -- The book uses `.haskell:hs`, `.haskell:ghci` and `.haskell: .ghci`
    isHaskell c = T.takeWhile (/= ':') c == "haskell"
    marker c
        | isHaskell c || c == "ghci" = Nothing
        | otherwise = Just (fromMaybe (Unknown c) (markerFromClass c))

-- | The classes in @```{.one .two}@
fenceClasses :: Text -> [Text]
fenceClasses = mapMaybe (T.stripPrefix ".") . T.words . T.takeWhile (/= '}') . T.drop 1 . T.dropWhile (/= '{')

parseBody :: [(Int, Text)] -> Body
parseBody ls
    | any (isPrompt . snd) ls = Session (prompts ls)
    | otherwise = Definitions (T.intercalate "\n" (map snd ls))
  where
    isPrompt = ("ghci>" `T.isPrefixOf`)
    prompts xs = case dropWhile (not . isPrompt . snd) xs of
        [] -> []
        (n, l) : rest ->
            let (output, more) = break (isPrompt . snd) rest
                command = T.strip (T.drop 5 l)
            in [ Prompt n command (T.intercalate "\n" (map snd output)) | not (T.null command) ] ++ prompts more

-- | The book often shows just the type of a function. There is nothing to run then.
signaturesOnly :: Text -> Bool
signaturesOnly code = not (null topLevel) && all isSignature topLevel
  where
    topLevel = [ l | l <- T.lines code, not (T.null (T.strip l)), not (isSpace (T.head l)), not ("--" `T.isPrefixOf` l) ]
    isSignature l = case T.breakOn "::" l of
        (_, "") -> False
        (names, _) -> all (isName . T.strip) (T.splitOn "," names)
    isName n = case T.uncons n of
        Just (c, _) -> length (T.words n) == 1 && (isAlpha c || c `elem` ['_', '('])
        Nothing -> False
