{-# LANGUAGE OverloadedStrings #-}

-- | Keeps the markers for the GHCi checker out of the published pages.
module Lyah.Markup (stripMarkers) where

import Data.Maybe (isNothing, mapMaybe)
import Text.Pandoc.Definition (Block (CodeBlock), Pandoc)
import Text.Pandoc.Walk (walk)

import Lyah.Block (Marker (Hidden), markerFromClass)

stripMarkers :: Pandoc -> Pandoc
stripMarkers = walk (concatMap strip)
  where
    strip :: Block -> [Block]
    strip (CodeBlock (ident, classes, attrs) code)
        | Hidden `elem` mapMaybe markerFromClass classes = []
        | otherwise = [CodeBlock (ident, filter (isNothing . markerFromClass) classes, attrs) code]
    strip b = [b]
