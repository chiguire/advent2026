{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Advent2
    ( advent2_1, advent2_2
    ) where

import qualified Data.Map as Map
import Text.Heredoc
import Control.Arrow ((***), (&&&))
import Data.List (sort, sortOn, sortBy)
import Data.Ord (Down(..))

-- Answers
advent2_1 = sum . zipDistances . parse $ input

advent2_2 = sum . zipDistances . sortOn (Down . travel R) . parse $ input

-- Code

zipDistances :: [Color] -> [Int]
zipDistances i = zipWith dist (R:i) i
parse :: [Char] -> [Color]
parse = map toColor
toColor :: Char -> Color
toColor c
    | c == 'r' = R
    | c == 'o' = O
    | c == 'y' = Y
    | c == 'g' = G
    | c == 'b' = B
    | c == 'v' = V
    | otherwise = error "Unknown colour"
dist :: Color -> Color -> Int
dist c0 c1 = 1 + (l + (fromEnum c1) - (1 + fromEnum c0)) `mod` l
    where l = 1 + fromEnum (maxBound :: Color)
data Color = R | O | Y | G | B | V
  deriving (Show, Eq, Ord, Enum, Bounded)

-- Input

example_input = [here|obbvb|]

input = [there|inputs/day2.txt|]
