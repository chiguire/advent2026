{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Advent1
    ( advent1_1, advent1_2
    ) where

import qualified Data.Map as Map
import Text.Heredoc
import Data.List (sortOn)
import Data.Ord (Down(..))

-- Answers

advent1_1 = product . (top 3) . counts . parse $ input

advent1_2 = product . (bottom 3) . counts . parse $ input

-- Code

parse = map (read :: String -> Int) . lines
counts = Map.fromListWith (+) . map (\x -> (x, 1))
top n = takeFrom (Down . snd) n
bottom n = takeFrom (snd) n
takeFrom f n = take n . map fst . sortOn f . Map.toList

-- Input

example_input = [here|57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76|]

input = [there|inputs/day1.txt|]
