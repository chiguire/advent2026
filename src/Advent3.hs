{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Advent3
    ( advent3_1, advent3_2, parse, example_input
    ) where

import Text.Heredoc
import Data.Array

-- Answers

advent3_1 = countCandidates $ parse input

advent3_2 = countCandidatesRotate $ parse input

-- Code
countCandidatesRotate :: Array (Int, Int) Cell -> Int
countCandidatesRotate = length . candidatesRotate

candidatesRotate :: Array (Int, Int) Cell -> [(Int, Int, Int, Int)] -- [(x, y, dx, dy)]
candidatesRotate a = [(x, y, dx, dy) |
                  let xw = snd (snd (bounds a)),
                  let xh = fst (snd (bounds a)),
                  x <- [0 .. xw - 1],
                  y <- [0 .. xh - 1],
                  a ! (y, x) == Tree,
                  dx <- [1 .. min (xw - x) (xh - y)],
                  dy <- [0 .. min (xh - y - dx) x],
                  a ! (y + dy, x + dx) == Tree,
                  a ! (y + dy + dx, x + dx - dy) == Tree,
                  a ! (y + dx, x - dy) == Tree]

countCandidates :: Array (Int, Int) Cell -> Int
countCandidates = length . candidates

candidates :: Array (Int, Int) Cell -> [(Int, Int, Int)] -- [(x, y, l)]
candidates a = [(x, y, l) |
                  let xw = snd (snd (bounds a)),
                  let xh = fst (snd (bounds a)),
                  x <- [0 .. xw - 1],
                  y <- [0 .. xh - 1],
                  a ! (y, x) == Tree,
                  l <- [1 .. min (xw - x) (xh - y)],
                  a ! (y, x + l) == Tree,
                  a ! (y + l, x) == Tree,
                  a ! (y + l, x + l) == Tree]

parse :: [Char] -> Array (Int, Int) Cell
parse s = array ((0, 0), (h - 1, w -1)) [((i, j), toCell (lines s !! i !! j)) | i <- [0..h-1], j <- [0..w-1]]
    where h = length (lines s)
          w = length (head (lines s))

toCell :: Char -> Cell
toCell c
    | c == '.' = Open
    | c == '#' = Tree
    | otherwise = error "Unknown cell type"

data Cell = Open | Tree
  deriving (Show, Eq)

-- Input

example_input = [here|#######
#######
#######
#######
#######
#######
#######|]

input = [there|inputs/day3.txt|]
