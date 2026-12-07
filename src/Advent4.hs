{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Advent4
    ( advent4_1, advent4_2
    ) where

import Text.Heredoc
import Data.List (nub, transpose, intercalate)
import Data.List.Split (chunksOf)
import Data.Maybe (catMaybes)

-- Answers

advent4_1 = sum . map search $ toEachBarcode input

advent4_2 = search $ toSingleBarcode input

-- Code
search :: [Maybe Color] -> Int
search l = head [n | n <- [1..length l], fits n l]

fits :: Int -> [Maybe Color] -> Bool
fits n = all consistent . transpose . chunksOf n

consistent :: [Maybe Color] -> Bool
consistent = (<= 1) . length . nub . catMaybes

parseBarcode :: [Char] -> [Maybe Color]
parseBarcode = map parseColor

parseColor :: Char -> Maybe Color
parseColor c
    | c == 'r' = Just R
    | c == 'o' = Just O
    | c == 'y' = Just Y
    | c == 'g' = Just G
    | c == 'b' = Just B
    | c == 'v' = Just V
    | c == '?' = Nothing
    | otherwise = error "Unknown color"

data Color = R | O | Y | G | B | V
  deriving (Show, Eq)

-- Input

toEachBarcode :: String -> [[Maybe Color]]
toEachBarcode = map parseBarcode . parseInput

toSingleBarcode :: String -> [Maybe Color]
toSingleBarcode = parseBarcode . intercalate "" . parseInput

parseInput :: String -> [[Char]]
parseInput = filter (not . null) . lines

example_input = [here|rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???|]

input = [there|inputs/day4.txt|]
