{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Advent5
    ( advent5_1, advent5_2
    ) where

import Text.Heredoc
import Control.Monad (replicateM)
import Data.Char (isDigit, intToDigit)
import Data.List (nub, unsnoc)
import Data.List.Split (splitOn)
import Data.Set (Set, fromList, toList, union)
import Numeric (showOct)

-- Answers

advent5_1 = sum . nub . (0 :) . map (pressFromZero apply) $ allPermutations $ parseInput input

advent5_2 = sum . stepPermutations (fromList [0]) $ parseInput input

-- Code
stepPermutations :: Set Int -> [Input] -> Set Int
stepPermutations s0 l
    | s0 == s1 = s1
    | otherwise = stepPermutations s1 l
    where s1 = union s0 $ fromList [applyWithScreenLimit 4 b n | n <- toList s0 , b <- l]

allPermutations :: [a] -> [[a]]
allPermutations xs = concatMap (`replicateM` xs) [1..3]

pressFromZero :: (Input -> Int -> Int) ->[Input] -> Int
pressFromZero f = foldl (flip f) 0

applyWithScreenLimit :: Int -> Input -> Int -> Int
applyWithScreenLimit limit i n
    | limit < length (show $ apply i n) = n
    | otherwise = apply i n

apply :: Input -> Int -> Int
apply (Press n) x = read $ show x ++ show n
apply (Mult n) x = x * n
apply (Div n) x = x `div` n
apply (Replace n m) x = read $ map (\c -> if c == intToDigit n then intToDigit m else c) (show x)
apply Bksp x = case unsnoc (show x) of
    Just ("", _) -> 0
    Just (s, _) -> read s
    Nothing -> 0
apply Oct x = read $ showOct x ""

parseInput :: String -> [Input]
parseInput = map parseCommand . words

parseCommand :: String -> Input
parseCommand s
    | el == "oct" = Oct
    | el == "bksp" = Bksp
    | all isDigit el = Press (read el)
    | [n, m] <- splitOn "->" el = Replace (read n) (read m)
    | '*' : rest <- el = Mult (read rest)
    | '/' : rest <- el = Div (read rest)
    | otherwise = error ("Unknown command: " ++ s)
    where el = filter (`notElem` "[]") s

data Input = Press Int | Mult Int | Div Int | Replace Int Int | Oct | Bksp
  deriving (Show, Eq)

-- Input

example_input = [here|[9] [*9] [/2] [1->9] [oct] [bksp]
|]

input = [there|inputs/day5.txt|]
