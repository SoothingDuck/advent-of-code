module Main where

import System.Environment (getArgs)
import qualified Data.Map.Strict as Map
import Data.List (sort, sortOn)
import Data.Ord (Down (..))

-- | Lit tous les nombres du texte, séparés par des espaces ou des retours à la ligne.
parse :: String -> [Int]
parse = map read . words

-- Pas performant mais ok avec cette volumétrie
frequencies :: [Int] -> [(Int, Int)]
frequencies [] = []
frequencies (x:xs) = (x, 1 + length (filter (== x) xs)) : frequencies (filter (/= x) xs)

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        [p] -> p
        _ -> "input.txt"
  xs <- parse <$> readFile path
  let three_most_objects = take 3 (sortOn (Down . snd) (frequencies xs))
  putStrLn (show (foldr (*) 1 [x | (x,y)<-three_most_objects]))
  let three_least_objects = take 3 (sortOn (snd) (frequencies xs))
  putStrLn (show (foldr (*) 1 [x | (x,y)<-three_least_objects]))
