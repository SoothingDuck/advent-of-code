module Main where

import System.Environment (getArgs)
import qualified Data.Map.Strict as Map
import Data.List (sort, sortOn)
import Data.Ord (Down (..))

-- | Lit tous les nombres du texte, séparés par des espaces ou des retours à la ligne.
parse :: String -> [Int]
parse = map read . words

part1 :: [Int] -> Int
part1 xs = sum xs -- à remplacer

part2 :: [Int] -> Int
part2 xs = length xs -- à remplacer

-- Nombre d'occurrences de chaque valeur
frequencies :: [Int] -> Map.Map Int Int
frequencies xs = Map.fromListWith (+) [(x, 1) | x <- xs]

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        [p] -> p
        _ -> "input.txt"
  xs <- parse <$> readFile path
  let three_most_objects = take 3 (sortOn (Down . snd) (Map.toList (frequencies xs)))
  putStrLn (show (foldr (*) 1 [x | (x,y)<-three_most_objects]))
  let three_least_objects = take 3 (sortOn (snd) (Map.toList (frequencies xs)))
  putStrLn (show (foldr (*) 1 [x | (x,y)<-three_least_objects]))
