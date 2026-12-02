{-# LANGUAGE OverloadedStrings #-}
module Main where

import System.Environment (getArgs)

-- | champ infini de waypoints qui commence par 'r'
loop = cycle "roygbv"

isin_string :: Char -> [Char] -> Bool
isin_string c xs = any (== c) xs

unique_chars :: [Char] -> [Char]
unique_chars "" = ""
unique_chars (x:xs) = (x:(unique_chars (filter (/= x) xs)))

remove_char :: Char -> [Char] -> [Char]
remove_char _ "" = ""
remove_char c (x:xs) = if x == c then xs else x:(remove_char c xs)

step :: Int -> Char -> [Char] -> (Int, [Char])
step l a (x:y:xs) = if a == y then (l, (y:xs)) else step (l + 1) a (y:xs)

best_next_char :: Int -> Char -> [Char] -> [Char] -> Char
best_next_char n c "" _ = c
best_next_char n c (x:xs) l = let (taille, _) = step 1 x l in
  if taille > n then best_next_char taille x xs l else best_next_char n c xs l


rearrange_program :: [Char] -> [Char] -> [Char]
rearrange_program "" loop = ""
rearrange_program xs loop = let u = unique_chars xs
                                b = best_next_char 0 'z' u loop
                                (taille, next_loop) = step 1 b loop
                                next_xs = remove_char b xs
                            in
                              (b:(rearrange_program next_xs next_loop))

run_program :: [Char] -> [Char] -> [(Int, [Char])]
run_program [] _ = []
run_program (x:xs) l = let (taille, next_loop) = step 1 x l in
  ((taille, next_loop):(run_program xs next_loop))

compute_solution :: [Char] -> [Char] -> Int
compute_solution program loop = let result = run_program program loop in
  foldr (+) 0 (map fst result)

-- | Le programme du robot : la suite de caractères du fichier, sans les retours à la ligne.
parse :: String -> String
parse = concat . lines

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        [p] -> p
        _ -> "input.txt"

  program <- parse <$> readFile path
  putStrLn ("sortie roygbv (11) : " ++ show (compute_solution "roygbv" loop))
  putStrLn ("sortie vbgyor (30) : " ++ show (compute_solution "vbgyor" loop))
  putStrLn ("sortie vvvvvv (35) : " ++ show (compute_solution "vvvvvv" loop))
  putStrLn ("sortie program : " ++ show (compute_solution program loop))

  putStrLn ("sortie rearrange vrvbvg (33) : " ++ show (compute_solution (rearrange_program "vrvbvg" loop) loop))
  putStrLn ("sortie rearrange groovyyoyo (55) : " ++ show (compute_solution (rearrange_program "groovyyoyo" loop) loop))
  putStrLn ("sortie rearrange roygbvroygbvroygbv (103) : " ++ show (compute_solution (rearrange_program "roygbvroygbvroygbv" loop) loop))
  putStrLn ("sortie rearrange program : " ++ show (compute_solution (rearrange_program program loop) loop))
