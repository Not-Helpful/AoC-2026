#!/usr/bin/env runhaskell

dictLookupTemplate :: Int -> [(Int, Int)] -> (Int -> a) -> a



existsIn :: Int -> [(Int, Int)] -> Bool
existsIn key [] = False
existsIn key (l:ls) =
  if key == (fst l) then True else key `existsIn` ls

addOne :: Int -> [(Int, Int)] -> [(Int, Int)]
addOne key [] = []
addOne key (l:ls) =
  if key == (fst l)


-- 1 is most common
-- 2 is second most
-- etc...
rankOrdering :: [Int] -> [(Int, Int)]
rankOrdering xs = helper xs []
  where
    helper (x:xs) dict
    if x `existsIn` dict then
      addOne x dict
  




main :: IO ()
main = do
    contents <- readFile "input.txt"
    putStrLn contents
