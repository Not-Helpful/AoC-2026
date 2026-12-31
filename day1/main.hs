#!/usr/bin/env runhaskell

import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)

parseInts = mapMaybe readMaybe 

existsIn :: Int -> [(Int, Int)] -> Bool
existsIn key [] = False
existsIn key (l:ls) =
  if key == (fst l) then True else key `existsIn` ls

addOne :: Int -> [(Int, Int)] -> [(Int, Int)]
addOne key list = helper key list []
  where 
    helper key [] acc = acc
    helper key (l:ls) acc =
      if key == (fst l) then helper key ls ((fst l, (snd l) + 1):acc)
      else helper key ls (l:acc)


-- 1 is most common
-- 2 is second most
-- etc...
rankOrdering :: [Int] -> [(Int, Int)]
rankOrdering xs = helper xs []
  where
    helper [] dict = dict
    helper (x:xs) dict =  
      if x `existsIn` dict then
        helper xs (addOne x dict)
      else
        helper (xs) ((x,1):dict)

sortList :: [(Int, Int)] -> [(Int,Int)]
sortList [] = []
sortList ls = helper ls []
  where
    helper [] sortedList = sortedList
    helper (l:ls) (l:[]) = 

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let list = lines contents
  let ints = parseInts list
  let oi = rankOrdering ints
  print oi
