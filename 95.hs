module Main where

import Data.Array.Unboxed
import Data.List (maximumBy)
import Data.Ord (comparing)
import qualified Data.IntMap.Strict as IMap

limit :: Int
limit = 1_000_000

sumDivs :: UArray Int Int
sumDivs = accumArray (+) 0 (1, limit)
  [ (m, d) | d <- [1 .. limit `div` 2], m <- [2*d, 3*d .. limit] ]

sd :: Int -> Int
sd n = if n >= 1 && n <= limit then sumDivs ! n else 0

findCycle :: Int -> Maybe [Int]
findCycle start = go (sd start) [start] (IMap.singleton start 0)
  where
    go n path seen
      | n < 1 || n > limit = Nothing
      | n == start          = Just path
      | IMap.member n seen  = Nothing
      | otherwise           =
          go (sd n) (path ++ [n]) (IMap.insert n (length path) seen)

main :: IO ()
main = do
  let cycles = [ cyc
               | n <- [1..limit]
               , Just cyc <- [findCycle n]
               , minimum cyc == n
               ]
  if null cycles
    then putStrLn "Циклов не найдено"
    else do
      let best = maximumBy (comparing length) cycles
      putStrLn $ "Длина цепи: "         ++ show (length best)
      putStrLn $ "Наименьший элемент: " ++ show (minimum best)