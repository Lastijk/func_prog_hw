module Main where

import Data.Ratio

comb :: Integer -> Integer -> Integer
comb n k
  | k < 0 || k > n = 0
  | otherwise = product [n-k+1..n] `div` product [1..k]

main :: IO ()
main = do
  let c70_20 = comb 70 20
      c60_20 = comb 60 20
      pAbsent = c60_20 % c70_20
      pPresent = 1 - pAbsent
      expected = 7 * pPresent
      num = numerator expected
      den = denominator expected
      intPart = num `div` den
      fracPart = (num `mod` den) * 10^9 `div` den
  putStrLn $ show intPart ++ "." ++ pad9 (show fracPart)
  where
    pad9 s = replicate (9 - length s) '0' ++ s