module Main where

import Data.List (foldl')

modp :: Int
modp = 1123581313

type Mat = ((Int,Int),(Int,Int))

mulMat :: Int -> Mat -> Mat -> Mat
mulMat m ((a,b),(c,d)) ((e,f),(g,h)) =
  ( ((a*e + b*g) `mod` m, (a*f + b*h) `mod` m)
  , ((c*e + d*g) `mod` m, (c*f + d*h) `mod` m)
  )

matPow :: Int -> Mat -> Int -> Mat
matPow m base n = go n base ((1,0),(0,1))
  where
    go 0 _    acc = acc
    go e curr acc =
      let acc'  = if odd e then mulMat m acc curr else acc
          curr' = mulMat m curr curr
      in go (e `div` 2) curr' acc'

baseA0 :: Mat
baseA0 = ((1,3),(1,0))

a0 :: Int -> Int -> Int
a0 _ 0 = 0
a0 _ 1 = 1
a0 m n =
  let ((a,b),(c,d)) = matPow m baseA0 n
  in c

mStep :: Mat
mStep = ((1,1),(3,2))

computeA :: Int -> Int -> Int -> Int
computeA md m n =
  let v0 = (a0 md n, a0 md (n+1))
      ((a,b),_) = matPow md mStep m
  in (a * fst v0 + b * snd v0) `mod` md

main :: IO ()
main = do

  let fibsI :: [Integer]
      fibsI = 0 : 1 : zipWith (+) fibsI (tail fibsI)
  let toInt = fromIntegral

  let fIdx = map (toInt . (fibsI !!)) [2..50] :: [Int]
  let s50 = foldl' (\acc (fi,fj) -> (acc + computeA modp fi fj) `mod` modp)
              0 [(fi,fj) | fi <- fIdx, fj <- fIdx]
  putStrLn $ "S(50) = " ++ show s50