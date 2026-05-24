{-# LANGUAGE BangPatterns #-}

import Data.Array.Unboxed
import qualified Data.IntSet as S

m :: Int
m = 100

gTable :: UArray (Int, Int) Int
gTable = array ((1,1),(m,m))
    [((i,j), gcd i j) | i <- [1..m], j <- [1..m]]

g :: Int -> Int -> Int
g a b = gTable ! (a,b)

squareSet :: S.IntSet
squareSet =
    S.fromList [k*k | k <- [0 .. 10000]]

isSquare :: Int -> Bool
isSquare x = S.member x squareSet

insidePoints :: Int -> Int -> Int -> Int -> Int
insidePoints a b c d =
    (((a+c)*(b+d))
      - g a b
      - g b c
      - g c d
      - g d a
      + 2) `div` 2

countAns :: Int
countAns =
    goA 1 0
  where
    goA !a !acc
        | a > m = acc
        | otherwise = goA (a+1) (goB a 1 acc)

    goB !a !b !acc
        | b > m = acc
        | otherwise = goB a (b+1) (goC a b 1 acc)

    goC !a !b !c !acc
        | c > m = acc
        | otherwise = goC a b (c+1) (goD a b c 1 acc)

    goD !a !b !c !d !acc
        | d > m = acc
        | otherwise =
            let i = insidePoints a b c d
                acc' = if isSquare i then acc + 1 else acc
            in goD a b c (d+1) acc'

main :: IO ()
main = print countAns