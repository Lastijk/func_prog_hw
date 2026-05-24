module Main where

import Data.Array.Unboxed
import Data.Array.ST
import Control.Monad.ST
import Control.Monad (forM_, when)

md :: Int
md = 1_000_000_007

computeF :: Int -> UArray Int Int
computeF maxN = runSTUArray $ do
  mu      <- newArray (0, maxN) 1     :: ST s (STUArray s Int Int)
  f       <- newArray (1, maxN) 0     :: ST s (STUArray s Int Int)
  visited <- newArray (0, maxN) False :: ST s (STUArray s Int Bool)

  forM_ [2..maxN] $ \p -> do
    v <- readArray visited p
    when (not v) $ do
      forM_ [p, 2*p .. maxN] $ \k -> do
        writeArray visited k True
        muk <- readArray mu k
        writeArray mu k (-muk)
      forM_ [p*p, 2*p*p .. maxN] $ \k ->
        writeArray mu k 0

  forM_ [1..maxN] $ \d -> do
    mud <- readArray mu d
    when (mud /= 0) $
      forM_ [1 .. maxN `div` d] $ \k -> do
        let n       = d * k
            kk      = (k `mod` md) * (k `mod` md) `mod` md
            contrib = (mud * kk `mod` md + md) `mod` md
        old <- readArray f n
        writeArray f n ((old + contrib) `mod` md)

  return f

main :: IO ()
main = do
  let bigN = 10^14 :: Int
      m    = floor (sqrt (fromIntegral bigN :: Double)) :: Int

  putStrLn $ "M = " ++ show m

  let fArr = computeF m

  let go j acc
        | j > m     = acc
        | otherwise =
            let fj   = fArr ! j
                flr  = (bigN `div` (j * j)) `mod` md
                acc' = (acc + fj * flr `mod` md) `mod` md
            in go (j+1) acc'

  putStrLn $ "Ответ: " ++ show (go 1 0)