{-# LANGUAGE BangPatterns #-}

import Data.Array.IO
import Data.Array.Unboxed
import Data.Bits
import Control.Monad
import Data.Int

limit :: Int
limit = 100000000


vpFact :: Int -> Int -> Int
vpFact p n = go p 0
  where
    go !pk !acc
        | pk > n   = acc
        | otherwise =
            go (pk * p) (acc + n `div` pk)


sPrimePower :: Int -> Int -> Int
sPrimePower p a = bs 1 (p * a)
  where
    bs !l !r
        | l == r = l
        | otherwise =
            let m = (l + r) `div` 2
            in if vpFact p m >= a
               then bs l m
               else bs (m + 1) r

buildSPF :: IO (IOUArray Int Int)
buildSPF = do
    spf <- newArray (0, limit) 0 :: IO (IOUArray Int Int)

    forM_ [2..limit] $ \i -> do
        x <- readArray spf i
        when (x == 0) $ do
            writeArray spf i i
            let loop !j
                    | j > limit = return ()
                    | otherwise = do
                        y <- readArray spf j
                        when (y == 0) $
                            writeArray spf j i
                        loop (j + i)
            loop (i + i)

    return spf


factorize :: IOUArray Int Int -> Int -> IO [(Int,Int)]
factorize spf n = go n []
  where
    go 1 acc = return acc
    go x acc = do
        p <- readArray spf x
        let (!cnt,!rest) = peel x p 0
        go rest ((p,cnt):acc)

    peel !x !p !c
        | x `mod` p /= 0 = (c,x)
        | otherwise      = peel (x `div` p) p (c+1)


sValue :: IOUArray Int Int -> Int -> IO Int
sValue spf n = do
    fs <- factorize spf n
    return $
        maximum [sPrimePower p a | (p,a) <- fs]


main :: IO ()
main = do
    spf <- buildSPF

    let loop !i !acc
            | i > limit = return acc
            | otherwise = do
                s <- sValue spf i
                loop (i + 1) (acc + fromIntegral s)

    ans <- loop 2 0
    print (ans :: Int64)