{-# LANGUAGE BangPatterns #-}

import Data.Array.Unboxed
import Data.Array.ST
import Control.Monad
import Control.Monad.ST
import Data.Int

limit :: Int64
limit = 10000000


primesUpTo :: Int -> [Int]
primesUpTo n = 2 : [i | i <- [3,5..n], sieve ! i]
  where
    sieve :: UArray Int Bool
    sieve = runSTUArray $ do
        arr <- newArray (2,n) True
        let r = floor . sqrt $ fromIntegral n
        forM_ [3,5..r] $ \i -> do
            v <- readArray arr i
            when v $
                forM_ [i*i, i*i+2*i .. n] $
                    \j -> writeArray arr j False
        return arr


mValue :: Int64 -> Int64 -> Int64
mValue p q = goP p 0
  where
    goP !pp !best
        | pp * q > limit = best
        | otherwise =
            let bestQ = goQ (pp * q)
                best' = max best bestQ
            in goP (pp * p) best'

    goQ !x
        | x * q > limit = x
        | otherwise     = goQ (x * q)


solve :: Int64
solve = go primes 0
  where
    primes = map fromIntegral $
             primesUpTo (fromIntegral limit)

    go [] !acc = acc
    go (p:ps) !acc =
        go ps (acc + scanQ p ps)

    scanQ !_ [] = 0
    scanQ !p (q:qs)
        | p * q > limit = 0
        | otherwise =
            mValue p q + scanQ p qs

------------------------------------------------------------

main :: IO ()
main = print solve