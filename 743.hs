{-# LANGUAGE BangPatterns #-}

module Main where

modulo :: Integer
modulo = 1000000007

k :: Integer
k = 100000000

powMod :: Integer -> Integer -> Integer
powMod _ 0 = 1
powMod a n
    | even n    = let t = powMod a (n `div` 2)
                  in (t * t) `mod` modulo
    | otherwise = (a * powMod a (n - 1)) `mod` modulo

factMod :: Integer -> Integer
factMod n = go 1 1
  where
    go !i !acc
        | i > n     = acc
        | otherwise = go (i + 1) ((acc * i) `mod` modulo)

solve :: Integer
solve =
    let a  = powMod 2 k
        d  = (a * a - 4) `mod` modulo

        loop !i !d0 !d1
            | i == k   = d1
            | otherwise =
                let t1 =
                        (((2*i + 1) `mod` modulo)
                            * a `mod` modulo
                            * d1) `mod` modulo

                    t2 =
                        ((i * i) `mod` modulo
                            * d `mod` modulo
                            * d0) `mod` modulo

                    d2 = (t1 - t2 + modulo) `mod` modulo
                in loop (i + 1) d1 d2

        dn = loop 1 1 a

        factK = factMod k
        invFactK = powMod factK (modulo - 2)

    in (dn * invFactK) `mod` modulo

main :: IO ()
main = print solve