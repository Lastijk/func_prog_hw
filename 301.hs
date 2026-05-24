module Main where

import Data.Array

solve :: Int
solve = table ! (30, True, 0) - 1
  where
    bitOf pos = if pos == 30 then 1 else 0

    table :: Array (Int, Bool, Int) Int
    table = array bounds [ ((pos,tight,prev), f pos tight prev)
                         | pos   <- [-1..30]
                         , tight <- [False,True]
                         , prev  <- [0,1]
                         ]
      where
        bounds = ((-1,False,0),(30,True,1))

    f (-1) _ _ = 1
    f pos tight prev =
      let hi = if tight then bitOf pos else 1
      in sum [ table ! (pos-1, tight && d == hi, d)
             | d <- [0..hi]
             , not (prev == 1 && d == 1)
             ]

main :: IO ()
main = do
  putStrLn $ "Ответ: " ++ show solve