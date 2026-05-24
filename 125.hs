module Main where

import qualified Data.Set as Set

isPalindrome :: Int -> Bool
isPalindrome n = s == reverse s
  where s = show n

allPalindromicSums :: Int -> [Int]
allPalindromicSums limit = Set.toList $ go 1 Set.empty
  where
    go a acc
      | a * a >= limit = acc
      | otherwise = go (a+1) (expand a (a+1) (a*a) acc)

    expand a b runSum acc
      | runSum >= limit = acc
      | otherwise =
          let runSum' = runSum + b*b
          in if runSum' < limit && runSum' > 0
             then expand a (b+1) runSum'
                    (if isPalindrome runSum' then Set.insert runSum' acc else acc)
             else expand a (b+1) runSum' acc

main :: IO ()
main = do
  let limit  = 10^8
      pals   = allPalindromicSums limit
      answer = sum pals
  putStrLn $ "Палиндромов: " ++ show (length pals)
  putStrLn $ "Ответ: "       ++ show answer