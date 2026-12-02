-- ghc -O2 -o day1 day1.hs
import Data.List
main = do
  f <- map head . sortOn length . group . sort . map read . lines <$> readFile "input/input_1.txt"
  putStrLn $ "Part 1: " ++ show (product (take 3 (reverse f)) :: Integer)
  putStrLn $ "Part 2: " ++ show (product (take 3 f) :: Integer)