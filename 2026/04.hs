-- ghc -O2 -o day4 day4.hs
import Data.List (nub, transpose)
cols p = transpose . takeWhile (not . null) . map (take p) . iterate (drop p)
fits s p = all ((<= 1) . length . nub . filter (/= '?')) (cols p s)
cost s = head [p | p <- [1..], fits s p]
main = do
  ls <- filter (not . null) . lines <$> readFile "input/input_4.txt"
  putStrLn $ "Part 1: " ++ show (sum (map cost ls))
  putStrLn $ "Part 2: " ++ show (cost (concat ls))