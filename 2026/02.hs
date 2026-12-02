-- ghc -O2 -o day2 day2.hs
import Data.List (elemIndex, unfoldr)
import Data.Maybe (fromJust, listToMaybe)
d a b = (b - a - 1) `mod` 6 + 1
main = do
  p <- map (fromJust . (`elemIndex` "roygbv")) . filter (`elem` "roygbv") <$> readFile "input/input_2.txt"
  putStrLn $ "Part 1: " ++ show (sum (zipWith d (0:p) p))
  let step (pos, cs) = listToMaybe [ (d pos t, (t, [c - fromEnum (i == t) | (i, c) <- zip [0..] cs]))
                                   | k <- [0..5], let t = (pos - k) `mod` 6, cs !! t > 0 ]
  putStrLn $ "Part 2: " ++ show (sum (unfoldr step (0, [length (filter (== i) p) | i <- [0..5]])))