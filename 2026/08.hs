-- ghc -O2 -o 08 08.hs
seed :: String
seed = "wsgmctdp"

-- step n copies 2n - 2 - j
-- step n writes [10 + (n - 1) n / 2, 10 + n(n + 1) / 2)
letter :: Int -> Char
letter p
  | p < l0    = seed !! p
  | otherwise = letter (2 * n - 2 - (p - l0 - (n - 1) * n `div` 2))
  where l0 = length seed
        n  = until (\k -> l0 + k * (k + 1) `div` 2 > p) (+ 1) (max 0 (isqrt (2 * (p - l0)) - 1))
        isqrt = floor . sqrt . (fromIntegral :: Int -> Double)

password :: Int -> String
password start = map letter [start - 1 .. start + 14]

main = do
  putStrLn $ "Part 1: " ++ password 1568
  putStrLn $ "Part 2: " ++ password (1568 + 100000000000000)