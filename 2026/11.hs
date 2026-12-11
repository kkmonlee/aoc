-- ghc -O2 -o 11 11.hs
import Data.List (sort)

data Op   = Add Integer | Sub Integer
data Cond = Always | Below Integer | Above Integer
type Range = (Integer, Integer)

parse :: String -> (Op, Cond)
parse line = (op instr, cond rest)
  where
    (instr, rest) = break (== "if") (words line)
    op ["acc", "=", "acc", "+", x] = Add (read x)
    op ["acc", "=", x, "-", "acc"] = Sub (read x)
    cond []                        = Always
    cond ["if", "acc", "<", y]     = Below (read y)
    cond ["if", "acc", ">", y]     = Above (read y)

-- forwards
run :: Integer -> (Op, Cond) -> Integer
run acc (op, c) | holds c   = apply op
                | otherwise = acc
  where
    holds Always    = True
    holds (Below y) = acc < y
    holds (Above y) = acc > y
    apply (Add x)   = acc + x
    apply (Sub x)   = x - acc

-- backwards
back :: (Op, Cond) -> [Range] -> [Range]
back (op, c) after = merge (concatMap (clip (runs c) . undo op) after ++ concatMap (clip (skips c)) after)
  where
    undo (Add x) (a, b) = (a - x, b - x)
    undo (Sub x) (a, b) = (x - b, x - a)
    runs Always     = (-far, far)
    runs (Below y)  = (-far, y - 1)
    runs (Above y)  = (y + 1, far)
    skips Always    = (1, 0)
    skips (Below y) = (y, far)
    skips (Above y) = (-far, y)
    clip (lo, hi) (a, b) = [(max a lo, min b hi) | max a lo <= min b hi]
    far = 10 ^ 30

merge :: [Range] -> [Range]
merge = go . sort
  where
    go ((a, b) : (c, d) : rest) | c <= b + 1 = go ((a, max b d) : rest)
    go (r : rest)                            = r : go rest
    go []                                    = []

main :: IO ()
main = do
  prog <- map parse . filter (not . null) . lines <$> readFile "input/input_11.txt"
  putStrLn $ "Part 1: " ++ show (foldl run 2026 prog)
  putStrLn $ "Part 2: " ++ show (sum [b - a + 1 | (a, b) <- foldr back [(2026, 2026)] prog]) 