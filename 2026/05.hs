-- ghc -O2 -package containers -o 05 05.hs
import qualified Data.Set as S
import Data.List (isPrefixOf)
import Numeric (showOct)

buttons = map (init . tail) (words "[/3] [1->9] [1] [*5] [6] [bksp] [0->8] [oct] [*7]")

press :: String -> Integer -> Integer
press "bksp" v  = if v < 10 then 0 else v `div` 10
press "oct" v   = read (showOct v "")
press ('*':a) v = v * read a
press ('/':a) v = v `div` read a
press b v = case break (== '-') b of
  (a, '-':'>':c) -> read (rep a c (show v))
  _              -> read (if v == 0 then b else show v ++ b)
  where rep a c s@(x:xs) | a `isPrefixOf` s = c ++ rep a c (drop (length a) s)
                         | otherwise        = x : rep a c xs
        rep _ _ []                          = []

step ok s = S.union s (S.fromList [n | v <- S.toList s, b <- buttons, let n = press b v, ok n])
main = do
  putStrLn $ "Part 1: " ++ show (sum (iterate (step (const True)) (S.singleton 0) !! 3))
  putStrLn $ "Part 2: " ++ show (sum (until (\s -> step (<= 9999) s == s) (step (<= 9999)) (S.singleton 0)))