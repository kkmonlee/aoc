-- ghc -O2 -package containers -o 12 12.hs
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data Side = U | R | D | L deriving (Eq, Ord, Show, Enum, Bounded)
type Table = M.Map (Side, Side) Int
type Room  = (Char, [String], [String])

sides :: [Side]
sides = [minBound .. maxBound]

opposite :: Side -> Side
opposite U = D
opposite D = U
opposite L = R
opposite R = L

step :: Side -> (Int, Int)
step U = (-1, 0)
step D = (1, 0)
step L = (0, -1)
step R = (0, 1)

doorway :: Int -> Side -> (Int, Int)
doorway n U = (0, n `div` 2)
doorway n R = (n `div` 2, n - 1)
doorway n D = (n - 1, n `div` 2)
doorway n L = (n `div` 2, 0)

parseRooms :: String -> [Room]
parseRooms = rooms . blocks . lines
  where
    rooms ([header] : template : mundane : rest) = (header !! 6, template, mundane) : rooms rest
    rooms _                                      = []
    blocks [] = []
    blocks ls = let (block, rest) = break null ls in block : blocks (dropWhile null rest)

-- shortest distance from start to every reachable node
shortest :: Ord p => (p -> [(p, Int)]) -> p -> M.Map p Int
shortest next start = go (S.singleton (0, start)) (M.singleton start 0)
  where
    go frontier dist = case S.minView frontier of
      Nothing -> dist
      Just ((d, u), rest)
        | d > dist M.! u -> go rest dist
        | otherwise ->
            let better = [(v, d + w) | (v, w) <- next u, maybe True (d + w <) (M.lookup v dist)]
            in go (foldr (\(v, e) -> S.insert (e, v)) rest better) (M.union (M.fromListWith min better) dist)

-- shortest steps between each pair of a room's four doorways
doorTable :: Ord p => (Side -> p) -> (p -> [(p, Int)]) -> Table
doorTable door next = M.fromList
  [((a, b), d) | a <- sides, let dist = shortest next (door a), b <- sides, a /= b, Just d <- [M.lookup (door b) dist]]

-- level 0
mundaneTable :: [String] -> Table
mundaneTable grid = doorTable (doorway n) next
  where
    n = length grid
    open (r, c) = r >= 0 && r < n && c >= 0 && c < n && grid !! r !! c == '.'
    next (r, c) = [(p, 1) | s <- sides, let (dr, dc) = step s, let p = (r + dr, c + dc), open p]

-- level k
expandedTable :: M.Map Char Table -> [String] -> Table
expandedTable below template = doorTable port next
  where
    n = length template
    port s = let (r, c) = doorway n s in (r, c, s)
    across (r, c, s) = [((r, c, t), w) | t <- sides, t /= s, Just w <- [M.lookup (s, t) (below M.! (template !! r !! c))]]
    through (r, c, s) = [((r', c', opposite s), 1) | let (dr, dc) = step s, let (r', c') = (r + dr, c + dc),
                                                     r' >= 0, r' < n, c' >= 0, c' < n]
    next p = across p ++ through p

onlyMiddleDoorways :: M.Map Char Table -> [String] -> Bool
onlyMiddleDoorways below template = and
  [not (leadsAnywhere s (template !! r !! c)) | s <- sides, (r, c) <- edge s, (r, c) /= doorway n s]
  where
    n = length template
    edge U = [(0, i) | i <- [0 .. n - 1]]
    edge D = [(n - 1, i) | i <- [0 .. n - 1]]
    edge L = [(i, 0) | i <- [0 .. n - 1]]
    edge R = [(i, n - 1) | i <- [0 .. n - 1]]
    leadsAnywhere s room = any (\t -> M.member (s, t) (below M.! room)) sides

nextLevel :: [Room] -> M.Map Char Table -> M.Map Char Table
nextLevel rooms below
  | and [onlyMiddleDoorways below t | (_, t, _) <- rooms] = M.fromList [(name, expandedTable below t) | (name, t, _) <- rooms]
  | otherwise = error "off-centre doorway leads somewhere"

main :: IO ()
main = do
  rooms <- parseRooms <$> readFile "input/input_12.txt"
  let level0 = M.fromList [(name, mundaneTable m) | (name, _, m) <- rooms]
      top    = iterate (nextLevel rooms) level0 !! 9
  putStrLn $ "Part 1: " ++ show (top M.! 'T' M.! (L, R))