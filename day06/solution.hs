import Data.List
import Data.Map qualified as Map
import Data.Maybe (fromJust, fromMaybe)
import Data.Set qualified as Set

type Graph = Map.Map Int [Int]

-- part 1: the center of the grid
-- the plan:
--      GIVEN that the graph is a complete square grid with odd side length;
--      pick any node `l', then do a BFS
--      call `m' the furthest node from `l'
--      do another BFS starting from `m'
--      call `n' the furthest node from `m'
--      the center is the *single* node that's equidistant from `m' and `n'.

data BfsState = BfsState
  { parents :: Map.Map Int Int,
    distances :: Map.Map Int Int,
    visited :: Set.Set Int,
    queue :: [Int]
  }
  deriving (Show)

startingFrom :: Int -> BfsState
startingFrom s =
  BfsState
    { parents = Map.empty,
      distances = Map.fromList [(s, 0)],
      visited = Set.fromList [s],
      queue = [s]
    }

startingFroms :: [Int] -> BfsState
startingFroms xs =
  BfsState
    { parents = Map.empty,
      distances = Map.fromList $ map (\v -> (v, 0)) xs,
      visited = Set.fromList xs,
      queue = xs
    }

bfs :: Graph -> BfsState -> BfsState
bfs _ state | null (queue state) = state
bfs g state@(BfsState {visited = vs, queue = u : rest}) =
  let adjs = fromMaybe [] (Map.lookup u g)
      unvisited = filter (\v -> not $ Set.member v vs) adjs
      visit state v =
        BfsState
          { parents = Map.insert v u (parents state),
            distances = Map.insert v ((fromJust (Map.lookup u (distances state))) + 1) (distances state),
            visited = Set.insert v (visited state),
            queue = (queue state) ++ [v]
          }
   in bfs g (foldl visit (state {queue = rest}) unvisited)

getMaxFromMap :: (Ord v) => Map.Map k v -> Maybe (k, v)
getMaxFromMap m = f Nothing (Map.toList m)
  where
    f max [] = max
    f Nothing (x : xs) = f (Just x) xs
    f (Just max) (x : xs)
      | (snd x) > (snd max) = f (Just x) xs
      | otherwise = f (Just max) xs

-- returns node and distance
furthestNode :: Graph -> Int -> (Int, Int)
furthestNode graph s =
  let ds = distances (bfs graph (startingFrom s))
   in fromJust (getMaxFromMap ds)

-- returns two nodes which give the diameter of the graph
findDiameter graph =
  let val = (Map.keys graph) !! 0
      a = furthestNode graph val
      b = furthestNode graph (fst a)
   in ((fst a), (fst b))

-- hmmm... in hindsight just looking for the nodes with degree 2
-- would have been easier ;_;
findCorners :: Graph -> [Int]
findCorners graph = Map.keys $ Map.filter ((== 2) . length) graph

-- finds the center of the square grid (it's the square equidistant from all
-- corners) and its distance from the corners
findCenter :: Graph -> [(Int, Int)]
findCenter graph =
  let corners = findCorners graph
      ds = map (\corner -> Set.fromList $ Map.toList $ distances $ bfs graph (startingFrom corner)) corners
   in Set.toList $ foldl1 Set.intersection ds

-- ##################################
-- ## Part 2: the coordinates of 2026
-- ##

data Coord = Coord Int Int deriving (Show)

-- the plan:
-- ## Assemble the coordinate space
-- 1. find three adjacent corners of the graph in sequence: A, B and C
-- 2. find the minimal path from A to B
-- 3. run a BFS with initial queue = all nodes in sequence from A to B
-- 4. set x(node) = distance in the BFS
-- 5. do the same for the minimal path from B to C, set y(node) instead

-- returns the distance between two vertices on the graph
distanceTo :: Graph -> Int -> Int -> Int
distanceTo graph u v = (distances $ bfs graph (startingFrom v)) Map.! u

shortestPathTo :: Graph -> Int -> Int -> [Int]
shortestPathTo graph from to =
  let result = bfs graph (startingFrom to)
      walk :: Maybe Int -> [Int] -> [Int]
      walk Nothing path = path
      walk (Just node) path = walk (Map.lookup node (parents result)) (node : path)
   in walk (Just from) []

type Coords = (Map.Map Int Int, Map.Map Int Int)

makeCoords :: Graph -> Coords
makeCoords graph =
  let (b : otherCorners) = findCorners graph
      [a, c] = map fst $ take 2 $ sortOn snd $ map (\other -> (other, distanceTo graph other b)) otherCorners
      baPath = shortestPathTo graph b a
      baPathBfs = bfs graph (startingFroms baPath)
      bcPath = shortestPathTo graph b c
      bcPathBfs = bfs graph (startingFroms bcPath)
   in (distances baPathBfs, distances bcPathBfs)

lookupCoords :: Coords -> Int -> Coord
lookupCoords coords node = Coord (fst coords Map.! node) (snd coords Map.! node)

-- ## Change the base to the one determined by the three given coordinates and get the result
-- We know the three points P0, P1 and P2 in both coordinate systems (given - B1, and ours - B2)
-- We know the target point's coordinate in B2 only and we want to know it in B1
-- Let u = P0P1, v = P0P2 and w = P0P3 (we wanna find out w)
-- Let {u, v} be the basis B. Then w = m*u + n*v, for some m, n in the basis B.
-- w = m*u + n*v -> we can solve for m,n in B2 since we have all coordinates.
-- Then, change base from B2 to B1
-- w' = m*u' + n*v'
-- => P3' - P0' = m*(P1' - P0') + n*(P2' - P0')
-- add P0' to both sides
-- => P3' = m*(P1' - P0') + n*(P2' - P0') + P0'
-- we know P0', P1', P2', m and n, so finding P3 is trivial.
-- Jesus.

type Vector2 = (Double, Double)

findPointCoordinates :: Graph -> [(Int, Coord)] -> Coords -> Int -> Coord
findPointCoordinates graph [(i0, p0b1), (i1, p1b1), (i2, p2b1)] coords i3 =
  let p0b2 = lookupCoords coords i0
      p1b2 = lookupCoords coords i1
      p2b2 = lookupCoords coords i2
      p3b2 = lookupCoords coords i3
      u = (toVector p1b2) `subVector` (toVector p0b2)
      v = (toVector p2b2) `subVector` (toVector p0b2)
      w = (toVector p3b2) `subVector` (toVector p0b2)
      (m, n) = solveChangeOfBase w u v
      p3b1 =
        (toVector p0b1)
          `addVector` ( mulVector
                          m
                          ((toVector p1b1) `subVector` (toVector p0b1))
                      )
          `addVector` ( mulVector
                          n
                          ((toVector p2b1) `subVector` (toVector p0b1))
                      )
   in Coord (round $ fst p3b1) (round $ snd p3b1)

toVector :: Coord -> Vector2
toVector (Coord x y) = (fromIntegral x, fromIntegral y)

addVector :: Vector2 -> Vector2 -> Vector2
addVector (a, b) (c, d) = (a + c, b + d)

mulVector :: Double -> Vector2 -> Vector2
mulVector k (a, b) = (k * a, k * b)

subVector :: Vector2 -> Vector2 -> Vector2
subVector u v = u `addVector` (mulVector (-1) v)

-- takes w, u and v and solves m,n in w = m*u + n*v
-- u and v must be non-collinear
solveChangeOfBase :: Vector2 -> Vector2 -> Vector2 -> (Double, Double)
solveChangeOfBase w u v =
  let (w0, w1) = w
      (u0, u1) = u
      (v0, v1) = v
      det = v1 * u0 - u1 * v0
   in ( (w0 * v1 - w1 * v0) / det,
        (u0 * w1 - u1 * w0) / det
      )

-- ######################
-- ## Parsing and answers
-- ##

part1 :: Graph -> Int
part1 input = fst $ (findCenter input) !! 0

part2 :: Graph -> [Coord] -> Int -> Coord
part2 graph [c1, c2, c3] target =
  let coords = makeCoords graph
   in findPointCoordinates graph [(1, c1), (2, c2), (3, c3)] coords target

fromEdges :: [(Int, Int)] -> Graph
fromEdges edges = f $ nub (edges ++ (map (\(a, b) -> (b, a)) edges))
  where
    f edges = Map.fromListWith (++) $ map (\(a, b) -> (a, b : [])) edges

parseList :: String -> [Int]
parseList str = read ("[" ++ str ++ "]")

parseEntry :: String -> [(Int, Int)]
parseEntry entry =
  let (lhs, rhs) = splitAt (fromJust ('-' `elemIndex` entry)) entry
      lhsNums = parseList lhs
      rhsNums = parseList (drop 1 rhs)
   in [(l, r) | l <- lhsNums, r <- rhsNums]

-- Thanks, https://gist.github.com/kevinadi/da8fbd30b3e03300ce56
splitStr :: (Eq a) => [a] -> [a] -> [[a]]
splitStr sub str = split' sub str [] []
  where
    split' _ [] subacc acc = reverse (reverse subacc : acc)
    split' sub str subacc acc
      | sub `isPrefixOf` str = split' sub (drop (length sub) str) [] (reverse subacc : acc)
      | otherwise = split' sub (tail str) (head str : subacc) acc

parseSpec :: String -> ([Coord], Int)
parseSpec input =
  let ls = lines input
      coords = map (\s -> let args = parseList s in Coord (args !! 0) (args !! 1)) $ init ls
      target = read (last ls)
   in (coords, target)

parse :: String -> (Graph, [Coord], Int)
parse input =
  let parts = splitStr "\n\n" input
      edges = concat $ map parseEntry (words (parts !! 0))
      graph = fromEdges edges
      (positions, target) = parseSpec (parts !! 1)
   in (graph, positions, target)

main :: IO ()
main = do
  input <- fmap parse getContents
  let (graph, positions, target) = input
  putStrLn $ "Part 1: " ++ (show $ part1 graph)
  putStrLn $ "Part 2: " ++ (show $ part2 graph positions target)
