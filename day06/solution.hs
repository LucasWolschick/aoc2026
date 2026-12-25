import Data.List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe (fromJust, fromMaybe)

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
    { parents :: Map.Map Int Int
    , distances :: Map.Map Int Int
    , visited :: Set.Set Int
    , queue :: [Int]
    } deriving (Show)

startingFrom :: Int -> BfsState
startingFrom s = BfsState { parents = Map.empty, distances = Map.fromList [(s,0)], visited = Set.empty, queue = [s] }

bfs :: Graph -> BfsState -> BfsState
bfs _ state | null (queue state) = state
bfs g state@(BfsState {visited = vs, queue = u:rest}) =
    let adjs = fromMaybe [] (Map.lookup u g)
        unvisited = filter (\v -> not $ Set.member v vs) adjs
        visit state v = BfsState { parents = Map.insert v u (parents state)
                                 , distances = Map.insert v ((fromJust (Map.lookup u (distances state))) + 1) (distances state)
                                 , visited = Set.insert v (visited state)
                                 , queue = (queue state) ++ [v]
                                 }
    in  bfs g (foldl visit (state {queue = rest}) unvisited)

getMaxFromMap :: (Ord v) => Map.Map k v -> Maybe (k, v)
getMaxFromMap m = f Nothing (Map.toList m)
    where   f max [] = max
            f Nothing (x:xs) = f (Just x) xs
            f (Just max) (x:xs)
                | (snd x) > (snd max) = f (Just x) xs
                | otherwise = f (Just max) xs

-- returns node and distance
furthestNode :: Graph -> Int -> (Int, Int)
furthestNode graph s =
    let ds = distances (bfs graph (startingFrom s))
    in  fromJust (getMaxFromMap ds)

-- returns two nodes which give the diameter of the graph
findDiameter graph =
    let val = (Map.keys graph) !! 0
        a = furthestNode graph val
        b = furthestNode graph (fst a)
    in  ((fst a), (fst b))

-- hmmm... in hindsight just looking for the nodes with degree 2
-- would have been easier ;_;
findCorners :: Graph -> [Int]
findCorners graph = Map.keys $ Map.filter ((==2) . length) graph

-- finds the center of the square grid (it's the square equidistant from all
-- corners and its distance from the corners
findCenter :: Graph -> [(Int, Int)]
findCenter graph =
    let corners = findCorners graph
        ds = map (\corner -> Set.fromList $ Map.toList $ distances $ bfs graph (startingFrom corner)) corners 
    in  Set.toList $ foldl1 Set.intersection ds

-- parsing and answers
part :: Int -> Graph -> Int
part 1 input = fst $ (findCenter input) !! 0
part 2 input = 0 

fromEdges :: [(Int,Int)] -> Graph
fromEdges edges = f $ nub (edges ++ (map (\(a,b) -> (b,a)) edges))
    where f edges = Map.fromListWith (++) $ map (\(a,b) -> (a,b:[])) edges

parseEntry :: String -> [(Int,Int)]
parseEntry entry =
    let (lhs,rhs) = splitAt (fromJust ('-' `elemIndex` entry)) entry
        lhsNums = parseList lhs
        rhsNums = parseList (drop 1 rhs)
    in  [(l,r) | l <- lhsNums, r <- rhsNums]
    where parseList str = read ("[" ++ str ++ "]") :: [Int]

parse :: String -> Graph 
parse input = fromEdges $ concat $ map parseEntry (words input)

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
