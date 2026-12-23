import Data.List (dropWhileEnd)
import Data.Char (isSpace)

type Chart = [[Bool]]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

get :: Chart -> Int -> Int -> Bool
get chart x y = (0 <= y && y < length chart) && (0 <= x && x < length (chart !! y)) && (chart !! y !! x)

allNaughts :: Chart -> [(Int, Int)]
allNaughts chart = reverse $ inner chart 0 0 []
    where   inner [] _ _ squares = squares
            inner ([]:rows) x y squares = inner rows 0 (y + 1) squares
            inner ((True:cols):rows) x y squares = inner (cols:rows) (x + 1) y ((x,y):squares)
            inner ((_:cols):rows) x y squares = inner (cols:rows) (x + 1) y squares

type CandidatePredicate = (Int, Int) -> (Int, Int) -> Bool

countSquares :: CandidatePredicate -> Chart -> (Int, Int) -> Int
countSquares isCandidate chart (x, y) = length $ filter (\(i,j) -> (isCandidate (x, y) (i,j)) && let dx = i - x; dy = j - y in (and $ map (\(u,v) -> get chart u v) [(x,y),(x+dx,y+dy),(x+dx-dy,y+dy+dx),(x-dy,y+dx)])) $ allNaughts chart

countAllSquares :: CandidatePredicate -> Chart -> Int
countAllSquares pred chart = sum $ map (countSquares pred chart) (allNaughts chart) 

isAlignedCandidate :: CandidatePredicate 
isAlignedCandidate (x, y) (i, j) = j == y && i > x

isRotatedCandidate :: CandidatePredicate 
isRotatedCandidate (x, y) (i, j) = j >= y && i > x


part :: Int -> Chart -> Int
part 1 input = countAllSquares isAlignedCandidate input 
part 2 input = countAllSquares isRotatedCandidate input

parse :: String -> Chart 
parse input = [[x == '#' | x <- line] | line <- lines (trim input)]

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
