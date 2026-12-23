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

countSquares :: Chart -> (Int, Int) -> Int
countSquares chart (x, y) = length $ filter (\(i,j) -> j == y && i > x && let diff = i - x in (and $ map (\(u,v) -> get chart u v) [(x,y),(x,y+diff),(x+diff,y+diff),(x+diff,y)])) $ allNaughts chart

countAllSquares :: Chart -> Int
countAllSquares chart = sum $ map (countSquares chart) (allNaughts chart) 

part :: Int -> Chart -> Int
part 1 input = countAllSquares (parse input) 
part 2 input = 0 

parse :: String -> Chart 
parse input = [[x == '#' | x <- line] | line <- lines (trim input)]

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
