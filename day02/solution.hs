import Data.List (elemIndex, dropWhileEnd, sortOn)
import Data.Char (isSpace)
import Data.Maybe (fromJust)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

theSequence :: String
theSequence = "roygbv"

pattern :: String
pattern = cycle theSequence 

waypoint :: String -> Char -> Maybe Int
waypoint = flip elemIndex 

solve :: String -> String -> Maybe Int -> Maybe Int
solve _ _ Nothing = Nothing
solve "" _ offset = offset
solve (x:xs) p (Just offset) = solve xs (drop stride p) (Just (offset + stride))
    where stride = (fromJust $ (waypoint (drop 1 p) x)) + 1

part :: Int -> String -> Int
part 1 input = fromJust $ solve input pattern (Just 0)
part 2 input = fromJust $ solve (rewrite input) pattern (Just 0)

-- computes the optimal ordering for a given pattern
template :: [a] -> [a]
template [] = []
template (x:xs) = x:(reverse xs)

-- reorders the program according to the rules
rewrite :: String -> String
rewrite program = sortOn (\x -> elemIndex x key) program
    where key = template theSequence

parse :: String -> String 
parse = trim 

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
