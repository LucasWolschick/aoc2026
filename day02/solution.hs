import Data.List (elemIndex, dropWhileEnd)
import Data.Char (isSpace)
import Data.Maybe (fromJust)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

pattern :: String
pattern = cycle "roygbv"

waypoint :: String -> Char -> Maybe Int
waypoint = flip elemIndex 

solve :: String -> String -> Maybe Int -> Maybe Int
solve _ _ Nothing = Nothing
solve "" _ offset = offset
solve (x:xs) p (Just offset) = solve xs (drop stride p) (Just (offset + stride))
    where stride = (fromJust $ (waypoint (drop 1 p) x)) + 1

part :: Int -> String -> Int
part 1 input = fromJust $ solve input pattern (Just 0)

parse :: String -> String 
parse = trim 

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    -- putStrLn $ "Part 2: " ++ (show $ part 2 input)
