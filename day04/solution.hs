import Data.List (dropWhileEnd)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

trimBlanks :: String -> String
trimBlanks = dropWhileEnd (=='?') . dropWhile (=='?') 

patternSize :: String -> Int
patternSize word =
    let w = trimBlanks word
    in  if (length w) == 0 
        then 1 -- a word composed solely of ? can be filled with any character
        else findPatternSize 1 w 

findPatternSize :: Int -> String -> Int 
findPatternSize len word
    | len > (length word) = undefined -- unreachable
    | checkPatternWithLengthFits len word = len
    | otherwise = findPatternSize (len + 1) word

-- a pattern fits iff there are no conflicts between the constraints collapsed
-- to the integers modulo L (where L is the pattern size)
checkPatternWithLengthFits :: Int -> String -> Bool
checkPatternWithLengthFits l word =
    let enumerated = zip (cycle [0..(l - 1)]) $ map (:[]) word
        blanksRemoved = map (\(pos,constraints) -> (pos,(filter (/= '?') constraints))) enumerated
        constraints = Map.fromListWith (++) blanksRemoved 
        conflictSets = Map.toList (Map.map (\v -> Set.fromList v) constraints)
        conflicts = filter (\x -> length (snd x) > 1) conflictSets
    in  (length conflicts) == 0 

part :: Int -> [String] -> Int
part 1 input = sum $ map patternSize input 
part 2 input = patternSize (foldr (++) "" input) 

parse :: String -> [String] 
parse = words 

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
