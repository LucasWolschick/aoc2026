import Data.List
import Numeric (showOct, readOct)
import Data.Char (intToDigit)
import qualified Data.Set as Set
import Data.Maybe (catMaybes)

data Key
    = Append Integer
    | Multiply Integer
    | Divide Integer
    | Replace Integer Integer
    | ToOctal
    | Backspace
    deriving (Show, Eq)

step :: Integer -> Key -> Integer
step state (Append x) = state*10 + x
step state (Multiply x) = state * x
step state (Divide x) = state `div` x
step state (Replace a b) = read (map f (show state))
    where f x
            | (intToDigit (fromIntegral a)) == x = (intToDigit (fromIntegral b))
            | otherwise = x 
step state ToOctal = read (showOct state "")
step state Backspace = state `div` 10

stepS :: Integer -> Key -> Maybe Integer
stepS state key
    | val <= 9999 = Just val
    | otherwise = Nothing 
    where val = step state key

pets :: Integer -> Key -> [Integer]
pets state (Append x) = if (state `rem` 10) == x then [state `div` 10] else []
pets state (Multiply x) = if (state `rem` x) == 0 then [state `div` x] else []
pets state (Divide x) = if (state * x) <= (9999) then [s+state*x | s <- [0..(x -1)], s+state*x <= 9999] else []
pets state (Replace a b) = if db `elem` (show state) then [read (map f (show state))] else []
    where   da = intToDigit (fromIntegral a)
            db = intToDigit (fromIntegral b)
            f x = if x == db then da else x
pets state (ToOctal) = case readOct (show state) of
    [(x, "")] -> [x]
    _ -> []
pets state Backspace = pets state (Divide 10)

process :: [Key] -> Integer
process keys = foldl step 0 keys

search :: [Key] -> Set.Set Integer -> Set.Set Integer -> Set.Set Integer
search keys seen current
  | null current = seen
  | otherwise =
    let frontier = Set.fromList $ catMaybes $ concat $ map (\n -> [stepS n k | k <- keys]) $ Set.toList current
        newCurrent = Set.difference frontier seen
        newSeen = Set.union newCurrent seen
    in search keys newSeen newCurrent

part :: Int -> [Key] -> Integer
part 1 input = sum $ Set.fromList $ map process $ [[a,b,c] | a <- input, b <- input, c <- input]  
part 2 input = sum $ search input (Set.fromList [0]) (Set.fromList [0]) 

parseKey :: String -> Key
parseKey "[oct]" = ToOctal
parseKey "[bksp]" = Backspace
parseKey key =
    let literal = (take ((length key) - 2) (drop 1 key))
    in  case literal of
        ('*':rest) -> Multiply (read rest)
        ('/':rest) -> Divide (read rest)
        _ -> if "->" `isInfixOf` literal
             then Replace (read $ (literal !! 0):[]) (read $ (literal !! 3):[])
             else Append (read literal)

parse :: String -> [Key] 
parse input = map parseKey $ words input

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
