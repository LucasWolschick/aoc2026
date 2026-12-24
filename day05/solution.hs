import Data.List
import Numeric (showOct)
import Data.Char (intToDigit)
import qualified Data.Set as Set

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

process :: [Key] -> Integer
process keys = foldl step 0 keys

part :: Int -> [Key] -> Integer
part 1 input = sum $ Set.fromList $ map process $ [[a,b,c] | a <- input, b <- input, c <- input]  
part 2 input = 0 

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
