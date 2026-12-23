import qualified Data.Map.Strict as Map
import qualified Data.List as List
import Data.Ord

count :: Ord a => [a] -> [(a, Int)]
count = Map.toList . Map.fromListWith (+) . map (\x -> (x, 1))

sortedHistogram :: Ord a => [a] -> [(a, Int)]
sortedHistogram = List.sortOn (Down . snd) . count

part :: Int -> [Int] -> Int
part 1 input = product $ take 3 $ map fst $ sortedHistogram input
part 2 input = product $ take 3 $ reverse $ map fst $ sortedHistogram input

parse :: String -> [Int]
parse = map read . words

main :: IO ()
main = do 
    input <- fmap parse getContents
    putStrLn $ "Part 1: " ++ (show $ part 1 input)
    putStrLn $ "Part 2: " ++ (show $ part 2 input)
