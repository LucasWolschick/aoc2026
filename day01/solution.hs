import qualified Data.Map.Strict as Map
import qualified Data.List as List
import Data.Ord

count :: Ord a => [a] -> [(a, Int)]
count = Map.toList . Map.fromListWith (+) . map (\x -> (x, 1))

part01 :: [Int] -> Int
part01 input = let  sortedFrequencies = List.sortOn (Down . snd) (count input)
                    top3 = take 3 $ map fst sortedFrequencies
    in product top3 

main :: IO ()
main = interact (show . part01 . map read . words) 
