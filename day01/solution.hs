import qualified Data.Map as Map
import qualified Data.List as List

count :: Ord a => [a] -> [(a, Int)]
count = Map.toList . foldl' (\acc x -> Map.insertWith (+) x 1 acc) Map.empty

part01 :: [Int] -> Int
part01 input = let  sortedFrequencies = List.sortOn (negate . snd) (count input)
                    top3 = take 3 $ map fst sortedFrequencies
    in product top3 

main :: IO ()
main = interact (show . part01 . map read . words) 
