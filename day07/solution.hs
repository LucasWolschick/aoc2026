import Data.List
import Data.Map qualified as Map
import Data.Maybe

data Vector2 = Vector2 Double Double deriving (Show)

addVector :: Vector2 -> Vector2 -> Vector2
addVector (Vector2 a b) (Vector2 c d) = Vector2 (a + c) (b + d)

mulVector :: Double -> Vector2 -> Vector2
mulVector k (Vector2 a b) = Vector2 (k * a) (k * b)

-- "<thing> is <location>"
data Spec = Spec {thing :: String, location :: LocationSpec} deriving (Show)

data LocationSpec
  = Absolute Vector2 -- "<thing> is at <integer>,<integer>""
  | RelativeTo Vector2 String -- "<thing> is (+|-)<integer>,(+|-)<integer> from <thing>"
  | Halfway String String -- "<thing> is between <thing> and <thing>"
  deriving (Show)

-- #########
-- # part 1
-- #

solve :: [Spec] -> String -> Vector2
solve input target =
  let stuff = Map.fromList $ map (\x -> (thing x, location x)) input
      getLocation x = stuff Map.! x
      f :: LocationSpec -> Vector2
      f (Absolute v) = v
      f (RelativeTo v w) = v `addVector` f (getLocation w)
      f (Halfway a b) = (0.5 `mulVector` f (getLocation a)) `addVector` (0.5 `mulVector` f (getLocation b))
   in f (getLocation target)

-- #########
-- # part 2
-- #

-- in part 2, not all places have anchors!
-- there are a few entries which only appear on the right-hand side
-- we assume that all specs are self-consistent, so it means that we'll need to handle these uncertainties
-- until we can deduce what's their actual places on the board

-- non-deterministic version of solve
data Place
  = Literal Vector2
  | Variable String
  | Sum Place Place
  | Product Double Place
  deriving (Show)

solve' :: [Spec] -> String -> Place
solve' input target =
  let stuff = Map.fromList $ map (\x -> (thing x, location x)) input
      query :: String -> Place
      query key = case Map.lookup key stuff of
        Just place -> compile place
        Nothing -> Variable key

      compile :: LocationSpec -> Place
      compile (Absolute v) = Literal v
      compile (RelativeTo d ref) = Sum (Literal d) (query ref)
      compile (Halfway a b) = Product 0.5 (Sum (query a) (query b))

      simplify :: Place -> Place
      simplify s@(Sum a b) = case (simplify a, simplify b) of
        (Literal a, Literal b) -> Literal (addVector a b)
        _ -> s
      simplify m@(Product k v) = case simplify v of
        Literal a -> Literal (mulVector k a)
        _ -> m
      simplify p = p
   in simplify $ query target

-- #########
-- # parsing
-- #

parseRule :: String -> Spec
parseRule src =
  let (thing, src') = splitOnSpace src
      src'' = eatIs src'
      location = parseLocation src''
   in Spec {thing = thing, location = location}

splitOnSpace :: String -> (String, String)
splitOnSpace src = splitOn src ' '

splitOn :: String -> Char -> (String, String)
splitOn src sep =
  let end = fromJust $ sep `elemIndex` src
   in (take end src, drop (end + 1) src)

eatIs :: String -> String
eatIs src
  | "is " `isPrefixOf` src = drop (length "is ") src
  | otherwise = error "expected 'is ', got '" ++ src ++ "'"

parseLocation :: String -> LocationSpec
parseLocation ('a' : rest) = Absolute $ parseVector2 (drop (length "t ") rest)
parseLocation ('b' : rest) = Halfway a b
  where
    (a, b) = parseHalfway (drop (length "etween ") rest)
parseLocation src =
  let (coords, src') = splitOnSpace src
      (_, thing) = splitOnSpace src'
   in RelativeTo (parseVector2 coords) thing

parseVector2 :: String -> Vector2
parseVector2 src =
  let (lhs, rhs) = splitOn src ','
   in Vector2 (read (dropPlus lhs)) (read (dropPlus rhs))
  where
    dropPlus ('+' : xs) = xs
    dropPlus xs = xs

parseHalfway :: String -> (String, String)
parseHalfway src =
  let (thingA, src') = splitOnSpace src
      (_, thingB) = splitOnSpace src'
   in (thingA, thingB)

parse :: String -> [Spec]
parse = map parseRule . lines

part1 :: [Spec] -> Vector2
part1 input = solve input "SHOVEL"

part2 :: [Spec] -> Place
part2 input = solve' input "X"

main :: IO ()
main = do
  input <- fmap parse getContents
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)